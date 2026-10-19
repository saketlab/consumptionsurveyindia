# Stage 2 ETL: per-round Parquet -> unified consumption.parquet

#' Harmonize consumption expenditure data
#'
#' Read the food item tables that [ics_build()] wrote, map each round's
#' column names to one schema, and write `consumption.parquet` to
#' `data_dir`. This is Stage 2 of the two-stage ETL.
#'
#' The per-round column mappings are in
#' `system.file("extdata", "concordance", "harmonize_specs.csv", package = "consumptionsurveyindia")`.
#' Item codes differ by round. Numeric codes get `item_name` and
#' `food_group` from the round's own list ([ics_item_codes()]); the 57th to
#' 62nd rounds store item names, not codes, and get their food group from the
#' regex patterns in `item_name_concordance.csv`. Subtotal rows of every
#' round are removed.
#'
#' Output columns follow these rules:
#' * `weight` is the number of households a record represents: the raw
#'   multiplier divided by the round's `weight_divisor`.
#' * `quantity` and `value` are 30-day amounts. 7-day amounts (HCES
#'   sections 6-7, the MMRP schedules of 66th-T2 and 68th-T2, and the Type 2
#'   households of the 51st-54th rounds) are multiplied by 30/7.
#'   `recall_days` keeps the original period (7 or 30).
#' * `quantity` is in the `unit` of [ics_item_codes()]; its
#'   `quantity_factor` rescales source units (38th and 66th counts, 68th
#'   grams and ml).
#' * `hh_size` comes from the round's household table.
#' * `hhid` is unique within a round. Keys built from several columns are
#'   joined with "_".
#'
#' `data-raw/validation/` in the source repository checks the result
#' against published NSS estimates.
#'
#' @param data_dir Directory of Parquet files from [ics_build()].
#' @param compression Parquet compression codec. Default `"zstd"`.
#' @return Invisibly, the path of `consumption.parquet`.
#' @export
#' @examples
#' \dontrun{
#' # Needs the Parquet files written by ics_build()
#' ics_harmonize("~/data/consumption_parquet")
#' }
ics_harmonize <- function(data_dir, compression = "zstd") {
  specs <- .read_concordance("harmonize_specs.csv", na.strings = "")
  names_conc <- .read_concordance("item_name_concordance.csv")
  items <- ics_item_codes()
  files <- sort(list.files(data_dir, pattern = "\\.parquet$"))

  out_path <- file.path(normalizePath(data_dir), "consumption.parquet")
  w <- .consumption_writer(out_path, compression)
  ok <- FALSE
  on.exit(.consumption_close(w, ok), add = TRUE)

  total <- 0
  for (i in seq_len(nrow(specs))) {
    spec <- as.list(specs[i, ])
    needed <- .spec_cols(spec)
    round_items <- items[items$round == spec$round, ]
    for (f in files[startsWith(files, paste0(spec$round, "_", spec$table))]) {
      df <- arrow::read_parquet(file.path(data_dir, f), col_select = dplyr::any_of(needed))
      df <- .join_household(df, spec, data_dir, files, needed)
      out <- .extract_consumption(df, spec, f, names_conc, round_items)
      .consumption_write(w, out)
      total <- total + nrow(out)
      cli::cli_alert_success("{spec$round} {.file {f}}: {format(nrow(out), big.mark = ',')} rows")
    }
  }
  if (total == 0) {
    cli::cli_abort("No food item tables found in {.path {data_dir}}. Run {.fn ics_build} first.")
  }
  ok <- TRUE

  cli::cli_alert_success("{format(total, big.mark = ',')} rows written to {.path {out_path}}")
  invisible(out_path)
}

#' Streaming writer for consumption.parquet
#'
#' Each `.consumption_write()` call adds its own row groups. Callers write
#' one round per call, so no row group spans two rounds and
#' `.harmonized_counts()` can read per-round counts from the footer.
#' Memory is bounded by the largest chunk. Columns that hold one value per
#' chunk (`nss_round`, `era`, `source_file`) are dictionary-encoded.
#' `.consumption_close(w, ok)` renames the temp file into place when `ok`
#' and deletes it otherwise.
#' @noRd
.consumption_writer <- function(path, compression = "zstd") {
  dict <- arrow::dictionary(arrow::int32(), arrow::utf8())
  schema <- arrow::schema(
    nss_round = dict, round_year = arrow::int32(), era = dict,
    state = arrow::int32(), sector = arrow::int32(), district = arrow::int32(),
    hhid = arrow::utf8(), item_code = arrow::utf8(), item_name = arrow::utf8(), food_group = arrow::utf8(),
    quantity = arrow::float64(), value = arrow::float64(), recall_days = arrow::int32(),
    hh_size = arrow::int32(), source_file = dict, weight = arrow::float64()
  )
  tmp <- paste0(path, ".tmp")
  sink <- arrow::FileOutputStream$create(tmp)
  writer <- arrow::ParquetFileWriter$create(
    schema, sink,
    properties = arrow::ParquetWriterProperties$create(names(schema), compression = compression)
  )
  list(writer = writer, sink = sink, schema = schema, path = path, tmp = tmp)
}

.consumption_write <- function(w, df) {
  dict_cols <- c("nss_round", "era", "source_file")
  df[dict_cols] <- lapply(df[dict_cols], factor)
  w$writer$WriteTable(arrow::Table$create(df, schema = w$schema), chunk_size = 1e6)
}

.consumption_close <- function(w, ok) {
  w$writer$Close()
  w$sink$close()
  invisible(if (ok) file.rename(w$tmp, w$path) else unlink(w$tmp))
}

#' Map one raw table to the harmonized schema
#'
#' Rows without an item code, and subtotal rows, are dropped before the
#' columns are built. `items` is the round's rows of [ics_item_codes()];
#' codes not in it keep a factor of 1 and no name.
#' @noRd
.extract_consumption <- function(df, spec, source_file, names_conc, items = ics_item_codes(spec$round)) {
  get <- function(col, na = NA_character_) {
    if (is.na(col) || !col %in% names(df)) rep(na, nrow(df)) else df[[col]]
  }

  raw_item <- get(spec$item_code_col)
  if (isTRUE(spec$text_item)) {
    mapped <- .map_item_names(as.character(raw_item), names_conc)
    keep <- !is.na(mapped$name) & nzchar(mapped$name) & !mapped$is_subtotal
    food_group <- mapped$food_group[keep]
    item_code <- item_name <- mapped$name[keep]
    qfac <- 1
  } else {
    code <- .on_unique(suppressWarnings(as.integer(raw_item)), function(u) ifelse(is.na(u), NA, sprintf("%03d", u)))
    idx <- .on_unique(code, function(u) match(u, items$item_code))
    keep <- !is.na(code) & !(items$is_subtotal[idx] %in% TRUE)
    item_code <- code[keep]
    idx <- idx[keep]
    item_name <- items$item_name[idx]
    food_group <- items$food_group[idx]
    qfac <- ifelse(is.na(idx), 1, items$quantity_factor[idx])
  }
  col <- function(name, na = NA_character_) get(name, na)[keep]
  info <- .round_info(spec$round)
  num <- function(x) if (is.null(x) || is.na(x)) 1 else as.numeric(x)
  recall <- .recall_days(item_code, spec$weekly_items, df[keep, , drop = FALSE])
  # 7-day amounts are scaled to 30 days, as in ics_normalize_monthly();
  # the divisors fix implied decimals (43rd hundredths)
  monthly <- ifelse(recall == 7L, 30 / 7, 1)
  qfac <- qfac / num(spec$quantity_divisor)

  # Codes stored as text (e.g. "R") become NA, as intended; tibble()
  # recycles the scalar columns even when no rows are kept
  suppressWarnings(tibble::tibble(
    nss_round = spec$round,
    round_year = info$year,
    era = info$era,
    state = .state_codes(col(spec$state_col), spec$state_is_name),
    sector = .sector_codes(col(spec$sector_col)),
    # 64th (state + region + district) and 66th (state + district) prefix
    # the state; district numbers within a state stay below 100
    district = as.integer(col(spec$district_col)) %% 100L,
    hhid = .hhid(df, spec$hhid_col)[keep],
    item_code = item_code,
    item_name = item_name,
    food_group = food_group,
    quantity = as.numeric(col(spec$quantity_col, NA_real_)) * qfac * monthly,
    value = as.numeric(col(spec$value_col, NA_real_)) / num(spec$value_divisor) * monthly,
    recall_days = recall,
    hh_size = as.integer(col(spec$hh_size_col, NA_integer_)),
    source_file = source_file,
    weight = as.numeric(col(spec$weight_col, NA_real_)) / spec$weight_divisor
  ))
}

#' State codes from a code column, or from a state-name column
#' (57th, 60th, 61st and 62nd rounds; `state_is_name` in the specs)
#' @noRd
.state_codes <- function(x, is_name = FALSE) {
  if (!isTRUE(is_name)) {
    return(suppressWarnings(as.integer(x)))
  }
  lookup <- stats::setNames(as.integer(names(ICS_STATE_CODES)), ICS_STATE_CODES)
  .on_unique(as.character(x), function(u) unname(lookup[.normalize_state_name(u)]))
}

#' Recall period (7 or 30 days) of each item. `weekly_items` is blank (all
#' 30-day), a code range such as "180-329" (MMRP schedules of 66th-T2 and
#' 68th-T2), "catalogue" (HCES: `recall_days` of hces_item_catalogue.csv),
#' or "COLUMN=VALUE" for households on the 7-day Type 2 schedule of the
#' 51st-54th rounds (all their Block 5 items are 7-day)
#' @noRd
.recall_days <- function(item_code, weekly_items, df = NULL) {
  if (is.null(weekly_items) || is.na(weekly_items) || !nzchar(weekly_items)) {
    return(rep(30L, length(item_code)))
  }
  if (grepl("=", weekly_items, fixed = TRUE)) {
    cond <- strsplit(weekly_items, "=", fixed = TRUE)[[1]]
    hit <- trimws(as.character(df[[cond[1]]])) == cond[2]
    return(ifelse(!is.na(hit) & hit, 7L, 30L))
  }
  .on_unique(item_code, function(u) {
    if (weekly_items == "catalogue") {
      cat <- .read_concordance("hces_item_catalogue.csv", colClasses = c(item_code = "character"))
      d <- as.integer(cat$recall_days[match(u, cat$item_code)])
      return(ifelse(is.na(d), 30L, d))
    }
    lim <- as.integer(strsplit(weekly_items, "-", fixed = TRUE)[[1]])
    code <- suppressWarnings(as.integer(u))
    ifelse(!is.na(code) & code >= lim[1] & code <= lim[2], 7L, 30L)
  })
}

#' Source columns a spec row reads; `hhid_col` can join several with "+"
#' @noRd
.spec_cols <- function(spec) {
  cols <- stats::na.omit(unlist(spec[grepl("_col$", names(spec))]))
  if (isTRUE(grepl("=", spec$weekly_items, fixed = TRUE))) cols <- c(cols, sub("=.*", "", spec$weekly_items))
  unique(unlist(strsplit(cols, "+", fixed = TRUE)))
}

#' Household key: one column, or several pasted with "_" when the round
#' has no single key column (54th, HCES). Leading zeros are dropped so a
#' part stored as 1 in one table and "01" in another (HCES 2022-23) matches.
#' @noRd
.hhid <- function(df, hhid_col) {
  if (is.na(hhid_col)) {
    return(rep(NA_character_, nrow(df)))
  }
  parts <- strsplit(hhid_col, "+", fixed = TRUE)[[1]]
  if (!all(parts %in% names(df))) {
    return(rep(NA_character_, nrow(df)))
  }
  strip <- function(v) .on_unique(trimws(as.character(v)), function(u) sub("^0+(?=.)", "", u, perl = TRUE))
  do.call(paste, c(lapply(df[parts], strip), sep = "_"))
}

#' Fill columns missing from an item table (household size; state and
#' sector of the 45th) from the household table named by `hh_table`.
#' Keys are matched after `.hhid()` normalisation; `hh_key` names the key
#' when the household table spells it differently (56th, 57th, 62nd).
#' @noRd
.join_household <- function(df, spec, data_dir, files, needed) {
  if (is.null(spec$hh_table) || is.na(spec$hh_table)) {
    return(df)
  }
  hh_file <- files[startsWith(files, paste0(spec$round, "_", spec$hh_table))][1]
  missing <- setdiff(needed, names(df))
  if (is.na(hh_file) || !length(missing)) {
    return(df)
  }
  hh_key <- if (is.null(spec$hh_key) || is.na(spec$hh_key)) spec$hhid_col else spec$hh_key
  hh <- arrow::read_parquet(file.path(data_dir, hh_file),
    col_select = dplyr::any_of(c(.spec_cols(list(hhid_col = hh_key)), missing))
  )
  k <- .hhid(hh, hh_key)
  first <- !duplicated(k)
  out <- hh[first, intersect(missing, names(hh)), drop = FALSE]
  # hh_size_col = "count": household size is the number of person rows
  # (64th: its HH_Size column is a household serial number)
  if (identical(spec$hh_size_col, "count")) out[["count"]] <- as.integer(table(k)[k[first]])
  dplyr::bind_cols(df, out[match(.hhid(df, spec$hhid_col), k[first]), , drop = FALSE])
}

#' Sector codes (1 = rural, 2 = urban) from a code column, or from the
#' "Rural"/"Urban" text of the 57th-62nd rounds
#' @noRd
.sector_codes <- function(x) {
  .on_unique(as.character(x), function(u) {
    code <- suppressWarnings(as.integer(u))
    ifelse(is.na(code), match(tolower(trimws(u)), c("rural", "urban")), code)
  })
}

#' Apply `f` to the unique values of `x` and broadcast the result back;
#' `x` has millions of rows but few distinct values
#' @noRd
.on_unique <- function(x, f) {
  u <- unique(x)
  f(u)[match(x, u)]
}

#' UTF-8 name and food group of each item name via the regex concordance
#'
#' Matches unique names only, then broadcasts; per-row regex is too slow
#' on millions of rows. The first matching pattern wins.
#' @noRd
.map_item_names <- function(item_names, conc) {
  uniq <- unique(item_names)
  # Text rounds carry Windows-1252 bytes
  name <- iconv(uniq, from = "", to = "UTF-8", sub = " ")
  clean <- tolower(trimws(name))
  clean <- gsub("[^a-z0-9 .,()/:&-]", " ", clean)
  clean <- gsub("\\s+", " ", clean)

  fg <- rep(NA_character_, length(uniq))
  st <- rep(FALSE, length(uniq))
  for (i in seq_len(nrow(conc))) {
    todo <- which(is.na(fg))
    if (length(todo) == 0) break
    hit <- todo[grepl(tolower(conc$item_name_pattern[i]), clean[todo], perl = TRUE)]
    fg[hit] <- conc$food_group[i]
    st[hit] <- as.logical(conc$is_subtotal[i])
  }
  if (anyNA(fg)) {
    cli::cli_alert_info("{sum(is.na(fg))} of {length(uniq)} item names have no food group")
  }
  idx <- match(item_names, uniq)
  list(name = name[idx], food_group = fg[idx], is_subtotal = st[idx])
}
