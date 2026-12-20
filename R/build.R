# Stage 1 ETL: raw MOSPI downloads -> per-dataset Parquet

#' Build Parquet files from raw MOSPI downloads
#'
#' Read the downloads that [ics_download()] wrote and write one Parquet
#' file per table. This is Stage 1 of the two-stage ETL; run
#' [ics_harmonize()] afterwards.
#'
#' The format of each dataset is detected from its files, in this order:
#' Nesstar (`.rar`, or `.Nesstar` inside a `.zip`; read with \pkg{nesstarR}),
#' then CSV, SAS, SPSS and JSON zip archives. Nesstar tables are written as
#' `{round}_ds{nn}.parquet`; other tables as `{round}_{file name}.parquet`.
#' Tables keep their source columns; the file name identifies the round.
#'
#' A round is skipped if `data_dir` already has all its Parquet files.
#' Delete them to build the round again. If a table of a round fails, the
#' other tables stay, and the next call builds the round again.
#'
#' @param raw_dir Directory of raw downloads (`{raw_dir}/{idno}/`).
#' @param data_dir Directory for the Parquet files. Created if it does not
#'   exist.
#' @param rounds Character vector of rounds from [ics_rounds()]. `NULL`
#'   builds every round found in `raw_dir`.
#' @param compression Parquet compression codec. Default `"zstd"`.
#' @return Invisibly, `data_dir`.
#' @export
#' @examples
#' \dontrun{
#' # Needs raw downloads from ics_download()
#' ics_build("~/data/consumption_raw", "~/data/consumption_parquet",
#'   rounds = "HCES-2023-24"
#' )
#' }
ics_build <- function(raw_dir, data_dir, rounds = NULL, compression = "zstd") {
  explicit <- !is.null(rounds)
  rounds <- rounds %||% ICS_ROUNDS$round
  .validate_round(rounds)
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)

  for (round in rounds) {
    info <- .round_info(round)
    ds_dir <- file.path(raw_dir, info$idno)
    if (!dir.exists(ds_dir)) {
      if (explicit) cli::cli_alert_warning("{round}: not downloaded")
      next
    }
    n_built <- .built_tables(data_dir, round)
    if (n_built > 0 && !.is_incomplete(data_dir, round)) {
      cli::cli_alert_info("{round}: {n_built} table{?s} already built, skipping")
      next
    }

    # The marker stays if the build fails or stops
    marker <- .incomplete_marker(data_dir, round)
    file.create(marker)
    cli::cli_h2("{round} ({info$period})")
    n <- tryCatch(.build_round(info, ds_dir, data_dir, compression), error = function(e) {
      cli::cli_alert_danger("{round}: {conditionMessage(e)}")
      0L
    })
    failed <- attr(n, "failed")
    n <- as.integer(n)
    if (length(failed)) {
      cli::cli_alert_danger("{round}: {n} table{?s}, not built: {.file {failed}}")
    } else if (n > 0) {
      unlink(marker)
      cli::cli_alert_success("{round}: {n} table{?s}")
    } else {
      cli::cli_alert_danger("{round}: no tables built")
    }
  }
  invisible(data_dir)
}

.incomplete_marker <- function(data_dir, round) file.path(data_dir, paste0(".", round, ".incomplete"))

.is_incomplete <- function(data_dir, round) file.exists(.incomplete_marker(data_dir, round))

#' Readers for the non-Nesstar formats, tried in this order. An archive is
#' read with the first format whose file extension it contains.
#' @noRd
.TABLE_FORMATS <- list(
  csv = list(
    ext = "\\.csv$", pkg = "readr",
    read = function(f) readr::read_csv(f, show_col_types = FALSE, guess_max = 5000),
    stream = function(f, path, compression) {
      .duckdb_exec(sprintf(
        "COPY (SELECT * FROM read_csv(%s)) TO %s (FORMAT parquet, COMPRESSION %s)",
        .sql_str(f), .sql_str(path), compression
      ))
    }
  ),
  sas = list(
    ext = "\\.(xpt|sas7bdat)$", pkg = "haven",
    read = function(f) {
      haven::zap_labels(if (grepl("xpt$", f, ignore.case = TRUE)) haven::read_xpt(f) else haven::read_sas(f))
    }
  ),
  spss = list(
    ext = "\\.sav$", pkg = "haven",
    read = function(f) haven::zap_labels(haven::read_sav(f))
  ),
  json = list(
    ext = "\\.json$", pkg = "jsonlite",
    read = function(f) as.data.frame(jsonlite::fromJSON(f, flatten = TRUE))
  )
)

.NESSTAR_EXT <- "\\.(Nesstar|NSDstat)$"

#' Build one round; returns the number of tables written
#'
#' Formats are detected from the contents of the archives, not their
#' names: MOSPI uses "..._Csv.zip", "...-Spss.zip" and "CSV_data_....zip".
#' @noRd
.build_round <- function(info, ds_dir, data_dir, compression) {
  zips <- list.files(ds_dir, pattern = "\\.zip$", full.names = TRUE, ignore.case = TRUE)
  contents <- lapply(zips, function(z) {
    tryCatch(utils::unzip(z, list = TRUE)$Name, error = function(e) character(0))
  })
  members <- function(ext) lapply(contents, grep, pattern = ext, value = TRUE, ignore.case = TRUE)

  n <- .build_nesstar(info, ds_dir, zips, members(.NESSTAR_EXT), data_dir, compression)
  if (n > 0) {
    return(n)
  }
  for (fmt in .TABLE_FORMATS) {
    inner <- members(fmt$ext)
    has <- lengths(inner) > 0
    if (!any(has)) next
    .require(fmt$pkg)
    n <- .build_tables(info, zips[has], inner[has], fmt, data_dir, compression)
    if (n > 0) {
      return(n)
    }
  }
  0L
}

#' Extract Nesstar files into {ds_dir}/extracted (once) and parse them;
#' returns 0 when the dataset has no Nesstar files
#' @noRd
.build_nesstar <- function(info, ds_dir, zips, inner, data_dir, compression) {
  find_nesstar <- function() {
    list.files(ds_dir, pattern = .NESSTAR_EXT, full.names = TRUE, recursive = TRUE, ignore.case = TRUE)
  }
  rars <- list.files(ds_dir, pattern = "\\.rar$", full.names = TRUE, ignore.case = TRUE)
  in_zip <- which(lengths(inner) > 0)
  nesstar <- find_nesstar()
  if (length(nesstar) == 0 && length(rars) == 0 && length(in_zip) == 0) {
    return(0L)
  }
  .require("nesstarR")

  if (length(nesstar) == 0) {
    extract_dir <- file.path(ds_dir, "extracted")
    if (length(rars) > 0) .require("mospiR")
    for (rar in rars) {
      cli::cli_alert("Extracting {.file {basename(rar)}}")
      mospiR::extract_archive(rar, extract_dir)
    }
    for (i in in_zip) {
      cli::cli_alert("Extracting {.file {basename(zips[i])}}")
      utils::unzip(zips[i], files = inner[[i]], exdir = extract_dir, overwrite = FALSE)
    }
    nesstar <- find_nesstar()
  }

  n <- 0L
  for (nf in nesstar) {
    cli::cli_alert("Parsing {.file {basename(nf)}}")
    parsed <- nesstarR::nesstar_parse(nf)
    datasets <- nesstarR::nesstar_datasets(parsed)
    # Dataset numbers come from the file and are not always 1..n
    for (ds_num in datasets$dataset_number) {
      tbl <- sprintf("%s_ds%02d", info$round, ds_num)
      df <- nesstarR::nesstar_read_dataset(parsed, ds_num)
      .write_table(df, tbl, data_dir, compression)
      n <- n + 1L
    }
  }
  n
}

#' Unzip the table files of each archive to a temp dir and write each as Parquet.
#' The attribute `failed` of the result has the files that cannot be read
#' @noRd
.build_tables <- function(info, zips, inner, fmt, data_dir, compression) {
  n <- 0L
  failed <- character()
  for (i in seq_along(zips)) {
    cli::cli_alert("Extracting {.file {basename(zips[i])}}")
    tmp <- tempfile("ics_extract_")
    utils::unzip(zips[i], files = inner[[i]], exdir = tmp)
    for (f in file.path(tmp, inner[[i]])) {
      stem <- gsub("[^a-zA-Z0-9_]", "_", tools::file_path_sans_ext(basename(f)))
      tbl <- sprintf("%s_%s", info$round, stem)
      if (!is.null(fmt$stream)) {
        # DuckDB streams the file without loading it into R; it rejects
        # text that is not UTF-8, so fall back to the R reader on error
        rows <- tryCatch(
          .atomic_write(tbl, data_dir, function(tmp) fmt$stream(f, tmp, compression)),
          error = function(e) NULL
        )
        if (!is.null(rows)) {
          n <- n + 1L
          next
        }
      }
      df <- tryCatch(fmt$read(f), error = function(e) {
        cli::cli_alert_danger("{basename(f)}: {conditionMessage(e)}")
        NULL
      })
      if (is.null(df)) {
        failed <- c(failed, basename(f))
        next
      }
      .write_table(df, tbl, data_dir, compression)
      n <- n + 1L
    }
    unlink(tmp, recursive = TRUE)
  }
  if (length(failed)) attr(n, "failed") <- failed
  n
}

.write_table <- function(df, tbl, data_dir, compression) {
  .atomic_write(tbl, data_dir, function(tmp) {
    arrow::write_parquet(df, tmp, compression = compression)
    nrow(df)
  })
}

#' Write {tbl}.parquet via a temp file, so an interrupted write never
#' leaves a partial table that a rerun would skip. `write(tmp)` returns
#' the number of rows.
#' @noRd
.atomic_write <- function(tbl, data_dir, write) {
  path <- file.path(data_dir, paste0(tbl, ".parquet"))
  tmp <- paste0(path, ".tmp")
  rows <- tryCatch(write(tmp), error = function(e) {
    unlink(tmp)
    stop(e)
  })
  file.rename(tmp, path)
  cli::cli_alert_success("{tbl}: {format(rows, big.mark = ',')} rows")
  invisible(rows)
}

.require <- function(pkg) {
  universe <- pkg %in% c("mospiR", "nesstarR")
  rlang::check_installed(pkg, reason = if (universe) {
    sprintf("(install with `install.packages(\"%s\", repos = \"https://saketlab.r-universe.dev\")`)", pkg)
  })
}
