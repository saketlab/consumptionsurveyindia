#' Path to the ics command-line script
#'
#' Returns the file path to the `ics` command-line executable shipped with the
#' package. Run [ics_install_cli()] to place `ics` onto your `PATH`.
#'
#' @return A character string with the executable path.
#' @seealso [ics_install_cli()]
#' @examples
#' ics_cli_path()
#' @export
ics_cli_path <- function() {
  system.file("bin", "ics", package = "consumptionsurveyindia")
}


#' Install the ics command-line tool
#'
#' Writes a small launcher, `ics` (`ics.cmd` on Windows), into `dir`. The
#' launcher runs the command-line tool of the package with `Rscript`. After
#' this step, you can type `ics` in a terminal, if `dir` is on your `PATH`.
#' For the commands, refer to [ics_cli()].
#'
#' @param dir Directory for the launcher, for example `"~/.local/bin"`. The
#'   function makes the directory if it does not exist. If `NULL`, an
#'   interactive session asks before it writes to `"~/.local/bin"` (on Windows,
#'   to `ics/bin` in `LOCALAPPDATA`). A script must give `dir`.
#' @param overwrite If `TRUE`, the function replaces a launcher that is
#'   already in `dir`.
#' @return The path of the launcher, invisibly.
#' @seealso [ics_cli()], [ics_cli_path()]
#' @examples
#' \donttest{
#' ics_install_cli(tempdir())
#' }
#' @export
ics_install_cli <- function(dir = NULL, overwrite = FALSE) {
  .ics_cli_write_launcher(dir, overwrite)
}


#' Command-line interface
#'
#' Runs the `ics` command-line tool from R. To type `ics` in a terminal, use
#' [ics_install_cli()] one time. For the full list of commands and options,
#' use `ics help`:
#'
#' ```sh
#' ics indicators protein          # list or search the indicators
#' ics items milk                  # list or search the food items
#' ics list                        # rounds and their local status
#' ics download 68th-T1 68th-T2    # raw files from microdata.gov.in
#' ics build                       # raw files -> per-table Parquet
#' ics harmonize                   # -> consumption.parquet
#' ics get                         # download + build + harmonize
#' ics estimate energy_kcal --by state --sort asc --top 5
#' ```
#'
#' Rounds are positional arguments (space- or comma-separated) of `list`,
#' `download`, `build` and `get`; no rounds means all rounds. Directories come
#' from `--raw` and `--data`, else the environment variables `ICS_RAW_DIR` and
#' `ICS_DATA_DIR`, else `~/data/consumption_raw` and
#' `~/data/consumption_parquet`. `download` and `get` need `MOSPI_KEY` (see
#' [ics_download()]).
#'
#' @param args Character vector of command-line arguments.
#' @return Exit status (`0L` on success, `1L` on error), invisibly.
#' @seealso [ics_install_cli()], [ics_indicators()]
#' @export
#' @examples
#' ics_cli("help")
#' ics_cli(c("indicators", "protein"))
#' ics_cli(c("list", "--data", ics_example_dir()))
ics_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  invisible(.ics_cli_run(args))
}


# options without a value
.ICS_CLI_FLAGS <- c("fuzzy", "overwrite", "append", "no-bar")

.ics_cli_default_dir <- function() "~/data/consumption_parquet"

# A directory for a download or a build: it can be empty or absent
.ics_cli_dir <- function(dir, var, default) {
  env <- Sys.getenv(var)
  path.expand(dir %||% if (nzchar(env)) env else default)
}

# The values that shell completion offers for an option
.ics_cli_choices <- function() {
  list(format = .ICS_CLI_FORMATS, by = c("round", "state", "sector"), round = ICS_ROUNDS$round)
}

# The parser and the shell completions read this table: a description and the accepted options
.ics_cli_commands <- function() {
  out <- c("format", "out", "table", "append")
  data <- c("data", "data-dir")
  # `args` is the largest number of arguments
  cmd <- function(desc, ..., args = 0) list(desc = desc, opts = c(...), args = args)
  list(
    indicators = cmd("List or search the indicators", "topic", "fuzzy", "threshold", "limit", out, args = Inf),
    explain    = cmd("Explain an indicator", args = 1),
    items      = cmd("List or search the food items", "round", "fuzzy", "threshold", "limit", out, args = Inf),
    list       = cmd("Show the rounds and their local status", "raw", data, out, args = Inf),
    status     = cmd("Same as list", "raw", data, out, args = Inf),
    estimate   = cmd("Compute weighted estimates", "round", "by", "item", "state", "top", "sort", "no-bar", data, out, args = 1),
    download   = cmd("Download the raw files", "raw", data, "overwrite", args = Inf),
    build      = cmd("Convert raw files to Parquet", "raw", data, args = Inf),
    harmonize  = cmd("Combine the food tables", data),
    get        = cmd("Download, build and harmonize", "raw", data, "overwrite", args = Inf),
    setup      = cmd("Same as get", "raw", data, "overwrite", args = Inf),
    completion = cmd("Print shell tab completion", args = 1)
  )
}


.ics_cli_usage <- function() {
  dot <- paste0("  ", .ics_ui_sym("bullet"), "  ")
  cmd_row <- function(cmd, desc) {
    paste0("  ", cli::col_cyan(formatC(cmd, width = 42L, flag = "-")), " ", desc)
  }
  paste(
    c(
      .ics_ui_banner(
        paste0("ics ", .ics_cli_version(), dot, "NSS Consumption Expenditure Microdata & Analysis CLI"),
        paste0(
          "DuckDB/Parquet analysis", dot,
          "Docs: ", cli::style_hyperlink("consumptionsurveyindia.saketlab.org", "https://consumptionsurveyindia.saketlab.org"), dot,
          "Data: ", cli::style_hyperlink("microdata.gov.in", "https://microdata.gov.in")
        )
      ),
      "",
      paste0(cli::style_bold("Usage: "), "ics ", cli::col_cyan("<command>"), " [arguments] ", cli::col_silver("[options]")),
      "",
      .ics_ui_rule("Search & Discovery", "no data needed"),
      cmd_row("indicators [query] [--topic T] [--fuzzy]", "List or search the indicators"),
      cmd_row("explain <indicator>", "Explain an indicator"),
      cmd_row("items [query] [--round R] [--fuzzy]", "List or search the food items and their codes"),
      cmd_row("list [rounds...]", "Show the rounds, and which are downloaded and built"),
      "",
      .ics_ui_rule("Quick Analysis", "DuckDB on local Parquet"),
      cmd_row("estimate <indicator> [--round R] [--by G]", "Compute weighted estimates (--state, --top, --sort)"),
      cmd_row("estimate item_quantity --item milk", "Estimates of one item, by round, state or sector"),
      "",
      .ics_ui_rule("Data Setup & Management", "download needs MOSPI_KEY"),
      cmd_row("download [rounds...] [--overwrite]", "Download raw files from microdata.gov.in"),
      cmd_row("build [rounds...]", "Convert raw files to one Parquet file per table"),
      cmd_row("harmonize", "Combine the food tables into consumption.parquet"),
      cmd_row("get [rounds...] [--overwrite]", "Download, then build, then harmonize"),
      "",
      .ics_ui_rule("Output & Shell Options"),
      cmd_row("--raw DIR", "Raw downloads (or set ICS_RAW_DIR / ~/data/consumption_raw)"),
      cmd_row("--data DIR", "Parquet files (or set ICS_DATA_DIR / ~/data/consumption_parquet)"),
      cmd_row(paste0("--format ", paste(.ICS_CLI_FORMATS, collapse = "|")), "Output format (auto-inferred from --out extension)"),
      cmd_row("--out FILE [--table NAME] [--append]", "Export query results to CSV, TSV, JSON, Parquet, or DuckDB"),
      cmd_row("completion <bash|zsh> | --no-color", "Shell tab completion or plain output (--version for version)"),
      "",
      cli::col_silver("Rounds are names such as 68th-T1 or HCES-2023-24, with spaces or commas between them.")
    ),
    collapse = "\n"
  )
}


.ics_cli_indicator <- function(name) {
  if (!name %in% .ICS_INDICATORS$name) {
    close <- .ICS_INDICATORS$name[which.min(utils::adist(tolower(name), .ICS_INDICATORS$name))]
    cli::cli_abort(c(
      "x" = "Unknown indicator {.val {name}}.",
      "i" = "Did you mean {.val {close}}? Refer to {.code ics indicators}."
    ))
  }
  .ICS_INDICATORS[.ICS_INDICATORS$name == name, ]
}

.ics_cli_items <- function(query, round, fuzzy, threshold) {
  items <- ics_item_codes(round)
  if (is.null(query)) {
    return(items)
  }
  if (!fuzzy) {
    return(items[grepl(tolower(query), tolower(items$item_name), fixed = TRUE), ])
  }
  # many rounds share a name: score each name one time
  names <- unique(stats::na.omit(items$item_name))
  score <- .ics_fuzzy_score(query, names, rep("", length(names)), rep("", length(names)))
  items$similarity <- score[match(items$item_name, names)]
  items <- items[!is.na(items$similarity) & items$similarity >= threshold, ]
  items[order(-items$similarity), ]
}


# Runs one command. `ctx` has the parsed options, from .ics_cli_context()
.ics_cli_command <- function(cmd, pos, ctx) {
  opt <- ctx$opt
  emit <- ctx$emit
  query <- if (length(pos)) paste(pos, collapse = " ")
  need <- function(n, usage) if (length(pos) < n) cli::cli_abort("Usage: ics {usage}")
  heading <- function(left, right) cat(.ics_ui_rule(left, right), "\n", sep = "")
  split_list <- function(x) if (!is.null(x)) trimws(unlist(strsplit(x, ",", fixed = TRUE)))
  data_opt <- opt("data-dir") %||% opt("data")

  if (cmd == "indicators") {
    lim <- ctx$int("limit", Inf)
    res <- ics_indicators(query, topic = opt("topic"), fuzzy = isTRUE(opt("fuzzy")), fuzzy_threshold = ctx$threshold)
    if (ctx$to_screen) {
      res <- res[, intersect(c("name", "topic", "label", "unit", "by", "similarity"), names(res))]
      if (nrow(res) == 0L) {
        cli::cli_alert_info("No indicator matches. Try {.code --fuzzy}, {.code ics indicators} for the full list, or {.code ics items} for the food items.")
      }
    }
    return(emit(res, lim))
  }

  if (cmd == "explain") {
    need(1L, "explain <indicator>")
    ind <- .ics_cli_indicator(pos[1L])
    item <- if (ind$topic == "Items") " --item milk" else ""
    cat(.ics_ui_banner(ind$name, cli::col_silver(ind$topic)), "\n", sep = "")
    cat(paste(.ics_ui_kv(
      c("Definition", "Unit", "Groups", "In R", "Shell"),
      c(
        ind$label, ind$unit, gsub(",", ", ", ind$by, fixed = TRUE),
        cli::col_cyan(paste0("?", ind$fun)), cli::col_cyan(paste0("ics estimate ", ind$name, item))
      )
    ), collapse = "\n"), "\n", sep = "")
    return(0L)
  }

  if (cmd == "items") {
    lim <- ctx$int("limit", 40L)
    round <- split_list(opt("round"))
    if (!is.null(round)) .validate_round(round)
    res <- .ics_cli_items(query, round, isTRUE(opt("fuzzy")), ctx$threshold)
    if (ctx$to_screen) {
      res <- res[, intersect(c("round", "item_code", "item_name", "unit", "food_group", "similarity"), names(res))]
    }
    return(emit(res, lim))
  }

  if (cmd == "estimate") {
    need(1L, "estimate <indicator> [--round ROUND] [--by round|state|sector] [--item ITEM] [--state NAME] [--top N] [--sort desc|asc]")
    ind <- .ics_cli_indicator(pos[1L])
    if (ind$topic == "Items" && is.null(opt("item"))) {
      cli::cli_abort("{.val {ind$name}} needs {.code --item NAME} or a code. Find one with {.code ics items}.")
    }
    by <- opt("by") %||% if (!is.null(opt("state"))) "state"
    round <- split_list(opt("round"))
    if (!is.null(round)) .validate_round(round)
    con <- suppressMessages(ics_connect(.ics_cli_resolve_data_dir(data_opt)))
    on.exit(ics_disconnect(con), add = TRUE)
    # a time series by round needs every round. Other groups use the newest round
    if (is.null(round) && !identical(by %||% sub(",.*", "", ind$by), "round")) {
      round <- DBI::dbGetQuery(con, "SELECT nss_round FROM consumption ORDER BY round_year DESC, nss_round LIMIT 1")$nss_round
    }
    res <- .ics_estimate(con, ind$name, round = round, by = by, item = opt("item"))
    res <- .ics_cli_filter_rows(res, "value", opt("state"), ctx$sort, ctx$top)
    if (!ctx$to_screen) {
      return(emit(cbind(indicator = rep(ind$name, nrow(res)), res)))
    }
    heading(
      paste0("NSS Consumption: ", ind$name, if (!is.null(opt("item"))) paste0(" (", opt("item"), ")")),
      paste0(ind$label, " (", ind$unit, ")")
    )
    if (nrow(res) > 1L && !isTRUE(opt("no-bar"))) {
      res$bar <- .ics_ui_hbar(res$value, max_val = if (ind$unit == "percent") 100)
    }
    return(emit(res))
  }

  rounds <- if (length(pos)) split_list(pos)
  if (!is.null(rounds)) .validate_round(rounds)
  raw_dir <- .ics_cli_dir(opt("raw"), "ICS_RAW_DIR", "~/data/consumption_raw")
  data_dir <- .ics_cli_dir(data_opt, "ICS_DATA_DIR", .ics_cli_default_dir())

  if (cmd %in% c("list", "status")) {
    st <- ics_status(if (dir.exists(raw_dir)) raw_dir, if (dir.exists(data_dir)) data_dir)
    if (!is.null(rounds)) st <- st[st$round %in% rounds, ]
    if (!ctx$to_screen) {
      return(emit(st))
    }
    count <- function(n) ifelse(is.na(n), "?", ifelse(n > 0, format(n, big.mark = ",", trim = TRUE), "-"))
    heading("NSS Consumption Expenditure Rounds", .ics_ui_shorten_home(data_dir))
    emit(tibble::tibble(
      round = st$round, period = st$period,
      raw_files = count(st$raw_files), raw_mb = count(round(st$raw_mb)),
      tables = count(st$tables), harmonized = count(st$harmonized)
    ))
    cli::cli_text(
      "{nrow(st)} dataset{?s} ({length(unique(st$survey))} survey{?s}): ",
      "{sum(st$raw_files > 0)} downloaded, {sum(st$tables > 0)} built, ",
      "{sum(st$harmonized > 0, na.rm = TRUE)} harmonized. Raw files: {.path {raw_dir}}"
    )
    return(0L)
  }

  # Data setup and download commands
  t0 <- Sys.time()
  overwrite <- isTRUE(opt("overwrite"))
  if (cmd == "setup") cmd <- "get"
  cli::cli_h1("ics {cmd}")
  # Both functions continue after a round that fails. Thus, examine the files
  check <- function(column, what) {
    st <- ics_status(raw_dir, data_dir)
    st <- st[st$round %in% (rounds %||% st$round[if (what == "built") st$raw_files > 0 else TRUE]), ]
    gone <- st$round[st[[column]] == 0 | (what == "built" & .is_incomplete(data_dir, st$round))]
    if (length(gone) || !nrow(st)) cli::cli_abort("Not {what}: {.val {if (length(gone)) gone else 'any round'}}.")
  }
  if (cmd %in% c("download", "get")) {
    tryCatch(
      ics_download(raw_dir, rounds, overwrite = overwrite),
      ics_download_failed = function(w) cli::cli_abort(conditionMessage(w))
    )
    check("raw_files", "downloaded")
  }
  if (cmd %in% c("build", "get")) {
    ics_build(raw_dir, data_dir, rounds)
    check("tables", "built")
  }
  if (cmd == "get" && .harmonized_is_current(data_dir)) {
    cli::cli_alert_info("{.file consumption.parquet} is newer than every table, skipping harmonize")
  } else if (cmd %in% c("harmonize", "get")) {
    ics_harmonize(data_dir)
  }
  cli::cli_rule()
  cli::cli_alert_success("Finished in {format(round(Sys.time() - t0, 1))}.")
  0L
}

#' TRUE when consumption.parquet exists and is newer than every raw table
#' @noRd
.harmonized_is_current <- function(data_dir) {
  files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  out <- files[basename(files) == "consumption.parquet"]
  length(out) == 1 && all(file.mtime(setdiff(files, out)) < file.mtime(out))
}
