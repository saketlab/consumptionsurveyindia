# Command-line interface: inst/bin/ics

#' Command-line interface
#'
#' Entry point of the `ics` command-line tool in
#' `system.file("bin", "ics", package = "consumptionsurveyindia")`.
#' Link it into your `PATH`, or run it with `Rscript`:
#'
#' ```
#' ics list                       # rounds and their local status
#' ics download 68th-T1 68th-T2   # raw files from microdata.gov.in
#' ics build                      # raw files -> per-table Parquet
#' ics harmonize                  # -> consumption.parquet
#' ics get                        # download + build + harmonize
#' ```
#'
#' Rounds are positional arguments (space- or comma-separated); no rounds
#' means all rounds. Directories come from `--raw` and `--data`, else the
#' environment variables `ICS_RAW_DIR` and `ICS_DATA_DIR`, else
#' `~/data/consumption_raw` and `~/data/consumption_parquet`.
#' `download` and `get` need `MOSPI_KEY` (see [ics_download()]).
#'
#' @param args Character vector of command-line arguments.
#' @return Invisibly, the result of the command.
#' @export
#' @examples
#' ics_cli("help")
#' ics_cli(c("list", "--data", ics_example_dir()))
ics_cli <- function(args = commandArgs(trailingOnly = TRUE)) {
  opts <- .parse_cli(args)
  rounds <- opts$rounds
  switch(opts$command,
    list = .cli_list(opts$raw, opts$data),
    download = ics_download(opts$raw, rounds, overwrite = opts$overwrite),
    build = ics_build(opts$raw, opts$data, rounds),
    harmonize = ics_harmonize(opts$data),
    get = {
      ics_download(opts$raw, rounds, overwrite = opts$overwrite)
      ics_build(opts$raw, opts$data, rounds)
      if (.harmonized_is_current(opts$data)) {
        cli::cli_alert_info("{.file consumption.parquet} is newer than every table, skipping harmonize")
      } else {
        ics_harmonize(opts$data)
      }
    },
    help = .cli_help(),
    cli::cli_abort(c("Unknown command {.val {opts$command}}.", "i" = "Run {.code ics help}."))
  )
}

.parse_cli <- function(args) {
  env_or <- function(var, default) {
    v <- Sys.getenv(var)
    if (nzchar(v)) v else default
  }
  opts <- list(
    command = if (length(args) > 0) args[1] else "help",
    raw = env_or("ICS_RAW_DIR", "~/data/consumption_raw"),
    data = env_or("ICS_DATA_DIR", "~/data/consumption_parquet"),
    overwrite = FALSE,
    rounds = NULL
  )
  if (opts$command %in% c("-h", "--help")) opts$command <- "help"
  rest <- args[-1]
  i <- 1
  while (i <= length(rest)) {
    a <- rest[i]
    if (a %in% c("--raw", "--data")) {
      if (i == length(rest)) cli::cli_abort("{.arg {a}} needs a directory.")
      opts[[sub("--", "", a)]] <- rest[i + 1]
      i <- i + 1
    } else if (a == "--overwrite") {
      opts$overwrite <- TRUE
    } else if (startsWith(a, "-")) {
      cli::cli_abort("Unknown option {.arg {a}}.")
    } else {
      opts$rounds <- c(opts$rounds, strsplit(a, ",")[[1]])
    }
    i <- i + 1
  }
  opts$raw <- path.expand(opts$raw)
  opts$data <- path.expand(opts$data)
  opts
}

.cli_list <- function(raw_dir, data_dir) {
  st <- ics_status(
    if (dir.exists(raw_dir)) raw_dir,
    if (dir.exists(data_dir)) data_dir
  )
  # harmonized is NA when consumption.parquet was not written by ics_harmonize()
  mark <- function(n, txt) ifelse(!is.na(n) & n > 0, cli::col_green(txt), cli::col_grey("-"))
  num <- function(x) format(x, big.mark = ",", trim = TRUE)

  cols <- list(
    Round = cli::style_bold(st$round),
    Period = st$period,
    Era = ifelse(st$era == "post2022", cli::col_magenta(st$era), cli::col_cyan(st$era)),
    Raw = mark(st$raw_files, sprintf("%d files, %s MB", st$raw_files, num(round(st$raw_mb)))),
    Tables = mark(st$tables, num(st$tables)),
    Harmonized = mark(st$harmonized, num(st$harmonized))
  )
  widths <- vapply(names(cols), function(nm) {
    max(cli::ansi_nchar(c(nm, cols[[nm]])))
  }, numeric(1))
  row <- function(cells) {
    paste(mapply(cli::ansi_align, cells, widths), collapse = "  ")
  }

  cli::cli_h1("NSS consumption expenditure surveys")
  cli::cat_line(cli::style_bold(row(names(cols))))
  cli::cat_line(cli::col_grey(strrep("\u2500", sum(widths) + 2 * (length(widths) - 1))))
  for (i in seq_len(nrow(st))) cli::cat_line(row(lapply(cols, `[`, i)))
  cli::cat_line()
  cli::cli_text(
    "{nrow(st)} datasets ({length(unique(st$survey))} surveys); ",
    "{sum(st$raw_files > 0)} downloaded, {sum(st$tables > 0)} built, ",
    "{sum(st$harmonized > 0, na.rm = TRUE)} harmonized."
  )
  cli::cli_text(cli::col_grey("raw: {raw_dir}"))
  cli::cli_text(cli::col_grey("data: {data_dir}"))
  invisible(st)
}

.cli_help <- function() {
  cli::cli_h1("ics: NSS consumption expenditure survey data")
  cli::cli_text("Usage: {.code ics <command> [rounds...] [--raw DIR] [--data DIR] [--overwrite]}")
  cli::cli_h2("Commands")
  cli::cli_dl(c(
    list = "Show every round and what is downloaded, built and harmonized.",
    download = "Download raw files from microdata.gov.in (needs {.envvar MOSPI_KEY}).",
    build = "Convert raw files to one Parquet file per table.",
    harmonize = "Combine the food tables into {.file consumption.parquet}.",
    get = "download, then build, then harmonize.",
    help = "Show this help."
  ))
  cli::cli_h2("Directories")
  cli::cli_dl(c(
    "--raw" = "Raw downloads. Default {.envvar ICS_RAW_DIR}, else {.path ~/data/consumption_raw}.",
    "--data" = "Parquet files. Default {.envvar ICS_DATA_DIR}, else {.path ~/data/consumption_parquet}."
  ))
  cli::cli_text("Rounds: {.val {ICS_ROUNDS$round}}")
  invisible(NULL)
}

#' TRUE when consumption.parquet exists and is newer than every raw table
#' @noRd
.harmonized_is_current <- function(data_dir) {
  files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  out <- files[basename(files) == "consumption.parquet"]
  length(out) == 1 && all(file.mtime(setdiff(files, out)) < file.mtime(out))
}
