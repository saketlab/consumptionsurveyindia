# Stage 0: download raw data from microdata.gov.in

#' Download raw survey data from MOSPI
#'
#' Download all files (data and documentation) of each round from
#' <https://microdata.gov.in> through the \pkg{mospiR} package. Each
#' dataset goes into `{raw_dir}/{idno}/`. Files that exist are skipped, so
#' you can stop and restart a download.
#'
#' @param raw_dir Directory for the raw downloads.
#' @param rounds Character vector of rounds from [ics_rounds()]. `NULL`
#'   downloads all 28 datasets (about 3 GB).
#' @param api_key MOSPI API key. Get one at <https://microdata.gov.in>
#'   (My Account > API Keys) and set `MOSPI_KEY` in `~/.Renviron`.
#' @param overwrite Download files again if they exist.
#' @return Invisibly, `raw_dir`.
#' @export
#' @examples
#' \dontrun{
#' # Needs a MOSPI API key
#' ics_download("~/data/consumption_raw", rounds = "HCES-2023-24")
#' }
ics_download <- function(raw_dir, rounds = NULL,
                         api_key = Sys.getenv("MOSPI_KEY"),
                         overwrite = FALSE) {
  rounds <- rounds %||% ICS_ROUNDS$round
  .validate_round(rounds)
  if (!nzchar(api_key)) {
    cli::cli_abort(c(
      "No MOSPI API key.",
      "i" = "Pass {.arg api_key} or set {.envvar MOSPI_KEY} in {.file ~/.Renviron}.",
      "i" = "Get a key at {.url https://microdata.gov.in} (My Account > API Keys)."
    ))
  }
  .require("mospiR")

  dir.create(raw_dir, showWarnings = FALSE, recursive = TRUE)
  failed <- character(0)
  for (i in seq_along(rounds)) {
    info <- .round_info(rounds[i])
    cli::cli_h2("[{i}/{length(rounds)}] {info$round} ({info$period})")
    files <- mospiR::download_dataset(
      info$idno, file.path(raw_dir, info$idno), api_key,
      overwrite = overwrite
    )
    if (length(files) == 0) {
      cli::cli_alert_danger("{info$round}: nothing downloaded")
      failed <- c(failed, info$round)
    } else {
      cli::cli_alert_success("{info$round}: {length(files)} file{?s}")
    }
  }
  if (length(failed) > 0) {
    cli::cli_warn("Download failed for {.val {failed}}. Run again to retry.", class = "ics_download_failed")
  }
  invisible(raw_dir)
}

#' Local status of each round
#'
#' Count the downloaded files and built Parquet tables of each round.
#'
#' @param raw_dir Directory of raw downloads, as given to [ics_download()].
#'   `NULL` skips the download columns.
#' @param data_dir Directory of Parquet files, as given to [ics_build()].
#'   `NULL` skips the build columns.
#' @return [ics_rounds()] with the added columns `raw_files`, `raw_mb`,
#'   `tables` and `harmonized` (rows in `consumption.parquet`). Counts are
#'   0 for a directory that is `NULL`; `harmonized` is `NA` (with a warning)
#'   for a `consumption.parquet` that [ics_harmonize()] did not write.
#' @export
#' @examples
#' ics_status(data_dir = ics_example_dir())
ics_status <- function(raw_dir = NULL, data_dir = NULL) {
  out <- ICS_ROUNDS
  out$raw_files <- 0L
  out$raw_mb <- 0
  out$tables <- 0L
  out$harmonized <- 0L

  if (!is.null(raw_dir)) {
    for (i in seq_len(nrow(out))) {
      info <- file.info(list.files(file.path(raw_dir, out$idno[i]), full.names = TRUE))
      info <- info[!info$isdir, ]
      out$raw_files[i] <- nrow(info)
      out$raw_mb[i] <- round(sum(info$size) / 1e6, 1)
    }
  }

  if (!is.null(data_dir)) {
    out$tables <- .built_tables(data_dir, out$round)
    out$harmonized <- .harmonized_counts(data_dir, out$round)
  }
  out
}

#' Number of Parquet tables per round in data_dir
#' @noRd
.built_tables <- function(data_dir, rounds) {
  files <- list.files(data_dir, pattern = "\\.parquet$")
  vapply(rounds, function(r) sum(startsWith(files, paste0(r, "_"))), integer(1), USE.NAMES = FALSE)
}

#' Rows per round in consumption.parquet (0 when absent)
#'
#' Read from the Parquet footer: ics_harmonize() writes one round per row
#' group. A file written another way gives `NA` and a warning to rerun it.
#' @noRd
.harmonized_counts <- function(data_dir, rounds) {
  path <- file.path(data_dir, "consumption.parquet")
  if (!file.exists(path)) {
    return(rep(0L, length(rounds)))
  }
  groups <- .duckdb_exec(sprintf(paste(
    "SELECT stats_min_value AS nss_round, stats_max_value AS mx, row_group_num_rows AS n",
    "FROM parquet_metadata(%s) WHERE path_in_schema = 'nss_round'"
  ), .sql_str(normalizePath(path))))
  if (!isTRUE(all(groups$nss_round == groups$mx))) {
    cli::cli_warn("{.path {path}} was not written by {.fn ics_harmonize}; rerun it to get row counts.")
    return(rep(NA_integer_, length(rounds)))
  }
  n <- tapply(groups$n, groups$nss_round, sum)
  res <- as.integer(n[rounds])
  res[is.na(res)] <- 0L
  res
}
