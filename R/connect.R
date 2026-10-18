# Database connection management

#' Connect to consumption expenditure data
#'
#' Open an in-memory DuckDB connection, register all Parquet files in
#' `data_dir` as views, and attach the labels database. All queries are
#' lazy-evaluated via dplyr; call [dplyr::collect()] to materialise.
#'
#' @param data_dir Path to directory containing Parquet files and
#'   `labels.duckdb`. If `NULL`, uses `getOption("ics.data_dir")`.
#' @param read_only Logical; if `TRUE` (default), open labels database
#'   in read-only mode.
#' @return A DBI connection object (DuckDB).
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_tables(con)
#' ics_disconnect(con)
ics_connect <- function(data_dir = NULL, read_only = TRUE) {
  data_dir <- data_dir %||% getOption("ics.data_dir")
  if (is.null(data_dir)) {
    cli::cli_abort(c(
      "No data directory specified.",
      "i" = "Pass {.arg data_dir} or set {.code options(ics.data_dir = '...')}.",
      "i" = "Run {.fn ics_build} first to generate the data files."
    ))
  }

  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  # Find all parquet files

  pq_files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  if (length(pq_files) == 0L) {
    cli::cli_abort(c(
      "No Parquet files found in {.path {data_dir}}.",
      "i" = "Run {.fn ics_build} to generate data files."
    ))
  }

  # Open in-memory DuckDB

  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), dbdir = ":memory:")

  # Register each parquet file as a view
  for (pq in pq_files) {
    tbl_name <- tools::file_path_sans_ext(basename(pq))
    sql <- sprintf(
      "CREATE VIEW \"%s\" AS SELECT * FROM read_parquet('%s')",
      tbl_name, pq
    )
    tryCatch(
      DBI::dbExecute(con, sql),
      error = function(e) {
        cli::cli_warn("Failed to register {.file {basename(pq)}}: {conditionMessage(e)}")
      }
    )
  }

  # Attach labels database if present
  labels_path <- file.path(data_dir, "labels.duckdb")
  if (file.exists(labels_path)) {
    ro <- if (read_only) "READ_ONLY" else ""
    sql <- sprintf("ATTACH '%s' AS labels (%s)", labels_path, ro)
    tryCatch(
      DBI::dbExecute(con, sql),
      error = function(e) {
        cli::cli_warn("Failed to attach labels database: {conditionMessage(e)}")
      }
    )
  }

  # Store data_dir as connection attribute
  attr(con, "ics_data_dir") <- data_dir

  cli::cli_inform(c(
    "v" = "Connected to consumption data in {.path {data_dir}}",
    "i" = "{length(pq_files)} table{?s} registered"
  ))

  con
}

#' Disconnect from consumption expenditure data
#'
#' Close a DuckDB connection opened by [ics_connect()].
#'
#' @param con A DBI connection from [ics_connect()].
#' @return Invisibly returns `NULL`.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_disconnect(con)
ics_disconnect <- function(con) {
  .check_con(con)
  DBI::dbDisconnect(con, shutdown = TRUE)
  invisible(NULL)
}

#' Run one query on a throwaway in-memory DuckDB and return its result
#' @noRd
.duckdb_exec <- function(sql) {
  con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  if (grepl("^\\s*SELECT", sql)) DBI::dbGetQuery(con, sql) else DBI::dbExecute(con, sql)
}

.sql_str <- function(x) paste0("'", gsub("'", "''", x), "'")
