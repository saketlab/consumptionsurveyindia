# Table access and listing

#' Access a data table
#'
#' Return a lazy `tbl_dbi` reference to a registered Parquet table.
#' Use [dplyr::collect()] to materialise the query.
#'
#' @param con A DBI connection from [ics_connect()].
#' @param table Table name as string.
#' @return A lazy `tbl_dbi`.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_table(con, "consumption") |>
#'   dplyr::count(nss_round) |>
#'   dplyr::collect()
#' ics_disconnect(con)
ics_table <- function(con, table) {
  .check_con(con)
  available <- ics_tables(con)
  if (!table %in% available) {
    cli::cli_abort(c(
      "Table {.val {table}} not found.",
      "i" = "Available tables: {.val {available}}"
    ))
  }
  dplyr::tbl(con, table)
}

#' List available data tables
#'
#' Return names of all registered data tables, excluding metadata
#' and label tables.
#'
#' @param con A DBI connection from [ics_connect()].
#' @return Character vector of table names.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_tables(con)
#' ics_disconnect(con)
ics_tables <- function(con) {
  .check_con(con)
  all_tbls <- DBI::dbListTables(con)
  # labels.duckdb metadata and the state concordance registered by state queries
  exclude <- c("meta_variable_labels", "meta_value_labels", "ics_state_codes")
  setdiff(all_tbls, exclude)
}
