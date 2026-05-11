# Codebook generation

#' Generate codebook
#'
#' Query the labels database for all variables and their value labels,
#' formatted as a browsable reference.
#'
#' @param con A DBI connection from [ics_connect()].
#' @param table Optional table name to filter to.
#' @param browse If `TRUE` (default in interactive sessions), open in
#'   DT datatable viewer.
#' @return A tibble with columns: `table`, `variable`, `variable_label`,
#'   `n_values`, `value_labels`.
#' @export
ics_codebook <- function(con, table = NULL, browse = interactive()) {
  .check_con(con)

  sql <- paste0(
    "SELECT vl.table_name AS \"table\", vl.variable, vl.variable_label, ",
    "COUNT(DISTINCT val.value) AS n_values, ",
    "STRING_AGG(CAST(val.value AS VARCHAR) || '=' || val.label, '; ' ",
    "  ORDER BY val.value) AS value_labels ",
    "FROM labels.meta_variable_labels vl ",
    "LEFT JOIN labels.meta_value_labels val ",
    "  ON vl.table_name = val.table_name AND vl.variable = val.variable "
  )

  if (!is.null(table)) {
    sql <- paste0(sql, "WHERE vl.table_name = '", table, "' ")
  }

  sql <- paste0(
    sql,
    "GROUP BY vl.table_name, vl.variable, vl.variable_label ",
    "ORDER BY vl.table_name, vl.variable"
  )

  result <- DBI::dbGetQuery(con, sql) |>
    tibble::as_tibble()

  if (browse && interactive() && requireNamespace("DT", quietly = TRUE)) {
    print(DT::datatable(result,
      filter = "top",
      options = list(pageLength = 50)
    ))
  }

  result
}
