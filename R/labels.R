# Variable and value label lookups

#' Look up variable label
#'
#' Query the labels database for the human-readable label of a variable.
#'
#' @param con A DBI connection from [ics_connect()].
#' @param variable Variable name as string.
#' @param table Optional table name to narrow the search.
#' @return A tibble with columns: `table_name`, `variable`, `variable_label`.
#' @export
#' @examples
#' \dontrun{
#' # Requires labels.duckdb, written by ics_build()
#' con <- ics_connect("path/to/consumption_parquet")
#' ics_var_label(con, "multiplier")
#' ics_disconnect(con)
#' }
ics_var_label <- function(con, variable, table = NULL) {
  .check_con(con)

  sql <- "SELECT table_name, variable, variable_label FROM labels.meta_variable_labels WHERE LOWER(variable) = LOWER(?)"
  params <- list(variable)

  if (!is.null(table)) {
    sql <- paste(sql, "AND table_name = ?")
    params <- c(params, list(table))
  }

  DBI::dbGetQuery(con, sql, params = params) |>
    tibble::as_tibble()
}

#' Look up value labels
#'
#' Query the labels database for the code-to-label mapping of a
#' categorical variable.
#'
#' @param con A DBI connection from [ics_connect()].
#' @param variable Variable name as string.
#' @param table Optional table name.
#' @param as_vector If `TRUE`, return a named character vector instead
#'   of a tibble.
#' @return A tibble or named character vector.
#' @export
#' @examples
#' \dontrun{
#' # Requires labels.duckdb, written by ics_build()
#' con <- ics_connect("path/to/consumption_parquet")
#' ics_val_labels(con, "sector", as_vector = TRUE)
#' ics_disconnect(con)
#' }
ics_val_labels <- function(con, variable, table = NULL, as_vector = FALSE) {
  .check_con(con)

  sql <- "SELECT DISTINCT value, label FROM labels.meta_value_labels WHERE LOWER(variable) = LOWER(?)"
  params <- list(variable)

  if (!is.null(table)) {
    sql <- paste(sql, "AND table_name = ?")
    params <- c(params, list(table))
  }

  sql <- paste(sql, "ORDER BY value")

  result <- DBI::dbGetQuery(con, sql, params = params) |>
    tibble::as_tibble()

  if (as_vector && nrow(result) > 0L) {
    return(stats::setNames(result$label, as.character(result$value)))
  }

  result
}

#' Search variables by keyword
#'
#' Case-insensitive substring search on variable names and labels.
#'
#' @param con A DBI connection from [ics_connect()].
#' @param pattern Search string (substring match, not regex).
#' @param table Optional table name to narrow search.
#' @return A tibble with columns: `table_name`, `variable`, `variable_label`.
#' @export
#' @examples
#' \dontrun{
#' # Requires labels.duckdb, written by ics_build()
#' con <- ics_connect("path/to/consumption_parquet")
#' ics_search_vars(con, "religion")
#' ics_disconnect(con)
#' }
ics_search_vars <- function(con, pattern, table = NULL) {
  .check_con(con)

  # Escape SQL wildcards
  escaped <- gsub("\\\\", "\\\\\\\\", pattern)
  escaped <- gsub("%", "\\\\%", escaped)
  escaped <- gsub("_", "\\\\_", escaped)
  like_pattern <- paste0("%", escaped, "%")

  sql <- paste0(
    "SELECT table_name, variable, variable_label ",
    "FROM labels.meta_variable_labels ",
    "WHERE (variable ILIKE ? OR variable_label ILIKE ?)"
  )
  params <- list(like_pattern, like_pattern)

  if (!is.null(table)) {
    sql <- paste(sql, "AND table_name = ?")
    params <- c(params, list(table))
  }

  sql <- paste(sql, "ORDER BY table_name, variable")

  DBI::dbGetQuery(con, sql, params = params) |>
    tibble::as_tibble()
}
