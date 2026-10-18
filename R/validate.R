# Internal validation helpers

#' Check that a DBI connection is valid
#' @param con A DBI connection object.
#' @noRd
.check_con <- function(con) {
  if (is.null(con) || !inherits(con, "DBIConnection") || !DBI::dbIsValid(con)) {
    cli::cli_abort("Invalid or closed connection. Call {.fn ics_connect} first.")
  }
  invisible(con)
}

#' Validate round names against the registry
#' @param round Character vector of round identifiers.
#' @noRd
.validate_round <- function(round) {
  bad <- setdiff(round, ICS_ROUNDS$round)
  if (length(bad) > 0L) {
    cli::cli_abort(c(
      "Unknown round{?s}: {.val {bad}}",
      "i" = "Available rounds: {.val {ICS_ROUNDS$round}}"
    ))
  }
  invisible(round)
}

#' Validate that required columns exist in a data frame
#' @param df A data frame.
#' @param required Character vector of required column names.
#' @param context Description for error message.
#' @noRd
.check_columns <- function(df, required, context = "data frame") {
  missing <- setdiff(required, names(df))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      "Missing required columns in {context}:",
      "x" = "{.val {missing}}"
    ))
  }
  invisible(df)
}
