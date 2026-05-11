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

#' Safely extract a column, returning NA if missing
#' @param df A data frame.
#' @param col Column name as string.
#' @param type One of "numeric" or "integer".
#' @noRd
.safe_col <- function(df, col, type = c("numeric", "integer")) {
  type <- match.arg(type)
  if (col %in% names(df)) {
    return(df[[col]])
  }
  na_val <- switch(type,
    numeric = NA_real_,
    integer = NA_integer_
  )
  rep(na_val, nrow(df))
}

#' Validate round name against registry
#' @param round Character string round identifier.
#' @noRd
.validate_round <- function(round) {
  valid <- names(ICS_ROUNDS)
  if (!round %in% valid) {
    cli::cli_abort(c(
      "Unknown round: {.val {round}}",
      "i" = "Available rounds: {.val {valid}}"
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
