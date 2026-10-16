# Survey design wrapper for NSS complex sampling

#' Create survey design object
#'
#' Construct a [survey::svydesign()] object from consumption data,
#' accounting for the NSS multi-stage stratified sampling design.
#' Survey weight columns vary by round; this function uses sensible
#' defaults that work for most rounds.
#'
#' @param df A data frame (collected, not lazy) with weight, PSU,
#'   and stratum columns.
#' @param weight_col Name of the weight column. Default `"weight"`.
#' @param psu_col Name of the PSU (first-stage unit) column. Default `"fsu"`.
#' @param strata_col Name of the stratum column. Default `"strm"`.
#' Strata with a single PSU are common in NSS data. Set
#' `options(survey.lonely.psu = "adjust")` before estimating if needed.
#'
#' @return A `survey.design` object.
#' @export
#' @examples
#' if (requireNamespace("survey", quietly = TRUE)) {
#'   df <- data.frame(
#'     value = c(120, 80, 95, 150, 60, 110),
#'     weight = c(1.2, 0.8, 1.0, 1.5, 0.9, 1.1),
#'     fsu = c(1, 1, 2, 2, 3, 4),
#'     strm = c(1, 1, 1, 1, 2, 2)
#'   )
#'   des <- ics_svydesign(df)
#'   survey::svymean(~value, des)
#' }
ics_svydesign <- function(df,
                          weight_col = "weight",
                          psu_col = "fsu",
                          strata_col = "strm") {
  if (!requireNamespace("survey", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg survey} is required. Install with {.code install.packages('survey')}.")
  }

  .check_columns(df, c(weight_col, psu_col, strata_col), "survey data")

  wt_formula <- stats::as.formula(paste0("~", weight_col))
  psu_formula <- stats::as.formula(paste0("~", psu_col))
  strata_formula <- stats::as.formula(paste0("~", strata_col))

  survey::svydesign(
    ids     = psu_formula,
    strata  = strata_formula,
    weights = wt_formula,
    data    = df,
    nest    = TRUE
  )
}
