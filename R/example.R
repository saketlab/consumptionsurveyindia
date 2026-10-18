#' Path to the bundled example data
#'
#' The package ships a small sample of the harmonized `consumption` table
#' (about 4,000 item-level records from the NSS 68th round, Type 2 schedule,
#' and HCES 2022-23, up to 60 records per state and round) so that examples
#' and tests run without the full survey data. Estimates from it are not
#' representative; use [ics_build()] and [ics_harmonize()] for real analysis.
#'
#' @return Path to a directory containing `consumption.parquet`, suitable
#'   for [ics_connect()].
#' @export
#' @examples
#' ics_example_dir()
#' con <- ics_connect(ics_example_dir())
#' ics_tables(con)
#' ics_disconnect(con)
ics_example_dir <- function() {
  system.file("extdata", "sample", package = "consumptionsurveyindia", mustWork = TRUE)
}
