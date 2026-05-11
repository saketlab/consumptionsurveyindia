# NSS Consumption Expenditure Survey Round Registry

#' Round metadata for consumption expenditure surveys
#'
#' Internal registry of NSS/HCES rounds with dataset identifiers,
#' time periods, format information, and era classification.
#' @noRd
ICS_ROUNDS <- list(
  "38th" = list(
    period = "Jan - Dec 1983",
    year = 1983L,
    idno = NULL,
    format = "fwf",
    era = "pre2022",
    schedule = "1.0",
    description = "Consumer Expenditure Survey, 38th Round"
  ),
  "43rd" = list(
    period = "Jul 1987 - Jun 1988",
    year = 1988L,
    idno = NULL,
    format = "fwf",
    era = "pre2022",
    schedule = "1.0",
    description = "Consumer Expenditure Survey, 43rd Round"
  ),
  "50th" = list(
    period = "Jul 1993 - Jun 1994",
    year = 1994L,
    idno = NULL,
    format = "fwf",
    era = "pre2022",
    schedule = "1.0",
    description = "Consumer Expenditure Survey, 50th Round"
  ),
  "55th" = list(
    period = "Jul 1999 - Jun 2000",
    year = 2000L,
    idno = "IND-NSSO-CES-55th-1999-2000",
    format = "nesstar",
    era = "pre2022",
    schedule = "1.0",
    description = "Consumer Expenditure Survey, 55th Round"
  ),
  "61st" = list(
    period = "Jul 2004 - Jun 2005",
    year = 2005L,
    idno = "IND-NSSO-CES-61st-2004-2005",
    format = "nesstar",
    era = "pre2022",
    schedule = "1.0",
    description = "Consumer Expenditure Survey, 61st Round"
  ),
  "66th" = list(
    period = "Jul 2009 - Jun 2010",
    year = 2010L,
    idno = "IND-NSSO-CES-66th-2009-2010",
    format = "nesstar",
    era = "pre2022",
    schedule = "1.0",
    description = "Consumer Expenditure Survey, 66th Round"
  ),
  "68th" = list(
    period = "Jul 2011 - Jun 2012",
    year = 2012L,
    idno = "IND-NSSO-CES-68th-2011-2012",
    format = "nesstar",
    era = "pre2022",
    schedule = "1.0",
    description = "Consumer Expenditure Survey, 68th Round"
  ),
  "HCES-2022-23" = list(
    period = "Aug 2022 - Jul 2023",
    year = 2023L,
    idno = "IND-NSO-HCES-2022-2023",
    format = "nesstar",
    era = "post2022",
    schedule = "FDQ+CSQ+DGQ",
    description = "Household Consumption Expenditure Survey 2022-23"
  ),
  "HCES-2023-24" = list(
    period = "Aug 2023 - Jul 2024",
    year = 2024L,
    idno = "IND-NSO-HCES-2023-2024",
    format = "nesstar",
    era = "post2022",
    schedule = "FDQ+CSQ+DGQ",
    description = "Household Consumption Expenditure Survey 2023-24"
  )
)

#' List available consumption expenditure survey rounds
#'
#' Returns a tibble summarising all registered NSS/HCES rounds,
#' including survey period, year, data format, era classification,
#' and MOSPI dataset identifier.
#'
#' @return A tibble with columns: `round`, `period`, `year`, `format`,
#'   `era`, `schedule`, `idno`, `description`.
#' @export
#' @examples
#' ics_rounds()
ics_rounds <- function() {
  rows <- lapply(names(ICS_ROUNDS), function(nm) {
    r <- ICS_ROUNDS[[nm]]
    tibble::tibble(
      round       = nm,
      period      = r$period,
      year        = r$year,
      format      = r$format,
      era         = r$era,
      schedule    = r$schedule,
      idno        = r$idno %||% NA_character_,
      description = r$description
    )
  })
  dplyr::bind_rows(rows)
}
