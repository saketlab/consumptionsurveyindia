# NSS Consumption Expenditure Survey Round Registry

#' Round registry: one row per MOSPI dataset
#'
#' `idno` is the dataset ID on microdata.gov.in. The 66th and 68th rounds
#' have two datasets each (Type 1 and Type 2 schedules). `households` is
#' the number sampled in the survey, where the survey report gives it.
#' @noRd
ICS_ROUNDS <- tibble::tribble(
  ~round, ~year, ~period, ~idno, ~households,
  "38th", 1983L, "Jan - Dec 1983", "DDI-IND-MOSPI-NSSO-38Rnd-Sch1.0-1983", NA_integer_,
  "43rd", 1988L, "Jul 1987 - Jun 1988", "DDI-IND-MOSPI-NSSO-43Rnd-Sch1.0-1987", NA_integer_,
  "45th", 1990L, "Jul 1989 - Jun 1990", "DDI-IND-MOSPI-NSSO-45Rnd-Sch1.0-1989", NA_integer_,
  "46th", 1991L, "Jul 1990 - Jun 1991", "DDI-IND-MOSPI-NSSO-46Rnd-Sch1.0-1990", NA_integer_,
  "47th", 1991L, "Jul - Dec 1991", "DDI-IND-MOSPI-NSSO-47Rnd-Sch1.0-1991", NA_integer_,
  "48th", 1992L, "Jan - Dec 1992", "DDI-IND-MOSPI-NSSO-48Rnd-Sch1.0-1992", NA_integer_,
  "49th", 1993L, "Jan - Jun 1993", "DDI-IND-MOSPI-NSSO-49Rnd-Sch1.0-1993", NA_integer_,
  "50th", 1994L, "Jul 1993 - Jun 1994", "DDI-IND-MOSPI-NSSO-50Rnd-Sch1.0-1993-94", NA_integer_,
  "51st", 1995L, "Jul 1994 - Jun 1995", "DDI-IND-MOSPI-NSSO-51Rnd-Sch1.0-1994", NA_integer_,
  "52nd", 1996L, "Jul 1995 - Jun 1996", "DDI-IND-MOSPI-NSSO-52Rnd-Sch1.0-1995", NA_integer_,
  "53rd", 1997L, "Jan - Dec 1997", "DDI-IND-MOSPI-NSSO-53Rnd-Sch1.0-1997", NA_integer_,
  "54th", 1998L, "Jan - Jun 1998", "DDI-IND-MOSPI-NSSO-54Rnd-Sch1.0-1998", NA_integer_,
  "55th", 2000L, "Jul 1999 - Jun 2000", "DDI-IND-MOSPI-NSSO-55Rnd-Sch1-July1999-June2000", 120000L,
  "56th", 2001L, "Jul 2000 - Jun 2001", "DDI-IND-MOSPI-NSSO-56Rnd-Sch1-July2000-June2001", NA_integer_,
  "57th", 2002L, "Jul 2001 - Jun 2002", "DDI-IND-MOSPI-NSSO-57Rnd-Sch1.0-2001", NA_integer_,
  "58th", 2002L, "Jul - Dec 2002", "DDI-IND-MOSPI-NSSO-58Rnd-Sch1.0-2002", NA_integer_,
  "59th", 2003L, "Jan - Dec 2003", "DDI-IND-MOSPI-NSSO-59Rnd-Sch1.0-2003", NA_integer_,
  "60th", 2004L, "Jan - Jun 2004", "DDI-IND-MOSPI-NSSO-60Rnd-Sch1-Jan-June2004", NA_integer_,
  "61st", 2005L, "Jul 2004 - Jun 2005", "DDI-IND-MOSPI-NSSO-61Rnd-Sch1-July2004-June2005", 124644L,
  "62nd", 2006L, "Jul 2005 - Jun 2006", "DDI-IND-MOSPI-NSSO-62Rnd-Sch1.0-2005-06", NA_integer_,
  "63rd", 2007L, "Jul 2006 - Jun 2007", "DDI-IND-MOSPI-NSSO-63Rnd-Sch1.0-2006-07", NA_integer_,
  "64th", 2008L, "Jul 2007 - Jun 2008", "IND-NSSO-HCES-2007-v1", NA_integer_,
  "66th-T1", 2010L, "Jul 2009 - Jun 2010", "DDI-IND-NSSO-66-SCHEDULE-1.0T1", NA_integer_,
  "66th-T2", 2010L, "Jul 2009 - Jun 2010", "DDI-IND-NSSO-66-SCHEDULE-1.0T2", NA_integer_,
  "68th-T1", 2012L, "Jul 2011 - Jun 2012", "DDI-IND-MOSPI-NSSO-68Rnd-Sch1.0-July2011-June2012", 101662L,
  "68th-T2", 2012L, "Jul 2011 - Jun 2012", "DDI-IND-MOSPI-NSSO-68Rnd-Sch2.0-July2011-June2012", 101662L,
  "HCES-2022-23", 2023L, "Aug 2022 - Jul 2023", "DDI-IND-MOSPI-NSSO-HCES22-23", 261746L,
  "HCES-2023-24", 2024L, "Aug 2023 - Jul 2024", "DDI-IND-MOSPI-NSS-HCES23-24", NA_integer_
)
ICS_ROUNDS$survey <- sub("-T[12]$", "", ICS_ROUNDS$round)
# The three-visit HCES design starts with HCES 2022-23
ICS_ROUNDS$era <- ifelse(ICS_ROUNDS$year >= 2023L, "post2022", "pre2022")

#' List available consumption expenditure survey rounds
#'
#' Returns a tibble of all registered NSS/HCES datasets, with survey
#' period, year, era classification, and MOSPI dataset identifier. The
#' 66th and 68th rounds each have two datasets (Type 1 and Type 2
#' schedules), so there are 28 rows for 26 surveys.
#'
#' @return A tibble with columns: `round`, `year`, `period`, `idno`,
#'   `households` (households sampled in the survey; `NA` where unknown),
#'   `survey` (`round` without the `-T1`/`-T2` schedule suffix), `era`.
#' @export
#' @examples
#' ics_rounds()
ics_rounds <- function() {
  ICS_ROUNDS
}

#' Look up one round in the registry
#' @noRd
.round_info <- function(round) {
  as.list(ICS_ROUNDS[ICS_ROUNDS$round == round, ])
}
