#' Published NSS estimates of calorie, protein and fat intake
#'
#' Returns the tables of the NSS reports "Nutritional Intake in India" as
#' printed: Report 405 (50th round, 1993-94), 471 (55th, 1999-2000),
#' 513 (61st, 2004-05), 540 (66th, 2009-10) and 560 (68th, 2011-12). The
#' tables give per capita and per consumer unit intake per day of calories,
#' protein and fat by State and sector, by MPCE class (all-India), and the
#' share of calories and protein from food groups. Time-series tables in the
#' reports also reprint the 27th (1972-73) and 38th (1983) rounds.
#'
#' Five PDF text engines read each value and at least three agree on it
#' (`verification`). The extraction scripts and the list of pages are in
#' `data-raw/nutrition_intake/` of the source package.
#'
#' The 66th and 68th rounds give two sets of estimates: Schedule Type 1
#' (30-day recall for all food) and Type 2 (7-day recall for some food). Use
#' Type 1 to compare with earlier rounds. For the 68th round, Report 560 also
#' gives Type 1 intake "adjusted" for meals served to non-members
#' (`variant`).
#'
#' @param type `"cells"` (default) for the values as printed, one row per
#'   value; `"hces"` for Table 1 of the MoSPI press note "Nutritional Intake
#'   in India" (2 July 2025): all-India per capita and per consumer unit
#'   intake in HCES 2022-23 and 2023-24;
#'   `"derived"` for an all-India summary per round and sector, with
#'   carbohydrate and the percent of energy from protein, fat and
#'   carbohydrate calculated with the Atwater factors 4/9/4. The NSS reports
#'   calculate calories from food-specific values of the National Institute
#'   of Nutrition (NIN), so derived carbohydrate is the energy that is not
#'   from protein or fat, at 4 kcal/g.
#' @return A tibble. For `type = "cells"`: `report_no`, `source_table`,
#'   `page` (PDF page), `nss_round` and `survey_year` (of the value, which
#'   can be an earlier round than the report), `schedule`, `geography` (as
#'   printed), `state_code` (see [ICS_STATE_CODES]), `level` (`"state"` or
#'   `"all_india"`), `sector`, `mpce_basis`, `mpce_class`, `variant`, `per`
#'   (`"per_capita"` or `"per_consumer_unit"`), `food_group`, `nutrient`,
#'   `value`, `unit`, `value_printed` and `verification`. For `type = "hces"`:
#'   `source`, `page`, `nss_round`, `sector`, `per`, `nutrient`, `value`, `unit`
#'   and `verification`.
#' @export
#' @examples
#' intake <- ics_published_nutrient_intake()
#' subset(intake, level == "all_india" & per == "per_capita" &
#'   nutrient == "protein_g" & source_table == "Statement 3S")
#' ics_published_nutrient_intake("derived")
#' ics_published_nutrient_intake("hces")
ics_published_nutrient_intake <- function(type = c("cells", "derived", "hces")) {
  type <- match.arg(type)
  if (type == "hces") {
    path <- system.file("extdata", "validation", "published_nutrient_intake_hces.csv",
      package = "consumptionsurveyindia", mustWork = TRUE
    )
    return(tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE)))
  }
  file <- if (type == "cells") {
    "published_nutrient_intake.csv.gz"
  } else {
    "published_nutrient_intake_derived.csv"
  }
  path <- system.file("extdata", "validation", file,
    package = "consumptionsurveyindia", mustWork = TRUE
  )
  # readr-style column types: "c" character, "i" integer, "d" double
  col_types <- if (type == "cells") {
    paste0("cci", strrep("c", 13), "d", "ccc")
  } else {
    paste0(strrep("c", 5), strrep("d", 7), "ccc")
  }
  header <- strsplit(readLines(path, n = 1L), ",", fixed = TRUE)[[1]]
  out <- arrow::read_csv_arrow(path,
    col_names = header, col_types = col_types, skip = 1L,
    as_data_frame = TRUE
  )
  out <- tibble::as_tibble(out)
  dplyr::mutate(out, dplyr::across(
    dplyr::where(is.character), ~ dplyr::na_if(.x, "")
  ))
}
