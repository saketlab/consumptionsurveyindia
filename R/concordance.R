# Food item and state code concordance
#
# The item-to-food-group mapping comes from the authoritative HCES item
# catalogue (hces_item_catalogue.csv), NOT from numeric range matching.
# Item codes in the HCES are organized by questionnaire SECTION, not by
# food group — codes 003-007 are milk products, not cereals, even though
# they fall in the "low" numeric range.

# ---------------------------------------------------------------------------
# Item catalogue (authoritative classification)
# ---------------------------------------------------------------------------

#' HCES item catalogue
#'
#' Load the complete HCES item catalogue with item codes, names,
#' food group categories, questionnaire sections, and recall periods.
#' This is the authoritative mapping of item codes to food groups.
#'
#' Item codes are organized by questionnaire section (5.1, 5.2, 6.1, ...),
#' NOT by numeric order. For example, codes 003-007 are milk products
#' (section 6.1), not cereals (section 5.1).
#'
#' @return A tibble with columns:
#' \describe{
#'   \item{item_code}{3-digit item code (character, zero-padded)}
#'   \item{item_name}{Human-readable item description}
#'   \item{category}{Level-1 food group (13 categories)}
#'   \item{section}{Questionnaire section (e.g., "5.1", "6.2", "7.1")}
#'   \item{recall_days}{Recall period: 30 (monthly) or 7 (weekly)}
#' }
#' @export
#' @examples
#' cat <- ics_item_catalogue()
#' # What food group is item 102 (Rice)?
#' cat[cat$item_code == "102", ]
#' # All milk products
#' cat[cat$category == "Milk & Milk Products", ]
ics_item_catalogue <- function() {
  .read_concordance("hces_item_catalogue.csv", colClasses = c(item_code = "character"))
}

#' Food group categories
#'
#' Returns the 13 Level-1 food group categories used in the HCES,
#' with counts of items in each group and the recall period.
#'
#' @return A tibble with columns: `category`, `n_items`, `recall_days`,
#'   `sections`.
#' @export
#' @examples
#' ics_food_groups()
ics_food_groups <- function() {
  cat <- ics_item_catalogue()
  cat |>
    dplyr::group_by(.data$category) |>
    dplyr::summarise(
      n_items = dplyr::n(),
      recall_days = unique(.data$recall_days)[1],
      sections = paste(unique(.data$section), collapse = ", "),
      .groups = "drop"
    )
}

# Block 5 non-food groups of pre-2022 rounds; HCES has none
ICS_NON_FOOD_GROUPS <- c("Pan Tobacco & Intoxicants", "Fuel & Light", "Non-food")

#' Item codes of each round
#'
#' Item codes differ between rounds: 190 is potato in the 56th round,
#' vanaspati in the 66th and eggs from the 68th. This table gives each
#' numeric-code round its own code list, read from the round's schedule,
#' report or DDI (`data-raw/build_item_codes.R`). The 57th-62nd rounds store
#' item names, not codes, and are not in it.
#'
#' @param round Optional round name(s) to filter to.
#' @return A tibble with columns `round`, `item_code`, `item_name`, `unit`
#'   (unit of the harmonized `quantity`), `food_group`, `is_subtotal` and
#'   `source` (document and page).
#' @export
#' @examples
#' items <- ics_item_codes()
#' # Code 190 across rounds
#' items[items$item_code == "190", c("round", "item_name")]
ics_item_codes <- function(round = NULL) {
  items <- .read_concordance("item_codes_by_round.csv", colClasses = c(item_code = "character"), na.strings = "")
  if (is.null(round)) {
    return(items)
  }
  .validate_round(round)
  items[items$round %in% round, ]
}

#' Subtotal item codes to exclude from analysis
#'
#' Returns the item codes that represent sub-totals (e.g., 129 = cereals
#' sub-total). These should be excluded when computing aggregates to avoid
#' double-counting. The codes differ by round: 189 is the edible oil
#' sub-total in the 68th round but salt in the 66th.
#'
#' @param round Round name. Default HCES 2022-23.
#' @return Character vector of subtotal item codes.
#' @export
#' @examples
#' ics_subtotal_codes()
#' ics_subtotal_codes("66th-T1")
ics_subtotal_codes <- function(round = "HCES-2022-23") {
  items <- ics_item_codes(round)
  items$item_code[items$is_subtotal]
}

# ---------------------------------------------------------------------------
# Classification functions
# ---------------------------------------------------------------------------

#' Classify item codes to food groups
#'
#' Map HCES 2022-23 item codes to their Level-1 food group category using
#' the [ics_item_catalogue()]. Codes of other rounds mean other items; use
#' [ics_item_codes()] for them. This is a lookup-based classification,
#' NOT numeric-range-based, because HCES item codes are organized by
#' questionnaire section, not by food group.
#'
#' @param item_codes Character or integer vector of item codes.
#' @return A tibble with columns: `item_code`, `item_name`, `category`,
#'   `section`, `recall_days`.
#' @export
#' @examples
#' ics_classify_items(c("102", "003", "170"))
#' # 102 = Rice (Cereals), 003 = Paneer (Milk), 170 = Salt (Sugar & Salt)
ics_classify_items <- function(item_codes) {
  cat <- ics_item_catalogue()
  codes <- formatC(as.integer(item_codes), width = 3, flag = "0")
  result <- cat[match(codes, cat$item_code), ]
  result$item_code <- codes
  result
}

#' Add food group columns to a data frame
#'
#' Adds `item_name`, `food_group`, `section`, and `recall_days` columns
#' to a data frame containing an `item_code` column. Also flags subtotal
#' rows. Codes are looked up in each row's round ([ics_item_codes()]), read
#' from an `nss_round` column, or HCES 2022-23 without one; `section` and
#' `recall_days` are `NA` outside HCES.
#'
#' @param df A data frame with an `item_code` column.
#' @param exclude_subtotals If `TRUE` (default), remove subtotal rows.
#' @return The input data frame with additional columns.
#' @export
#' @examples
#' df <- data.frame(item_code = c("102", "003", "170", "129"))
#' ics_map_food_groups(df)
#' ics_map_food_groups(df, exclude_subtotals = FALSE)
#' # 190 is potato in the 56th round, eggs in HCES
#' ics_map_food_groups(data.frame(nss_round = c("56th", "HCES-2022-23"), item_code = "190"))
ics_map_food_groups <- function(df, exclude_subtotals = TRUE) {
  codes <- formatC(as.integer(df$item_code), width = 3, flag = "0")
  rounds <- if ("nss_round" %in% names(df)) as.character(df$nss_round) else rep("HCES-2022-23", nrow(df))

  items <- ics_item_codes()
  idx <- match(paste(rounds, codes), paste(items$round, items$item_code))
  df$item_name <- items$item_name[idx]
  df$food_group <- items$food_group[idx]
  df$is_subtotal <- items$is_subtotal[idx] %in% TRUE

  # Sections and recall periods exist for the HCES catalogue codes only
  cat <- ics_item_catalogue()
  hces <- ICS_ROUNDS$era[match(rounds, ICS_ROUNDS$round)] %in% "post2022"
  cidx <- ifelse(hces, match(codes, cat$item_code), NA_integer_)
  df$section <- cat$section[cidx]
  df$recall_days <- cat$recall_days[cidx]

  if (exclude_subtotals) {
    df <- df[!df$is_subtotal, ]
  }
  df
}

# ---------------------------------------------------------------------------
# Recall period normalization
# ---------------------------------------------------------------------------

#' Normalize expenditure values to monthly
#'
#' Items with 7-day recall periods need to be multiplied by 30/7 to
#' get monthly expenditure. Items with 30-day recall are unchanged.
#' [ics_harmonize()] already applies this: `quantity` and `value` in
#' `consumption.parquet` are 30-day amounts, and its `recall_days` column
#' keeps the original period. Use this function on raw tables only.
#'
#' @param value Numeric vector of expenditure values.
#' @param recall_days Integer vector of recall periods (7 or 30).
#' @return Numeric vector of monthly-normalized values.
#' @export
#' @examples
#' # A 7-day value scaled to 30 days; 30-day values are unchanged
#' ics_normalize_monthly(c(70, 300), recall_days = c(7L, 30L))
ics_normalize_monthly <- function(value, recall_days) {
  ifelse(recall_days == 7L, value * 30 / 7, value)
}

# ---------------------------------------------------------------------------
# Per-round concordance files (CSV-based)
# ---------------------------------------------------------------------------

#' Get food item concordance table
#'
#' Load the per-round food item concordance. For HCES 2022-23 and
#' 2023-24, this is derived from [ics_item_catalogue()]. For older
#' rounds, concordance tables map round-specific codes to the
#' harmonized HCES scheme.
#'
#' @param round Optional round name to filter to.
#' @param era Optional era filter: `"pre2022"`, `"post2022"`, or `"all"`.
#' @return A tibble.
#' @export
#' @examples
#' ics_food_concordance(era = "post2022")
ics_food_concordance <- function(round = NULL, era = "all") {
  conc <- .read_concordance("food_items.csv")
  if (!is.null(round)) conc <- dplyr::filter(conc, .data$round == !!round)
  if (era != "all") conc <- dplyr::filter(conc, .data$era == !!era)
  conc
}

#' Get state code concordance table
#'
#' NSS state codes differ by round. The 38th-56th rounds use alphabetical
#' code lists, which changed in the 44th, 49th and 56th rounds; the 57th-68th
#' rounds use census 2001 codes; HCES 2022-23 and 2023-24 add 36 Telangana
#' and 37 Ladakh and use 25 for the merged Dadra & Nagar Haveli and Daman &
#' Diu. Each row maps the `state` value of one round in `consumption` to a
#' name. The query functions that return `state_name` join on round and code
#' through this table. Built by `data-raw/build_state_codes.R` from the NSS
#' state code lists, and checked against published state estimates by
#' `data-raw/validation/validate_states.R`.
#'
#' @param round Optional round name to filter to.
#' @return A tibble with columns `round`, `original_code` (the `state`
#'   value in `consumption`), `harmonized_code` (the census code of the
#'   state, see [ICS_STATE_CODES]; 30 for "Goa, Daman & Diu" in the 38th and
#'   43rd rounds) and `state_name`. A state that was later split keeps its
#'   name: Bihar before the 56th round includes Jharkhand.
#' @export
#' @examples
#' ics_state_concordance()
ics_state_concordance <- function(round = NULL) {
  conc <- .read_concordance("state_codes.csv")
  if (!is.null(round)) conc <- dplyr::filter(conc, .data$round == !!round)
  conc
}

#' Get the HCES district list
#'
#' Map HCES state, NSS region and district codes to district names. This is
#' the district list of HCES 2022-23 and 2023-24 (Appendix I of the HCES
#' 2022-23 instructions, Vol I). Other rounds number districts in other
#' ways; use [ics_districts()] for them.
#'
#' @return A tibble with columns: `state_code`, `state_name`,
#'   `nss_region_code`, `district_name`, `hces_district_code`.
#' @export
#' @examples
#' ics_district_crosswalk()
ics_district_crosswalk <- function() {
  .read_concordance("nss_district_crosswalk.csv")
}

#' Read a bundled concordance CSV as a tibble
#' @param file File name in `inst/extdata/concordance/`.
#' @param ... Passed to [utils::read.csv()].
#' @noRd
.read_concordance <- function(file, ...) {
  path <- system.file("extdata", "concordance", file, package = "consumptionsurveyindia")
  if (!nzchar(path)) {
    cli::cli_abort("Concordance file {.file {file}} not found. The package installation may be corrupt.")
  }
  tibble::as_tibble(utils::read.csv(path, stringsAsFactors = FALSE, ...))
}
