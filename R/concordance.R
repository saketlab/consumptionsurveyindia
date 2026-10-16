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
  path <- system.file("extdata", "concordance", "hces_item_catalogue.csv",
    package = "consumptionsurveyindia"
  )
  if (!nzchar(path)) {
    cli::cli_abort("Item catalogue not found. Package installation may be corrupt.")
  }
  utils::read.csv(path, stringsAsFactors = FALSE, colClasses = c(
    item_code = "character"
  )) |>
    tibble::as_tibble()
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

#' Subtotal item codes to exclude from analysis
#'
#' Returns the item codes that represent sub-totals (e.g., 129 = cereals
#' sub-total, 159 = pulses sub-total). These should be excluded when
#' computing aggregates to avoid double-counting.
#'
#' @return Character vector of subtotal item codes.
#' @export
#' @examples
#' ics_subtotal_codes()
ics_subtotal_codes <- function() {
  c(
    "129", "139", "159", "169", "179", "189", "199",
    "219", "239", "249", "269", "279", "289", "299"
  )
}

# ---------------------------------------------------------------------------
# Classification functions
# ---------------------------------------------------------------------------

#' Classify item codes to food groups
#'
#' Map item codes to their Level-1 food group category using the
#' [ics_item_catalogue()]. This is a lookup-based classification,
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
#' rows.
#'
#' @param df A data frame with an `item_code` column.
#' @param exclude_subtotals If `TRUE` (default), remove subtotal rows.
#' @return The input data frame with additional columns.
#' @export
#' @examples
#' df <- data.frame(item_code = c("102", "003", "170", "129"))
#' ics_map_food_groups(df)
#' ics_map_food_groups(df, exclude_subtotals = FALSE)
ics_map_food_groups <- function(df, exclude_subtotals = TRUE) {
  cat <- ics_item_catalogue()

  # Ensure item_code is zero-padded character
  codes <- formatC(as.integer(df$item_code), width = 3, flag = "0")

  idx <- match(codes, cat$item_code)
  df$item_name <- cat$item_name[idx]
  df$food_group <- cat$category[idx]
  df$section <- cat$section[idx]
  df$recall_days <- cat$recall_days[idx]
  df$is_subtotal <- codes %in% ics_subtotal_codes()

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
  path <- system.file("extdata", "concordance", "food_items.csv",
    package = "consumptionsurveyindia"
  )
  if (!nzchar(path)) {
    cli::cli_abort("Food item concordance file not found.")
  }
  conc <- utils::read.csv(path, stringsAsFactors = FALSE) |>
    tibble::as_tibble()
  if (!is.null(round)) conc <- dplyr::filter(conc, .data$round == !!round)
  if (era != "all") conc <- dplyr::filter(conc, .data$era == !!era)
  conc
}

#' Get state code concordance table
#'
#' @param round Optional round name to filter to.
#' @return A tibble.
#' @export
#' @examples
#' ics_state_concordance()
ics_state_concordance <- function(round = NULL) {
  path <- system.file("extdata", "concordance", "state_codes.csv",
    package = "consumptionsurveyindia"
  )
  if (!nzchar(path)) cli::cli_abort("State code concordance file not found.")
  conc <- utils::read.csv(path, stringsAsFactors = FALSE) |>
    tibble::as_tibble()
  if (!is.null(round)) conc <- dplyr::filter(conc, .data$round == !!round)
  conc
}

#' Get NSS district crosswalk
#'
#' Map NSS region and district codes to district names.
#'
#' @return A tibble with columns: `state_code`, `nss_region_code`,
#'   `hces_district_code`, `district_name`.
#' @export
#' @examples
#' ics_district_crosswalk()
ics_district_crosswalk <- function() {
  path <- system.file("extdata", "concordance", "nss_district_crosswalk.csv",
    package = "consumptionsurveyindia"
  )
  if (!nzchar(path)) cli::cli_abort("District crosswalk not found.")
  utils::read.csv(path, stringsAsFactors = FALSE) |>
    tibble::as_tibble()
}

#' Get round metadata
#'
#' @return A tibble with round survey details.
#' @export
#' @examples
#' ics_round_metadata()
ics_round_metadata <- function() {
  path <- system.file("extdata", "concordance", "round_metadata.csv",
    package = "consumptionsurveyindia"
  )
  if (!nzchar(path)) cli::cli_abort("Round metadata file not found.")
  utils::read.csv(path, stringsAsFactors = FALSE) |>
    tibble::as_tibble()
}
