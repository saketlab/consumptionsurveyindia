# The indicators that the package can estimate: the function, the column and the groups of each one
.ICS_INDICATORS <- tibble::tribble(
  ~name, ~topic, ~label, ~unit, ~fun, ~column, ~by,
  "food_expenditure", "Expenditure", "Food expenditure per person per 30 days", "rupees", "ics_consumption_by_state", "value_per_capita", "state",
  "food_group_share", "Expenditure", "Share of food expenditure by food group", "percent", "ics_consumption_by_food_group", "spending_share", "round,state,sector",
  "nova_share", "Expenditure", "Share of food expenditure by NOVA processing group (ultra-processed food), HCES rounds", "percent", "ics_consumption_by_nova", "spending_share", "round,state,sector",
  "energy_kcal", "Nutrition", "Energy (calorie) intake per person per day", "kcal", "ics_nutrient_intake", "kcal", "sector,state",
  "protein_g", "Nutrition", "Protein intake per person per day", "g", "ics_nutrient_intake", "protein_g", "sector,state",
  "fat_g", "Nutrition", "Fat intake per person per day", "g", "ics_nutrient_intake", "fat_g", "sector,state",
  "carb_g", "Nutrition", "Carbohydrate intake per person per day", "g", "ics_nutrient_intake", "carb_g", "sector,state",
  "energy_from_protein", "Nutrition", "Share of energy from protein", "percent", "ics_nutrient_intake", "pct_energy_protein", "sector,state",
  "energy_from_fat", "Nutrition", "Share of energy from fat", "percent", "ics_nutrient_intake", "pct_energy_fat", "sector,state",
  "energy_from_carb", "Nutrition", "Share of energy from carbohydrate", "percent", "ics_nutrient_intake", "pct_energy_carb", "sector,state",
  "food_grams", "Quantity", "Weight of food as purchased per person per day", "g", "ics_food_intake", "grams", "sector,state",
  "food_grams_edible", "Quantity", "Weight of the edible part of food per person per day", "g", "ics_food_intake", "grams_edible", "sector,state",
  "item_expenditure", "Items", "Expenditure on the items that match a name, per person per 30 days (needs an item)", "rupees", "ics_query_item", "value_per_capita", "round,state,sector",
  "item_quantity", "Items", "Quantity of one item per person per 30 days, in the unit of the item (needs an item)", "item unit", "ics_query_item", "qty_per_capita", "round,state,sector",
  "item_households", "Items", "Households that report an item that matches a name (needs an item)", "percent", "ics_query_item", "pct_households", "round,state,sector"
)

#' List or search the consumption indicators
#'
#' The catalogue of the indicators that this package can estimate from the
#' consumption expenditure surveys. It works without the data. The `fun` column
#' names the function that calculates the indicator. The command-line tool
#' calculates one with `ics estimate <name>`.
#'
#' @param search Optional text to find in the name, topic or label, in any
#'   case.
#' @param topic Optional topic, in any case, for example `"Nutrition"`.
#' @param fuzzy If `TRUE`, `search` also matches near-spellings. The best match
#'   is first.
#' @param fuzzy_threshold Minimum similarity (0-1) for `fuzzy = TRUE`.
#' @return A tibble with `name`, `topic`, `label`, `unit`, `fun`, `column` and
#'   `by` (the groups that the function accepts), plus `similarity` when
#'   `fuzzy = TRUE`.
#' @seealso [ics_search_items()] for the food items, [ics_cli()].
#' @export
#' @examples
#' ics_indicators()
#' ics_indicators("protein")
#' ics_indicators("protien", fuzzy = TRUE)
ics_indicators <- function(search = NULL, topic = NULL, fuzzy = FALSE, fuzzy_threshold = 0.75) {
  .ics_filter_catalogue(.ICS_INDICATORS, search, topic, fuzzy, fuzzy_threshold)
}

# Items have different units (kg, number), so their quantities cannot be added
.ics_check_one_item <- function(item, round = NULL) {
  item <- trimws(item)
  if (grepl("^[0-9]+$", item)) {
    return(invisible())
  }
  hits <- unique(ics_search_items(item, round = round)[c("round", "item_code", "item_name")])
  if (anyDuplicated(hits$round)) {
    hits <- hits[hits$round == hits$round[duplicated(hits$round)][1], ]
    shown <- paste0(hits$item_code, " ", hits$item_name)
    cli::cli_abort(c(
      "{.val {item}} matches {nrow(hits)} items in {.val {hits$round[1]}}, and their units can differ.",
      "i" = "Give one code and its round: {.val {shown}}."
    ))
  }
}

# One row per group and round for one indicator, with value and n (sample households or records)
.ics_estimate <- function(con, name, round = NULL, by = NULL, item = NULL) {
  ind <- .ICS_INDICATORS[.ICS_INDICATORS$name == name, ]
  groups <- strsplit(ind$by, ",", fixed = TRUE)[[1]]
  by <- by %||% groups[1]
  if (!by %in% groups) {
    cli::cli_abort("{.val {name}} is available by {.or {.val {groups}}}, not by {.val {by}}.")
  }
  if (ind$fun == "ics_query_item" && is.null(item)) {
    cli::cli_abort(c(
      "{.val {name}} needs an item name or code.",
      "i" = "Find one with {.fn ics_search_items} or {.code ics items}."
    ))
  }
  if (name == "item_quantity") .ics_check_one_item(item, round)
  res <- switch(ind$fun,
    ics_consumption_by_state = ics_consumption_by_state(con, round = round),
    ics_consumption_by_food_group = ics_consumption_by_food_group(con, round = round, by = by),
    ics_consumption_by_nova = ics_consumption_by_nova(con, round = round, by = by),
    ics_nutrient_intake = ics_nutrient_intake(con, round, by = by),
    ics_food_intake = ics_food_intake(con, round, by = by),
    ics_query_item = ics_query_item(con, item, round = round, by = by)
  )
  value <- res[[ind$column]]
  out <- tibble::tibble(round = res$nss_round)
  keep <- c(state = "state_name", sector = "sector", sector = "sector_label", food_group = "food_group", nova_group = "nova_label", item = "item_name")
  for (k in seq_along(keep)) {
    if (keep[[k]] %in% names(res)) out[[names(keep)[k]]] <- res[[keep[[k]]]]
  }
  out$value <- if (ind$column == "spending_share") 100 * value else value
  out$n <- res[[intersect(c("households", "n"), names(res))[1]]]
  out
}

# Topic and text filters of the indicator catalogue
.ics_filter_catalogue <- function(out, search, topic, fuzzy, fuzzy_threshold) {
  if (length(fuzzy) != 1L || !is.logical(fuzzy) || is.na(fuzzy)) {
    cli::cli_abort("{.arg fuzzy} must be {.code TRUE} or {.code FALSE}.")
  }
  if (length(fuzzy_threshold) != 1L || !is.numeric(fuzzy_threshold) ||
    !is.finite(fuzzy_threshold) || fuzzy_threshold < 0 || fuzzy_threshold > 1) {
    cli::cli_abort("{.arg fuzzy_threshold} must be a single number between 0 and 1.")
  }
  if (!is.null(topic)) {
    if (!.is_scalar_string(topic)) cli::cli_abort("{.arg topic} must be a single non-empty string.")
    topics <- unique(out$topic)
    if (!tolower(topic) %in% tolower(topics)) {
      cli::cli_abort(c("x" = "Unknown topic {.val {topic}}.", "i" = "Available topics: {.val {topics}}"))
    }
    out <- out[tolower(out$topic) == tolower(topic), ]
  }
  if (!is.null(search)) {
    if (!.is_scalar_string(search)) cli::cli_abort("{.arg search} must be a single non-empty string.")
    if (fuzzy) {
      out$similarity <- .ics_fuzzy_score(search, out$name, out$label, out$topic)
      out <- out[out$similarity >= fuzzy_threshold, ]
      out <- out[order(-out$similarity), ]
    } else {
      out <- out[grepl(tolower(search), tolower(paste(out$name, out$topic, out$label)), fixed = TRUE), ]
    }
  }
  out
}
