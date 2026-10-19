#' NSS food items matched to the Indian Food Composition Tables 2017
#'
#' Returns the tables that [ics_nutrient_intake()] uses to turn the quantity
#' (or value) of each food item into energy, protein, fat, carbohydrate and
#' fibre.
#'
#' * `"crosswalk"`: one row per round and item code (the codes of
#'   [ics_item_codes()], subtotals left out). `food_key` names the food across
#'   rounds; `rule` says how its nutrients are found: `"ifct"` (the IFCT 2017
#'   foods in `ifct_codes`, as `code:weight`, per 100 g edible portion, times
#'   `grams_per_unit` and `edible_fraction`), `"nss_chart"` (no IFCT food, such
#'   as sugar, oils, ghee, bread, cooked meals: the NSS chart value per unit),
#'   `"value"` (items of variable content recorded by value: the NSS
#'   coefficient per rupee), `"zero"` (salt, water, tea leaf, tobacco) or
#'   `"excluded"` (not food). `unit` is the unit of the harmonized `quantity`.
#'   `flag` marks stand-in foods (`proxy`), assumed edible fractions and unit
#'   weights (`assumption`), alcohol and imputed rows.
#' * `"chart"`: the nutrition charts printed in the NSS reports 405, 471, 513,
#'   540 and 560: calories, protein and fat per unit (or per rupee, unit
#'   `"Re"`, by sector) of each item of the round's schedule. Five PDF text
#'   engines read each value; misprints are corrected in `correction`.
#' * `"factors"`: nutrients per unit of `quantity` (`basis = "quantity"`) or
#'   per rupee of `value` (`basis = "value"`) for each round, item, sector and
#'   `composition`. Rounds with a chart use their own chart; other rounds use
#'   the nearest chart, with per-rupee values deflated by a food price index
#'   of unit values (see `source`). Carbohydrate of chart rows is the energy
#'   not from protein or fat, at 4 kcal/g. Rows of IFCT foods for composition
#'   `"ifct"` are not stored: [ics_nutrient_intake()] computes them from the
#'   'thali' package.
#'
#' The build scripts and the hand-curated inputs are in
#' `data-raw/ifct_crosswalk/` of the source package.
#'
#' @param table One of `"crosswalk"`, `"chart"` or `"factors"`.
#' @return A tibble.
#' @seealso [ics_nutrient_intake()], [ics_published_nutrient_intake()]
#' @export
#' @examples
#' xw <- ics_ifct_crosswalk()
#' table(xw$rule[xw$round == "68th-T1"])
#' head(ics_ifct_crosswalk("chart"))
ics_ifct_crosswalk <- function(table = c("crosswalk", "chart", "factors")) {
  table <- match.arg(table)
  file <- c(
    crosswalk = "ifct_crosswalk.csv", chart = "nss_nutrient_chart.csv",
    factors = "nutrient_factors.csv"
  )[[table]]
  path <- system.file("extdata", "nutrition", file,
    package = "consumptionsurveyindia", mustWork = TRUE
  )
  header <- strsplit(readLines(path, n = 1L), ",", fixed = TRUE)[[1]]
  header <- gsub('"', "", header, fixed = TRUE)
  text_cols <- intersect(c("item_code", "report_no", "item_ref"), header)
  out <- utils::read.csv(path,
    colClasses = stats::setNames(rep("character", length(text_cols)), text_cols),
    na.strings = "", stringsAsFactors = FALSE
  )
  tibble::as_tibble(out)
}

#' Per capita intake of energy, protein, fat and carbohydrate
#'
#' Turns the quantity (or value) of each food item consumed by a household
#' in the last 30 days into energy (kcal), protein, fat, carbohydrate and
#' fibre, and returns the per capita intake per day by sector (and State):
#' the weighted sum over households of the nutrients, divided by the
#' weighted number of persons and by 30, as in the NSS reports "Nutritional
#' Intake in India".
#'
#' `composition = "nss"` uses the NSS nutrition charts (see
#' [ics_ifct_crosswalk()]): for the 50th, 55th, 61st, 66th and 68th rounds
#' it reproduces the published all-India intake (see
#' `data-raw/validation/validate_nutrients.out`). `composition = "ifct"`
#' replaces the chart values of the foods in the Indian Food Composition
#' Tables 2017 (IFCT, via the 'thali' package) with IFCT values per 100 g
#' edible portion, adjusted for the edible fraction of the quantity as
#' purchased. Foods with no IFCT match (sugar, oils, ghee, bread, cooked
#' meals, processed food) keep the NSS chart values in both.
#'
#' Carbohydrate: IFCT available carbohydrate by difference (CHOAVLDF) for IFCT
#' foods; for chart values the energy not from protein or fat, at 4 kcal/g.
#' Fibre: IFCT total dietary fibre of IFCT foods only (`NA` for
#' `composition = "nss"`), so it is a lower bound.
#'
#' Rounds before and after 2022 differ in survey design (`era`; see
#' [ics_rounds()]). Schedule Type 1 (`"66th-T1"`, `"68th-T1"`) uses 30-day
#' recall for all food, as earlier rounds do; Type 2 uses 7-day recall for some
#' food and gives higher intake. Meals served to non-members are not
#' adjusted for.
#'
#' @param con A DBI connection from [ics_connect()].
#' @param round Character vector of rounds (see [ics_rounds()]).
#' @param by `"sector"` (all-India rural and urban) or `"state"` (State x
#'   sector).
#' @param composition `"nss"` or `"ifct"`.
#' @param food_group If `TRUE`, one row per food group of [ics_food_groups()]
#'   (items without a group are `"Unclassified"`), with `pct_kcal` the
#'   group's share of energy in place of the `pct_energy_*` columns: where
#'   the energy and protein come from.
#' @return A tibble with `nss_round`, `sector` (and `state`, `state_name`),
#'   `composition`, `kcal`, `protein_g`, `fat_g`, `carb_g`, `fibre_g` (per
#'   capita per day), `pct_energy_protein`, `pct_energy_fat`,
#'   `pct_energy_carb` (Atwater 4/9/4 kcal per g, as a percent of `kcal`),
#'   `pct_kcal_ifct` (percent of energy from IFCT foods), `households`
#'   (sample) and `persons` (weighted).
#' @seealso [ics_published_nutrient_intake()] for the published estimates.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_nutrient_intake(con, "68th-T2")
#' ics_nutrient_intake(con, "68th-T2", food_group = TRUE)
#' ics_disconnect(con)
ics_nutrient_intake <- function(con, round, by = c("sector", "state"),
                                composition = c("nss", "ifct"), food_group = FALSE) {
  .check_con(con)
  .validate_round(round)
  by <- match.arg(by)
  composition <- match.arg(composition)

  fac <- ics_ifct_crosswalk("factors")
  fac <- fac[fac$round %in% round & fac$composition == composition, ]
  if (composition == "ifct") fac <- rbind(fac, .ifct_factors(round))
  fac$kcal_ifct <- ifelse(grepl("^IFCT", fac$source), fac$kcal, 0)
  cols <- c("kcal", "protein_g", "fat_g", "carb_g", "fibre_g", "kcal_ifct")
  out <- .per_capita(con, round, .with_food_group(fac), cols, by, food_group)
  if (composition == "nss") out$fibre_g <- NA_real_
  out$composition <- composition
  if (food_group) {
    tot <- stats::ave(out$kcal, out$nss_round, out$sector, if (by == "state") out$state else 1, FUN = sum)
    out$pct_kcal <- 100 * out$kcal / tot
  } else {
    out$pct_energy_protein <- 400 * out$protein_g / out$kcal
    out$pct_energy_fat <- 900 * out$fat_g / out$kcal
    out$pct_energy_carb <- 400 * out$carb_g / out$kcal
  }
  out$pct_kcal_ifct <- 100 * out$kcal_ifct / out$kcal
  out$kcal_ifct <- NULL
  first <- c(
    "nss_round", "sector", if (by == "state") c("state", "state_name"),
    if (food_group) "food_group", "composition"
  )
  out[c(first, setdiff(names(out), first))]
}

#' Per capita quantity of food eaten
#'
#' The weight of food consumed per person per day, from the quantity of each
#' food item in the last 30 days, weighted as in [ics_nutrient_intake()].
#' `grams` is the weight as purchased (milk and other liquids at their
#' density; quantities in kg, g and litres converted directly) and
#' `grams_edible` the weight after removing inedible parts (peel, bone,
#' shell; the `edible_fraction` of [ics_ifct_crosswalk()]).
#'
#' Some food has no weight in the survey: cooked meals, tea and snacks
#' bought by the plate or cup, and items recorded only by value.
#' `pct_value_unweighed` is their share of the food expenditure, so the
#' weights are a lower bound that grows less complete as eating out rises.
#' Food groups in `ICS_NON_FOOD_GROUPS` (pan, tobacco, intoxicants, fuel)
#' are left out.
#'
#' @inheritParams ics_nutrient_intake
#' @return A tibble with `nss_round`, `sector` (and `state`, `state_name`;
#'   `food_group`), `grams`, `grams_edible` (per capita per day),
#'   `value_food` (food expenditure per capita per day, current rupees),
#'   `pct_value_unweighed`, `households` (sample) and `persons` (weighted).
#' @seealso [ics_nutrient_intake()] for the nutrients in this food.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_food_intake(con, "68th-T2")
#' ics_food_intake(con, "68th-T2", food_group = TRUE)
#' ics_disconnect(con)
ics_food_intake <- function(con, round, by = c("sector", "state"), food_group = FALSE) {
  .check_con(con)
  .validate_round(round)
  by <- match.arg(by)
  xw <- ics_ifct_crosswalk("crosswalk")
  xw <- xw[xw$round %in% round & xw$rule != "excluded" & !xw$food_group %in% ICS_NON_FOOD_GROUPS, ]
  # "value" items are converted by rupees in the NSS charts: their quantity is unreliable
  g <- ifelse(xw$rule == "ifct", xw$grams_per_unit,
    ifelse(xw$rule == "value", NA, c(kg = 1000, g = 1, litre = 1000)[xw$unit])
  )
  g[xw$food_key == "water_ice"] <- 0
  weighed <- !is.na(g)
  g[!weighed] <- 0
  edible <- ifelse(is.na(xw$edible_fraction), 1, xw$edible_fraction)
  base <- data.frame(round = xw$round, item_code = xw$item_code, food_group = xw$food_group)
  # one row per basis: grams per unit of quantity, rupees of value
  fac <- rbind(
    cbind(base,
      basis = "quantity", grams = g, grams_edible = g * edible,
      value_food = 0, value_unweighed = 0
    ),
    cbind(base,
      basis = "value", grams = 0, grams_edible = 0,
      value_food = 1, value_unweighed = as.numeric(!weighed)
    )
  )
  fac <- rbind(cbind(fac, sector = "rural"), cbind(fac, sector = "urban"))
  out <- .per_capita(
    con, round, fac, c("grams", "grams_edible", "value_food", "value_unweighed"),
    by, food_group
  )
  out$pct_value_unweighed <- 100 * out$value_unweighed / out$value_food
  out$value_unweighed <- NULL
  out
}

#' Attach the crosswalk's food group to nutrient factors
#' @noRd
.with_food_group <- function(fac) {
  xw <- ics_ifct_crosswalk("crosswalk")
  fac$food_group <- xw$food_group[match(paste(fac$round, fac$item_code), paste(xw$round, xw$item_code))]
  fac
}

#' Per capita per day sums of item factors
#'
#' `fac` has `round`, `item_code`, `sector`, `basis` ("quantity", "value" or
#' anything else for none), `food_group` and the numeric `cols`: amounts per
#' unit of quantity or per rupee. Returns, for each round x sector (x state)
#' (x food group), the weighted sum over households divided by the weighted
#' number of persons and 30 days.
#' @noRd
.per_capita <- function(con, round, fac, cols, by = "sector", food_group = FALSE) {
  fac$food_group[is.na(fac$food_group)] <- "Unclassified"
  fac <- fac[c("round", "item_code", "sector", "basis", "food_group", cols)]
  names(fac)[1:5] <- c("f_round", "f_item", "f_sector", "f_basis", "f_group")
  tmp <- paste0("ics_factors_", as.integer(stats::runif(1, 1, 1e9)))
  duckdb::duckdb_register(con, tmp, as.data.frame(fac))
  on.exit(duckdb::duckdb_unregister(con, tmp), add = TRUE)

  keys <- c("nss_round", "sector", if (by == "state") "state")
  grp <- if (food_group) ", f.f_group AS food_group" else ""
  sql <- sprintf(
    "
    WITH c AS (
      SELECT nss_round, hhid, item_code, quantity, value
      FROM consumption WHERE nss_round IN (%1$s) AND sector IN (1, 2)
    ),
    hh AS (
      SELECT nss_round, hhid, any_value(state) state,
             CASE any_value(sector) WHEN 1 THEN 'rural' ELSE 'urban' END AS sector,
             any_value(weight) w, any_value(hh_size) s
      FROM consumption WHERE nss_round IN (%1$s) AND sector IN (1, 2)
      GROUP BY 1, 2 HAVING any_value(hh_size) > 0 AND any_value(weight) > 0
    ),
    den AS (
      SELECT %2$s, count(*) AS households, sum(s * w) AS persons FROM hh GROUP BY %2$s
    ),
    num AS (
      SELECT %3$s %4$s, %5$s
      FROM c JOIN hh USING (nss_round, hhid)
      JOIN %6$s f ON f.f_round = c.nss_round AND f.f_item = c.item_code AND f.f_sector = hh.sector
      GROUP BY ALL
    )
    SELECT den.* %7$s, %8$s
    FROM den LEFT JOIN num USING (%2$s)
    ORDER BY ALL",
    paste(.sql_str(round), collapse = ","),
    paste(keys, collapse = ", "),
    paste0("hh.", keys, collapse = ", "),
    grp,
    paste(sprintf(
      "sum(CASE f.f_basis WHEN 'value' THEN coalesce(c.value, 0) WHEN 'quantity' THEN coalesce(c.quantity, 0) ELSE 0 END * f.%1$s * hh.w) AS %1$s",
      cols
    ), collapse = ",\n        "),
    tmp,
    if (food_group) ", num.food_group" else "",
    paste(sprintf("coalesce(num.%1$s, 0) / den.persons / 30 AS %1$s", cols), collapse = ", ")
  )
  out <- tibble::as_tibble(DBI::dbGetQuery(con, sql))
  if (food_group) out <- out[!is.na(out$food_group), ]
  if (by == "state") {
    sc <- ics_state_concordance()
    out$state_name <- sc$state_name[match(
      paste(out$nss_round, out$state),
      paste(sc$round, as.integer(sc$original_code))
    )]
  }
  first <- c(keys, if (by == "state") "state_name", if (food_group) "food_group")
  out[c(first, cols, "households", "persons")]
}

#' Nutrients per unit of quantity of the IFCT foods of the crosswalk
#' @noRd
.ifct_factors <- function(round) {
  if (!requireNamespace("thali", quietly = TRUE)) {
    cli::cli_abort(c(
      "{.code composition = \"ifct\"} needs the {.pkg thali} package (IFCT 2017).",
      "i" = "Install it, or use {.code composition = \"nss\"}."
    ))
  }
  prox <- as.data.frame(thali::thali_proximate)
  per100 <- cbind(
    kcal = prox[["Energy_ENERC(KJ)"]] / 4.184,
    protein_g = prox[["Protein_PROTCNT(g)"]],
    fat_g = prox[["TotalFat_FATCE(g)"]],
    carb_g = prox[["AvailableCarbohydrate_CHOAVLDF(g)"]],
    fibre_g = prox[["TotalDietaryFibre_FIBTG(g)"]]
  )
  per100[is.na(per100)] <- 0
  rownames(per100) <- prox[["Food code"]]
  xw <- ics_ifct_crosswalk("crosswalk")
  xw <- xw[xw$round %in% round & xw$rule == "ifct", ]
  v <- t(vapply(xw$ifct_codes, function(s) {
    p <- strsplit(strsplit(s, ";", fixed = TRUE)[[1]], ":", fixed = TRUE)
    code <- vapply(p, `[`, "", 1)
    w <- as.numeric(vapply(p, `[`, "", 2))
    colSums(per100[code, , drop = FALSE] * w)
  }, numeric(5)))
  v <- v * xw$grams_per_unit * xw$edible_fraction / 100
  one <- data.frame(
    round = xw$round, item_code = xw$item_code, composition = "ifct", basis = "quantity",
    v, source = paste("IFCT 2017", xw$ifct_codes), row.names = NULL
  )
  rbind(cbind(one[1:2], sector = "rural", one[-(1:2)]), cbind(one[1:2], sector = "urban", one[-(1:2)]))
}
