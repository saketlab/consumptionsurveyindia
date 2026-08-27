library(plumber)
library(jsonlite)

SERVER_DIR <- tryCatch(
  dirname(normalizePath(sub("^--file=", "", grep("^--file=",
    commandArgs(FALSE), value = TRUE), mustWork = FALSE))),
  error = function(e) getwd()
)

source(file.path(SERVER_DIR, "queries.R"))

DATA_DIR <- Sys.getenv(
  "ICS_DATA_DIR",
  normalizePath(file.path(SERVER_DIR, "..", "..", "..",
    "consumptionsurveyindiadataset"), mustWork = FALSE)
)
CATALOGUE_CSV <- file.path(SERVER_DIR, "catalogue", "hces_item_catalogue.csv")

con <- .ics_connect(DATA_DIR, CATALOGUE_CSV)
TOTAL_ROWS <- ics_total_rows(con)

.opt_round <- function(x) {
  x <- x %||% ""
  if (nzchar(trimws(x))) trimws(x) else NULL
}

.stop <- function(msg) {
  stop(msg, call. = FALSE)
}

#* Health check: confirm the API is up and which dataset it is serving
#*
#* Returns the total number of rows available in the harmonized Household
#* Consumption Expenditure table, the on-disk data directory being read,
#* and whether the HCES item-catalogue enrichment file was found.
#* Use this endpoint first to verify connectivity.
#*
#* @get /health
#* @serializer unboxedJSON
function(req) {
  list(status = "ok", rows = TOTAL_ROWS,
       data_dir = attr(con, "ics_data_dir"),
       catalogue_loaded = "item_catalogue" %in% DBI::dbListTables(con))
}

#* List every survey round available, with record counts and coverage
#*
#* One row per NSS/HCES survey round present in the data, ordered by year.
#* Columns: nss_round (round identifier used in other endpoints' `round`
#* parameter), round_year, era (pre2022 = Schedule 1.0 design,
#* post2022 = HCES three-visit design), n_records (household-item rows),
#* n_items (distinct items), n_states, n_positive_value_rows (rows where
#* something was actually purchased/consumed), and total_spending_billion_rs
#* (survey-weighted total food spending).
#*
#* Note: some rounds have known gaps (e.g. 68th-T1 lacks state and weight
#* columns in the source files, so its weighted total shows as null).
#*
#* @get /overview
#* @serializer unboxedJSON
function(req) {
  list(rounds = ics_overview(con))
}

#* Search food items by name or code keyword
#*
#* Case-insensitive substring search over all distinct item codes seen in
#* any survey round. Useful to discover what an item is called before
#* calling `/item/trends`.
#*
#* Background: mid-era rounds (57th-62nd) store human-readable item names
#* such as "milk: liquid (litre)", while most other rounds (including both
#* HCES surveys) store numeric codes like "102". When the item catalogue is
#* loaded (`/health` -> catalogue_loaded=true), numeric codes resolve to
#* official item names and food groups as well.
#*
#* Returns per item: item_code, item_name (if catalogue loaded), food_group
#* (if catalogue loaded), n_rounds (how many survey rounds contain this
#* item), and rounds (comma-separated round identifiers).
#*
#* @param keyword Substring to search for in item codes or names,
#*   e.g. "rice", "milk", "wheat". Leave empty to list the most widely
#*   available items instead of searching.
#* @param limit Maximum number of items to return. Default 50.
#* @get /items/search
#* @serializer unboxedJSON
function(req, keyword = "", limit = 50) {
  list(items = ics_search_items(con, keyword %||% "", limit))
}

#* Full catalogue of distinct item codes observed across all rounds
#*
#* Every distinct item code/value in the harmonized table with the set of
#* survey rounds it appears in. This is the inventory of what can be queried
#* via `/item/trends`. With the catalogue file loaded, official item names
#* and food-group classifications are attached; without it, only the raw
#* codes/names stored in each round are shown.
#*
#* @param limit Maximum number of rows to return. Default 100000 (all).
#* @get /items/catalogue
#* @serializer unboxedJSON
function(req, limit = 100000) {
  list(catalogue = ics_item_catalogue_full(con, limit))
}

#* Food-group expenditure shares, broken down by round, state, or sector
#*
#* Computes how household FOOD spending is split across food groups
#* (Cereals, Milk & Milk Products, Egg Fish & Meat, Vegetables, Sugar &
#* Salt, Tobacco & Intoxicants, ...), using survey weights:
#* share = SUM(value * weight) / total within each partition.
#*
#* Answers questions like "what fraction of food budgets went to cereals in
#* 2005?" (by=round) or "which states spend proportionally more on milk?"
#* (by=state) or "rural vs urban diet composition" (by=sector).
#*
#* Coverage caveat: shares are computed only for records whose food group
#* could be resolved. Currently that means the 57th-62nd rounds (which carry
#* item names); HCES 2022-23/2023-24 unlock automatically once the item
#* catalogue CSV is installed (see /health -> catalogue_loaded).
#*
#* @param by Grouping dimension: "round" (default), "state", or "sector".
#* @param round Optional single-round filter, e.g. "61st", "66th-T2",
#*   "HCES-2022-23". Omit for all rounds.
#* @param era Optional era filter: "pre2022" or "post2022". Default all eras.
#* @get /shares/food-group
#* @serializer unboxedJSON
function(req, by = "round", round = "", era = "all") {
  if (!by %in% c("round", "state", "sector")) {
    .stop("by must be one of: round, state, sector")
  }
  list(shares = ics_fg_shares(con, by, .opt_round(round), era))
}

#* Average monthly household food spending per state
#*
#* Survey-weighted mean monthly value of food consumption per household for
#* each state: mean_monthly_value_rs = SUM(value * weight) / SUM(weight).
#* Also returns the aggregate total_weighted_value_rs and observation count.
#* NSS state codes are translated to readable state_name values.
#*
#* Filter to one round for a snapshot (e.g. round=61st), or to one food
#* group for category-level comparison (e.g. food_group=Cereals). Cells with
#* fewer than min_obs records are suppressed to avoid noisy estimates.
#*
#* Note: states are missing for the 68th-T1 round in the source data, so
#* that round yields no rows here.
#*
#* @param round Optional survey round filter, e.g. "61st", "HCES-2023-24".
#*   Omit to pool all rounds.
#* @param food_group Optional food group filter, e.g. "Cereals", "Milk &
#*   Milk Products". Requires the chosen round(s) to have resolvable food
#*   groups (see /shares/food-group coverage note).
#* @param min_obs Minimum observations per cell. Default 30.
#* @param limit Maximum number of rows to return. Default 500.
#* @get /state/consumption
#* @serializer unboxedJSON
function(req, round = "", food_group = "", min_obs = 30, limit = 500) {
  list(states = ics_state_consumption(con, .opt_round(round),
    .opt_round(food_group), min_obs, limit))
}

#* Spending trend over time for a single food item
#*
#* Tracks one item across survey rounds: survey-weighted mean monthly
#* household spending (and quantity where recorded) per period.
#*
#* The item can be given either way:
#* - by name fragment: item=milk matches "milk: liquid (litre)",
#*   "other milk products", etc.
#* - by numeric code: item=102 matches that exact code (name resolution
#*   requires the catalogue file to be loaded).
#*
#* matched_item shows which stored code/name the results correspond to.
#* Use by=state or by=sector to get the same trend per state or for
#* rural vs urban households.
#*
#* Tip: call /items/search first to see how an item is spelled in the data.
#*
#* @param item Item name fragment or numeric code. Required.
#* @param by Grouping dimension: "round" (default), "state", or "sector".
#* @param round Optional single-round filter.
#* @get /item/trends
#* @serializer unboxedJSON
function(req, item, by = "round", round = "") {
  if (missing(item) || is.null(item) || !nzchar(trimws(item))) {
    .stop("item query parameter is required")
  }
  if (!by %in% c("round", "state", "sector")) {
    .stop("by must be one of: round, state, sector")
  }
  list(trends = ics_item_trends(con, trimws(item), by, .opt_round(round)))
}

#* Run your own read-only SQL against the consumption table
#*
#* For exploratory queries not covered by the curated endpoints above.
#* Executes a single SELECT/WITH statement on DuckDB and returns up to
#* max_rows rows (LIMIT is appended automatically when absent).
#*
#* Guardrails: statements must start with SELECT or WITH, contain exactly
#* one statement (no semicolons except a trailing one), and are executed
#* read-only. Anything else is rejected with HTTP 500 and an explanatory
#* message.
#*
#* Main table `consumption` columns:
#* - nss_round (text): e.g. "61st", "68th-T2", "HCES-2022-23"
#* - round_year (int): survey calendar year
#* - era (text): "pre2022" | "post2022"
#* - state (int): NSS state code; sector (int): 1=Rural, 2=Urban
#* - district (int, sparse)
#* - hhid (text): household identifier within round/source
#* - item_code (text): item code OR item name depending on round vintage
#* - food_group (text, sparse): populated mainly for 57th-62nd rounds
#* - is_subtotal (bool): TRUE for subtotal rows - exclude these
#* - quantity (double, sparse): amount consumed
#* - value (double): expenditure in Rs for the recall window
#* - weight (double): survey weight (NSS multiplier / 100); always combine
#*   as SUM(value * weight)
#*
#* Example body:
#* {"query": "SELECT nss_round, SUM(value * weight) AS spend FROM consumption
#*            WHERE nss_round IS NOT NULL AND NOT is_subtotal GROUP BY 1"}
#*
#* @body query The SQL SELECT/WITH statement to execute. Required.
#* @body max_rows Row cap for the auto-appended LIMIT. Default and hard cap 10000.
#* @post /sql
#* @serializer unboxedJSON
function(req) {
  body <- req$body
  if (is.null(body) || is.null(body$query)) {
    .stop("JSON body with 'query' field required, e.g. {\"query\": \"SELECT ...\"}")
  }
  max_rows <- suppressWarnings(as.integer(body$max_rows %||% 10000))
  if (is.na(max_rows) || max_rows < 1) max_rows <- 10000
  max_rows <- min(max_rows, 100000L)
  result <- ics_safe_sql(con, body$query, max_rows)
  list(rows = result, n_rows = nrow(result))
}

#* @plumber
function(pr) {
  pr |> plumber::pr_set_api_spec(function(spec) {
    spec$info <- list(
      title = "India Consumption Expenditure Survey API",
      description = paste(
        "Query interface over India's NSS/HCES Household Consumption",
        "Expenditure Surveys (43rd round 1988 through HCES 2023-24):",
        "85.4M survey-weighted household-item records.",
        "Start with /overview to see available rounds and /items/search to",
        "discover item names; use the curated analytics endpoints for",
        "food-group shares, state comparisons, and item trends, or POST",
        "/sql for custom read-only queries."),
      version = "0.1.0"
    )
    spec
  })
}
