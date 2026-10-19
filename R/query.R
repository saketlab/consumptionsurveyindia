# Consumption query and analysis functions
#
# All queries use lazy DuckDB evaluation — filters and aggregations
# are pushed down to SQL. Only the final (small) result is collected.

#' List available datasets in the consumption database
#'
#' @param con A DBI connection from [ics_connect()].
#' @return A tibble summarising each round.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_available_data(con)
#' ics_disconnect(con)
ics_available_data <- function(con) {
  .check_con(con)

  # Pure SQL aggregation — no collect() of 51M rows
  DBI::dbGetQuery(con, "
    SELECT nss_round, round_year, era,
           COUNT(*) AS n_records,
           COUNT(DISTINCT item_code) AS n_items,
           COUNT(DISTINCT state) FILTER (WHERE state IS NOT NULL) AS n_states,
           BOOL_OR(quantity IS NOT NULL) AS has_quantity,
           BOOL_OR(weight IS NOT NULL) AS has_weight,
           BOOL_OR(district IS NOT NULL) AS has_district,
           BOOL_OR(food_group IS NOT NULL) AS has_food_group
    FROM consumption
    GROUP BY nss_round, round_year, era
    ORDER BY round_year
  ") |>
    tibble::as_tibble() |>
    dplyr::mutate(
      description = dplyr::case_when(
        .data$era == "post2022" ~ "HCES three-visit design (FDQ+CSQ+DGQ)",
        .data$round_year <= 1996 ~ "NSS Schedule 1.0, 30-day uniform recall",
        TRUE ~ "NSS Schedule 1.0, mixed recall"
      )
    )
}

#' List available food items across rounds
#'
#' @param con A DBI connection from [ics_connect()].
#' @param food_group Optional filter to a specific food group.
#' @return A tibble with item_code, item_name, food_group, n_rounds, rounds.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_available_items(con, food_group = "Cereals")
#' ics_disconnect(con)
ics_available_items <- function(con, food_group = NULL) {
  .check_con(con)

  where <- paste("WHERE food_group IS NOT NULL AND", .food_rows())
  if (!is.null(food_group)) {
    where <- paste0(where, sprintf(" AND food_group IN (%s)", paste(.sql_str(food_group), collapse = ",")))
  }

  # A code means different items in different rounds, so rows are code + name
  sql <- sprintf("
    SELECT item_code, item_name, food_group,
           COUNT(DISTINCT nss_round) AS n_rounds,
           COUNT(*) AS n_records,
           STRING_AGG(DISTINCT nss_round, ', ' ORDER BY nss_round) AS rounds
    FROM consumption
    %s
    GROUP BY item_code, item_name, food_group
    ORDER BY food_group, n_rounds DESC
  ", where)

  DBI::dbGetQuery(con, sql) |> tibble::as_tibble()
}

# Block 5 of pre-2022 rounds also holds non-food items
.food_rows <- function() {
  sprintf("food_group NOT IN (%s)", paste(.sql_str(ICS_NON_FOOD_GROUPS), collapse = ","))
}

# ---------------------------------------------------------------------------
# State name SQL expression
# ---------------------------------------------------------------------------

# state codes differ by round; correlated lookup on the enclosing query's nss_round + state
.state_name_case <- function(con) {
  .ensure_state_codes(con)
  "(SELECT sc_name FROM ics_state_codes WHERE sc_round = nss_round AND sc_code = state)"
}

.ensure_state_codes <- function(con) {
  if (!"ics_state_codes" %in% DBI::dbListTables(con)) {
    sc <- ics_state_concordance()
    duckdb::duckdb_register(con, "ics_state_codes", data.frame(
      sc_round = sc$round,
      sc_code = as.integer(sc$original_code),
      sc_name = sc$state_name
    ))
  }
  invisible(con)
}

# ---------------------------------------------------------------------------
# Main query functions
# ---------------------------------------------------------------------------

#' Consumption expenditure by state
#'
#' Food expenditure per person per 30 days by State: the weighted sum of the
#' value of food over households, divided by the weighted number of persons
#' of all households of the State (survey weights, as in the NSS reports).
#'
#' @param con A DBI connection from [ics_connect()].
#' @param round Optional round filter.
#' @param era Optional era filter.
#' @param by_food_group Logical; break down by food group.
#' @param min_obs Minimum number of sample households reporting. Default 30.
#' @return A tibble with `state_name`, `nss_round`, `round_year` (and
#'   `food_group`), `value_per_capita` (Rs per person per 30 days),
#'   `total_value` (weighted, Rs per 30 days) and `n` (sample households
#'   reporting).
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_consumption_by_state(con, round = "HCES-2022-23", min_obs = 10)
#' ics_disconnect(con)
ics_consumption_by_state <- function(con,
                                     round = NULL,
                                     era = "all",
                                     by_food_group = FALSE,
                                     min_obs = 30L) {
  .check_con(con)

  state_expr <- .state_name_case(con)

  fg_col <- if (by_food_group) ", t.food_group" else ""
  fg_alias <- if (by_food_group) ", food_group" else ""

  where <- .build_where(round, era)

  sql <- sprintf("
    WITH %s,
    num AS (
      SELECT t.nss_round, hh.state %s,
             SUM(t.value * hh.w) AS total_value,
             COUNT(DISTINCT t.hhid) AS n
      FROM consumption t JOIN hh USING (nss_round, hhid)
      WHERE t.value IS NOT NULL AND %s %s
      GROUP BY ALL
    )
    SELECT %s AS state_name, nss_round, round_year %s,
           total_value / persons AS value_per_capita,
           total_value, n
    FROM num JOIN den USING (nss_round, state)
    WHERE n >= %d
    ORDER BY round_year, state_name
  ", .households_sql(where, "state"), fg_col, .food_rows(), where, state_expr, fg_alias, min_obs)

  DBI::dbGetQuery(con, sql) |> tibble::as_tibble()
}

#' Consumption by food group
#'
#' @param con A DBI connection from [ics_connect()].
#' @param round Optional round filter.
#' @param by One of `"round"`, `"state"`, or `"sector"`.
#' @param era Optional era filter.
#' @param food_group Optional food group filter.
#' @return A tibble with food group expenditure shares.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_consumption_by_food_group(con, by = "sector", era = "post2022")
#' ics_disconnect(con)
ics_consumption_by_food_group <- function(con,
                                          round = NULL,
                                          by = c("round", "state", "sector"),
                                          era = "all",
                                          food_group = NULL) {
  .check_con(con)
  by <- match.arg(by)

  state_expr <- .state_name_case(con)
  where <- .build_where(round, era)

  if (!is.null(food_group)) {
    where <- paste0(where, sprintf(" AND food_group IN (%s)", paste(.sql_str(food_group), collapse = ",")))
  }

  group_extra <- switch(by,
    round  = "",
    state  = sprintf(", %s", state_expr),
    sector = ", CASE WHEN sector = 1 THEN 'Rural' WHEN sector = 2 THEN 'Urban' ELSE NULL END"
  )
  alias_extra <- switch(by,
    round  = "",
    state  = ", state_name",
    sector = ", sector_label"
  )
  col_extra <- switch(by,
    round  = "",
    state  = sprintf(", %s AS state_name", state_expr),
    sector = ", CASE WHEN sector = 1 THEN 'Rural' WHEN sector = 2 THEN 'Urban' ELSE NULL END AS sector_label"
  )

  sql <- sprintf("
    WITH base AS (
      SELECT nss_round, round_year, t.state, t.sector,
             food_group,
             value, weight
      FROM consumption t
      WHERE value IS NOT NULL AND weight IS NOT NULL AND weight > 0
        AND food_group IS NOT NULL AND %s
        %s
    ),
    grouped AS (
      SELECT nss_round, round_year, food_group
             %s,
             SUM(value * weight) AS weighted_spending,
             COUNT(*) AS n
      FROM base
      GROUP BY nss_round, round_year, food_group %s
    )
    SELECT nss_round, round_year, food_group %s,
           weighted_spending, n,
           weighted_spending / SUM(weighted_spending) OVER (
             PARTITION BY nss_round, round_year %s
           ) AS spending_share
    FROM grouped
    ORDER BY round_year, spending_share DESC
  ", .food_rows(), where, col_extra, group_extra, alias_extra, alias_extra)

  DBI::dbGetQuery(con, sql) |> tibble::as_tibble()
}

#' Query consumption by specific item
#'
#' Per capita consumption of the items matching `item`, with survey weights:
#' weighted sums over households divided by the weighted number of persons
#' of all households of the group, as in the NSS reports.
#'
#' @param con A DBI connection from [ics_connect()].
#' @param item Item name or code.
#' @param round Optional round filter.
#' @param era Optional era filter.
#' @param by One of `"round"`, `"state"`, or `"sector"`.
#' @return A tibble with `nss_round`, `round_year` (and `state_name` or
#'   `sector_label`; `item_name` and `food_group` for a code),
#'   `value_per_capita` (Rs per person per 30 days), `qty_per_capita`
#'   (quantity per person per 30 days, in each item's unit: pass a code to
#'   get one item), `pct_households` (weighted percent of households
#'   reporting the item), `total_value` and `n` (sample households
#'   reporting).
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_query_item(con, "rice")
#' ics_query_item(con, "102", by = "sector")
#' ics_disconnect(con)
ics_query_item <- function(con,
                           item,
                           round = NULL,
                           era = "all",
                           by = c("round", "state", "sector")) {
  .check_con(con)
  by <- match.arg(by)

  item_lower <- tolower(trimws(item))
  is_code <- !is.na(suppressWarnings(as.integer(item)))

  # codes differ by round; names match through each round's code list (text rounds: item column)
  if (is_code) {
    code_padded <- formatC(as.integer(item), width = 3, flag = "0")
    item_where <- sprintf("t.item_code = '%s'", code_padded)
  } else {
    pat <- .sql_str(paste0("%", item_lower, "%"))
    item_where <- sprintf("LOWER(item_name) LIKE %s", pat)
  }
  name_col <- if (is_code) ", ANY_VALUE(it.item_name) AS item_name, ANY_VALUE(it.food_group) AS food_group" else ""

  where <- .build_where(round, era)
  state_expr <- .state_name_case(con)

  key <- switch(by,
    round = NULL,
    state = "state",
    sector = "sector_label"
  )
  key_by <- paste(c("nss_round", key), collapse = ", ")
  select_extra <- switch(by,
    round  = "",
    state  = sprintf(", %s AS state_name", state_expr),
    sector = ", sector_label"
  )

  sql <- sprintf(
    "
    WITH %s,
    it AS (
      SELECT nss_round, hhid, SUM(value) AS v, SUM(quantity) AS q,
             ANY_VALUE(item_name) AS item_name, ANY_VALUE(food_group) AS food_group
      FROM consumption t
      WHERE value IS NOT NULL AND %s %s
      GROUP BY nss_round, hhid
    ),
    num AS (
      SELECT %s, SUM(it.v * hh.w) AS total_value, SUM(it.q * hh.w) AS total_qty,
             SUM(hh.w) AS w_reporting, COUNT(*) AS n %s
      FROM it JOIN hh USING (nss_round, hhid)
      GROUP BY %s
    )
    SELECT nss_round, round_year %s %s,
           total_value / persons AS value_per_capita,
           total_qty / persons AS qty_per_capita,
           100 * w_reporting / households_w AS pct_households,
           total_value, n
    FROM num JOIN den USING (%s)
    ORDER BY round_year %s
  ", .households_sql(where, key), item_where, where,
    paste0("hh.", c("nss_round", key), collapse = ", "), name_col, paste0("hh.", c("nss_round", key), collapse = ", "),
    select_extra, if (is_code) ", item_name, food_group" else "",
    key_by, if (is.null(key)) "" else paste(",", if (by == "state") "state_name" else key)
  )

  result <- DBI::dbGetQuery(con, sql) |> tibble::as_tibble()

  if (nrow(result) == 0L) {
    cli::cli_warn("No records found for item {.val {item}}.")
  }
  result$item <- item
  if (is_code && length(unique(stats::na.omit(result$food_group))) > 1) {
    cli::cli_warn("Code {.val {code_padded}} is a different item in different rounds; see {.col item_name}.")
  }
  result
}

#' Search available food items
#'
#' @param keyword Search string.
#' @param round Optional round name(s) to search in.
#' @return A tibble of matching items, one row per round and code (see
#'   [ics_item_codes()]).
#' @export
#' @examples
#' ics_search_items("egg")
#' ics_search_items("milk", round = "HCES-2022-23")
ics_search_items <- function(keyword, round = NULL) {
  items <- ics_item_codes(round)
  items[grepl(tolower(keyword), tolower(items$item_name), fixed = TRUE), ]
}

#' Expenditure shares summary
#'
#' @param con A DBI connection from [ics_connect()].
#' @param era Optional era filter.
#' @return A tibble with food group expenditure shares per round.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_expenditure_shares(con)
#' ics_disconnect(con)
ics_expenditure_shares <- function(con, era = "all") {
  ics_consumption_by_food_group(con, by = "round", era = era)
}

# weighted persons and households by round: per capita denominators, as in NSS reports
.households_sql <- function(where, key = NULL) {
  by <- paste(c("nss_round", "round_year", key), collapse = ", ")
  sprintf("
    hh AS (
      SELECT nss_round, hhid, ANY_VALUE(round_year) AS round_year, ANY_VALUE(state) AS state,
             CASE ANY_VALUE(sector) WHEN 1 THEN 'Rural' WHEN 2 THEN 'Urban' END AS sector_label,
             ANY_VALUE(weight) AS w, ANY_VALUE(hh_size) AS s
      FROM consumption t
      WHERE weight > 0 AND hh_size > 0 %s
      GROUP BY nss_round, hhid
    ),
    den AS (
      SELECT %s, SUM(s * w) AS persons, SUM(w) AS households_w
      FROM hh GROUP BY %s
    )", where, by, by)
}

# ---------------------------------------------------------------------------
# Internal: build WHERE clause fragments
# ---------------------------------------------------------------------------

.build_where <- function(round = NULL, era = "all") {
  clauses <- character(0)
  if (!is.null(round)) {
    clauses <- c(clauses, sprintf("AND nss_round = '%s'", gsub("'", "''", round)))
  }
  if (era != "all") {
    clauses <- c(clauses, sprintf("AND era = '%s'", gsub("'", "''", era)))
  }
  paste(clauses, collapse = " ")
}
