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
#' @return A tibble with item_code, food_group, n_rounds, rounds.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_available_items(con, food_group = "Cereals")
#' ics_disconnect(con)
ics_available_items <- function(con, food_group = NULL) {
  .check_con(con)
  .ensure_catalogue_table(con)

  where <- "WHERE c.category IS NOT NULL"
  if (!is.null(food_group)) {
    # Parameterized via string interpolation (safe: food_group is package-internal)
    fg_escaped <- gsub("'", "''", food_group)
    where <- paste0(where, sprintf(
      " AND c.category IN ('%s')",
      paste(fg_escaped, collapse = "','")
    ))
  }

  sql <- sprintf("
    SELECT c.item_code, c.category AS food_group,
           COUNT(DISTINCT t.nss_round) AS n_rounds,
           COUNT(*) AS n_records,
           STRING_AGG(DISTINCT t.nss_round, ', ' ORDER BY t.nss_round) AS rounds
    FROM consumption t
    LEFT JOIN item_catalogue c ON c.item_code = t.item_code
    %s
    GROUP BY c.item_code, c.category
    ORDER BY c.category, n_rounds DESC
  ", where)

  DBI::dbGetQuery(con, sql) |> tibble::as_tibble()
}

# ---------------------------------------------------------------------------
# Internal: register item catalogue as DuckDB table for SQL joins
# ---------------------------------------------------------------------------

.ensure_catalogue_table <- function(con) {
  existing <- DBI::dbListTables(con)
  if ("item_catalogue" %in% existing) {
    return(invisible(NULL))
  }

  cat_path <- system.file("extdata", "concordance", "hces_item_catalogue.csv",
    package = "consumptionsurveyindia"
  )
  if (!nzchar(cat_path)) {
    return(invisible(NULL))
  }

  catalogue <- utils::read.csv(cat_path,
    stringsAsFactors = FALSE,
    colClasses = c(item_code = "character")
  )
  DBI::dbWriteTable(con, "item_catalogue", catalogue, overwrite = TRUE)
  invisible(NULL)
}

# ---------------------------------------------------------------------------
# State name SQL expression
# ---------------------------------------------------------------------------

.state_name_case <- function() {
  # Build a SQL CASE expression for state code -> name
  pairs <- paste(
    sprintf(
      "WHEN state = %s THEN '%s'",
      names(ICS_STATE_CODES),
      gsub("'", "''", ICS_STATE_CODES)
    ),
    collapse = " "
  )
  paste("CASE", pairs, "ELSE NULL END")
}

# ---------------------------------------------------------------------------
# Main query functions
# ---------------------------------------------------------------------------

#' Consumption expenditure by state
#'
#' @param con A DBI connection from [ics_connect()].
#' @param round Optional round filter.
#' @param era Optional era filter.
#' @param by_food_group Logical; break down by food group.
#' @param min_obs Minimum observations per group. Default 30.
#' @return A tibble.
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
  .ensure_catalogue_table(con)

  state_expr <- .state_name_case()

  fg_col <- if (by_food_group) ", food_group" else ""
  fg_alias <- if (by_food_group) ", food_group" else ""

  where <- .build_where(round, era)

  sql <- sprintf("
    WITH base AS (
      SELECT state, nss_round, round_year,
             COALESCE(c.category, t.food_group) AS food_group,
             value, weight
      FROM consumption t
      LEFT JOIN item_catalogue c ON c.item_code = t.item_code
      WHERE value IS NOT NULL AND weight IS NOT NULL AND weight > 0
        AND state IS NOT NULL AND is_subtotal = FALSE
        %s
    )
    SELECT %s AS state_name, nss_round, round_year %s,
           SUM(value * weight) / NULLIF(SUM(weight), 0) AS mean_value,
           SUM(value * weight) AS total_value,
           COUNT(*) AS n
    FROM base
    GROUP BY state, nss_round, round_year %s
    HAVING COUNT(*) >= %d
    ORDER BY round_year, state_name
  ", where, state_expr, fg_alias, fg_col, min_obs)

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
  .ensure_catalogue_table(con)
  by <- match.arg(by)

  state_expr <- .state_name_case()
  where <- .build_where(round, era)

  if (!is.null(food_group)) {
    fg_escaped <- gsub("'", "''", paste(food_group, collapse = "','"))
    where <- paste0(where, sprintf(" AND COALESCE(c.category, t.food_group) IN ('%s')", fg_escaped))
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
             COALESCE(c.category, t.food_group) AS food_group,
             value, weight
      FROM consumption t
      LEFT JOIN item_catalogue c ON c.item_code = t.item_code
      WHERE value IS NOT NULL AND weight IS NOT NULL AND weight > 0
        AND COALESCE(c.category, t.food_group) IS NOT NULL
        AND is_subtotal = FALSE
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
  ", where, col_extra, group_extra, alias_extra, alias_extra)

  DBI::dbGetQuery(con, sql) |> tibble::as_tibble()
}

#' Query consumption by specific item
#'
#' @param con A DBI connection from [ics_connect()].
#' @param item Item name or code.
#' @param round Optional round filter.
#' @param era Optional era filter.
#' @param by One of `"round"`, `"state"`, or `"sector"`.
#' @return A tibble with expenditure data.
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
  .ensure_catalogue_table(con)
  by <- match.arg(by)

  item_lower <- tolower(trimws(item))
  is_code <- !is.na(suppressWarnings(as.integer(item)))

  # Build item filter
  if (is_code) {
    code_padded <- formatC(as.integer(item), width = 3, flag = "0")
    cat_rows <- ics_item_catalogue()
    cat_match <- cat_rows[cat_rows$item_code == code_padded, ]
    name_pat <- if (nrow(cat_match) > 0 && !is.na(cat_match$item_name[1])) tolower(cat_match$item_name[1]) else ""
    # Match numeric code OR text name (for text-based rounds)
    item_where <- sprintf(
      "(t.item_code = '%s' OR LOWER(t.item_code) LIKE '%%%s%%')",
      code_padded, gsub("'", "''", name_pat)
    )
  } else {
    cat_rows <- ics_item_catalogue()
    matching_codes <- cat_rows$item_code[grepl(item_lower, tolower(cat_rows$item_name), fixed = TRUE)]
    if (length(matching_codes) > 0) {
      codes_sql <- paste(sprintf("'%s'", matching_codes), collapse = ",")
      item_where <- sprintf(
        "(t.item_code IN (%s) OR LOWER(t.item_code) LIKE '%%%s%%')",
        codes_sql, gsub("'", "''", item_lower)
      )
    } else {
      item_where <- sprintf("LOWER(t.item_code) LIKE '%%%s%%'", gsub("'", "''", item_lower))
    }
  }

  where <- .build_where(round, era)
  state_expr <- .state_name_case()

  group_cols <- switch(by,
    round  = "nss_round, round_year",
    state  = sprintf("nss_round, round_year, %s", state_expr),
    sector = "nss_round, round_year, CASE WHEN sector = 1 THEN 'Rural' WHEN sector = 2 THEN 'Urban' ELSE NULL END"
  )
  select_extra <- switch(by,
    round  = "",
    state  = sprintf(", %s AS state_name", state_expr),
    sector = ", CASE WHEN sector = 1 THEN 'Rural' WHEN sector = 2 THEN 'Urban' ELSE NULL END AS sector_label"
  )

  sql <- sprintf("
    SELECT nss_round, round_year %s,
           SUM(value * weight) / NULLIF(SUM(weight), 0) AS mean_value,
           SUM(quantity * weight) / NULLIF(SUM(CASE WHEN quantity IS NOT NULL THEN weight ELSE 0 END), 0) AS mean_qty,
           SUM(value * weight) AS total_value,
           COUNT(*) AS n
    FROM consumption t
    WHERE value IS NOT NULL AND weight IS NOT NULL AND weight > 0
      AND %s
      %s
    GROUP BY %s
    ORDER BY round_year
  ", select_extra, item_where, where, group_cols)

  result <- DBI::dbGetQuery(con, sql) |> tibble::as_tibble()

  if (nrow(result) == 0L) {
    cli::cli_warn("No records found for item {.val {item}}.")
  }
  result$item <- item
  result
}

#' Search available food items
#'
#' @param keyword Search string.
#' @return A tibble of matching items.
#' @export
#' @examples
#' ics_search_items("milk")
ics_search_items <- function(keyword) {
  cat <- ics_item_catalogue()
  cat[grepl(tolower(keyword), tolower(cat$item_name), fixed = TRUE), ]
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
