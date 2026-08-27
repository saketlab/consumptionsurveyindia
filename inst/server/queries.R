# Query layer for the consumption REST API.
# Pure DBI + SQL against DuckDB reading consumption.parquet (zero-copy).

ICS_DEFAULT_DATA_DIR <- "D:/Academics/DH307/consumptionsurveyindiadataset"

ICS_STATE_CODES <- c(
  "1" = "Jammu & Kashmir", "2" = "Himachal Pradesh", "3" = "Punjab",
  "4" = "Chandigarh", "5" = "Uttarakhand", "6" = "Haryana", "7" = "Delhi",
  "8" = "Rajasthan", "9" = "Uttar Pradesh", "10" = "Bihar", "11" = "Sikkim",
  "12" = "Arunachal Pradesh", "13" = "Nagaland", "14" = "Manipur",
  "15" = "Mizoram", "16" = "Tripura", "17" = "Meghalaya", "18" = "Assam",
  "19" = "West Bengal", "20" = "Jharkhand", "21" = "Odisha",
  "22" = "Chhattisgarh", "23" = "Madhya Pradesh", "24" = "Gujarat",
  "25" = "Daman & Diu", "27" = "Maharashtra", "28" = "Andhra Pradesh",
  "29" = "Karnataka", "30" = "Goa", "31" = "Lakshadweep", "32" = "Kerala",
  "33" = "Tamil Nadu", "34" = "Puducherry", "35" = "Andaman & Nicobar Islands",
  "36" = "Telangana", "37" = "Ladakh",
  "38" = "Dadra & Nagar Haveli & Daman & Diu"
)

.ics_connect <- function(data_dir = NULL, catalogue_csv = NULL) {
  data_dir <- data_dir %||% ICS_DEFAULT_DATA_DIR
  pq <- file.path(data_dir, "consumption.parquet")
  if (!file.exists(pq)) {
    stop("consumption.parquet not found at: ", pq, call. = FALSE)
  }
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:", read_only = TRUE)
  DBI::dbExecute(con, sprintf(
    "CREATE VIEW consumption AS SELECT * FROM read_parquet('%s')",
    gsub("\\\\", "/", pq)
  ))
  if (!is.null(catalogue_csv) && file.exists(catalogue_csv)) {
    DBI::dbExecute(con, sprintf(
      paste0(
        "CREATE VIEW item_catalogue AS SELECT * FROM read_csv('%s', ",
        "header = true, columns = {'item_code': 'VARCHAR', 'item_name': 'VARCHAR', ",
        "'category': 'VARCHAR', 'section': 'VARCHAR', 'recall_days': 'INTEGER'})"
      ),
      gsub("\\\\", "/", normalizePath(catalogue_csv))
    ))
  }
  attr(con, "ics_data_dir") <- data_dir
  con
}

`%||%` <- function(a, b) if (is.null(a)) b else a

.sql_str <- function(x) {
  gsub("'", "''", as.character(x))
}

.state_case <- function() {
  pairs <- paste(
    sprintf("WHEN state = %s THEN '%s'", names(ICS_STATE_CODES), ICS_STATE_CODES),
    collapse = " "
  )
  paste("CASE", pairs, "ELSE NULL END")
}

.sector_expr <- function() {
  "CASE WHEN sector = 1 THEN 'Rural' WHEN sector = 2 THEN 'Urban' ELSE NULL END"
}

.base_filters <- function(round = NULL, era = "all") {
  f <- c(
    "t.nss_round IS NOT NULL",
    "(t.is_subtotal IS NOT TRUE)",
    "t.value IS NOT NULL",
    "t.weight > 0"
  )
  if (!is.null(round) && nzchar(round)) {
    f <- c(f, sprintf("t.nss_round = '%s'", .sql_str(round)))
  }
  if (!is.null(era) && !identical(era, "all") && nzchar(era)) {
    f <- c(f, sprintf("t.era = '%s'", .sql_str(era)))
  }
  paste(f, collapse = "\n  AND ")
}

.base_cte <- function(con, round = NULL, era = "all") {
  has_cat <- "item_catalogue" %in% DBI::dbListTables(con)
  select_block <- if (has_cat) {
    "COALESCE(NULLIF(t.food_group, ''), c.category) AS food_group,
      c.item_name,"
  } else {
    "t.food_group,
      CAST(NULL AS VARCHAR) AS item_name,"
  }
  join_clause <- if (has_cat) {
    "LEFT JOIN item_catalogue c ON c.item_code = CAST(t.item_code AS VARCHAR)"
  } else {
    ""
  }
  sprintf(
    "SELECT
      t.nss_round,
      t.round_year,
      t.era,
      t.state,
      t.sector,
      CAST(t.item_code AS VARCHAR) AS item_code,
      %s
      t.quantity,
      t.value,
      t.weight
    FROM consumption t
    %s
    WHERE %s", select_block, join_clause, .base_filters(round, era)
  )
}

.group_keys <- function(by = c("round", "state", "sector")) {
  by <- match.arg(by)
  extra <- switch(by,
    round = NULL,
    state = "state_name",
    sector = "sector_label"
  )
  full <- c("nss_round", "round_year", extra)
  list(
    by = by,
    select = if (is.null(extra)) "" else {
      expr <- switch(by,
        state = .state_case(),
        sector = .sector_expr()
      )
      sprintf(",\n       %s AS %s", expr, extra)
    },
    outer_select = if (is.null(extra)) "" else sprintf(",\n           %s", extra),
    group_suffix = if (is.null(extra)) "" else sprintf(", %s", extra),
    order_by = paste(full[!vapply(full, is.null, logical(1))], collapse = ", "),
    partition = paste(full[!vapply(full, is.null, logical(1))], collapse = ", ")
  )
}

.clean_df <- function(df) {
  df[] <- lapply(df, function(col) {
    if (is.numeric(col)) col[is.nan(col)] <- NA
    col
  })
  rownames(df) <- NULL
  df
}

.ics_query <- function(con, sql) {
  .clean_df(DBI::dbGetQuery(con, sql))
}

ics_overview <- function(con) {
  .ics_query(con, "
    SELECT nss_round, round_year, era,
           COUNT(*) AS n_records,
           COUNT(DISTINCT item_code) AS n_items,
           COUNT(DISTINCT state) FILTER (state IS NOT NULL) AS n_states,
           COUNT(*) FILTER (value > 0) AS n_positive_value_rows,
           ROUND(SUM(CASE WHEN value > 0 THEN value * weight ELSE 0 END) / 1e9, 3)
             AS total_spending_billion_rs
    FROM consumption
    WHERE nss_round IS NOT NULL
    GROUP BY nss_round, round_year, era
    ORDER BY round_year, nss_round
  ")
}

ics_total_rows <- function(con) {
  as.integer(DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM consumption")$n)
}

ics_search_items <- function(con, keyword = "", limit = 50L) {
  kw <- tolower(trimws(keyword))
  has_cat <- "item_catalogue" %in% DBI::dbListTables(con)
  name_expr <- if (has_cat) "LOWER(COALESCE(c.item_name, ''))" else "''"
  join_clause <- if (has_cat) {
    "LEFT JOIN item_catalogue c ON c.item_code = t.code"
  } else {
    ""
  }
  cat_cols <- if (has_cat) {
    "MAX(c.item_name) AS item_name,
           MAX(c.category) AS food_group_catalogue,"
  } else {
    "CAST(NULL AS VARCHAR) AS item_name,"
  }
  where <- "t.nss_round IS NOT NULL"
  if (nzchar(kw)) {
    where <- sprintf(
      "%s AND (LOWER(t.code) LIKE '%%%s%%' OR %s LIKE '%%%s%%')",
      where, .sql_str(kw), name_expr, .sql_str(kw)
    )
  }
  .ics_query(con, sprintf("
    WITH t AS (
      SELECT DISTINCT CAST(item_code AS VARCHAR) AS code, nss_round
      FROM consumption WHERE nss_round IS NOT NULL
    )
    SELECT t.code AS item_code,
           %s
           COUNT(DISTINCT t.nss_round) AS n_rounds,
           STRING_AGG(DISTINCT t.nss_round, ', ') AS rounds
    FROM t %s
    WHERE %s
    GROUP BY t.code
    ORDER BY n_rounds DESC, item_code
    LIMIT %d
  ", cat_cols, join_clause, where, as.integer(limit)))
}

ics_item_catalogue_full <- function(con, limit = 100000L) {
  has_cat <- "item_catalogue" %in% DBI::dbListTables(con)
  sel <- if (has_cat) {
    "MAX(c.item_name) AS item_name,\n           MAX(c.category) AS food_group_catalogue,"
  } else {
    "CAST(NULL AS VARCHAR) AS item_name,"
  }
  join_clause <- if (has_cat) {
    "LEFT JOIN item_catalogue c ON c.item_code = t.code"
  } else {
    ""
  }
  .ics_query(con, sprintf("
    WITH t AS (
      SELECT CAST(item_code AS VARCHAR) AS code,
             MAX(food_group) AS food_group_data,
             COUNT(DISTINCT nss_round) AS n_rounds,
             STRING_AGG(DISTINCT nss_round, ', ') AS rounds
      FROM consumption
      WHERE nss_round IS NOT NULL
      GROUP BY item_code
    )
    SELECT t.code AS item_code,
           %s
           t.food_group_data AS food_group_observed,
           t.n_rounds,
           t.rounds
    FROM t %s
    ORDER BY t.n_rounds DESC, t.code
    LIMIT %d
  ", sel, join_clause, as.integer(limit)))
}

ics_fg_shares <- function(con,
                          by = c("round", "state", "sector"),
                          round = NULL,
                          era = "all") {
  gk <- .group_keys(match.arg(by))
  .ics_query(con, sprintf("
    WITH base AS (
      %s
    ),
    grouped AS (
      SELECT nss_round, round_year, food_group%s,
             SUM(value * weight) AS weighted_spending,
             SUM(value * weight) / 1e9 AS spending_billion_rs,
             COUNT(*) AS n
      FROM base
      WHERE food_group IS NOT NULL
      GROUP BY nss_round, round_year, food_group%s
    )
    SELECT nss_round, round_year, food_group%s,
           weighted_spending,
           spending_billion_rs,
           weighted_spending / SUM(weighted_spending) OVER (
             PARTITION BY %s
           ) AS spending_share,
           n
    FROM grouped
    ORDER BY %s, spending_share DESC
  ", .base_cte(con, round, era),
     gk$select, gk$group_suffix, gk$outer_select,
     gk$partition,
     gk$order_by))
}

ics_state_consumption <- function(con,
                                   round = NULL,
                                   food_group = NULL,
                                   min_obs = 30L,
                                   limit = 500L) {
  fg_filter <- ""
  if (!is.null(food_group) && nzchar(food_group)) {
    fg_filter <- sprintf(" AND food_group = '%s'", .sql_str(food_group))
  }
  .ics_query(con, sprintf("
    WITH base AS (
      %s
    )
    SELECT %s AS state_name,
           nss_round, round_year, state,
           COALESCE(food_group, '(all food groups)') AS food_group,
           SUM(value * weight) / NULLIF(SUM(weight), 0) AS mean_monthly_value_rs,
           SUM(value * weight) AS total_weighted_value_rs,
           COUNT(*) AS n
    FROM base
    WHERE state IS NOT NULL%s
    GROUP BY state, nss_round, round_year, food_group
    HAVING COUNT(*) >= %d
    ORDER BY round_year, state_name, food_group
    LIMIT %d
  ", .base_cte(con, round, era = "all"), .state_case(), fg_filter,
     as.integer(min_obs), as.integer(limit)))
}

ics_item_trends <- function(con,
                             item,
                             by = c("round", "state", "sector"),
                             round = NULL) {
  by <- match.arg(by)
  gk <- .group_keys(by)
  has_cat <- "item_catalogue" %in% DBI::dbListTables(con)
  cat_name_expr <- if (has_cat) "LOWER(COALESCE(MAX(c.item_name), ''))" else "''"

  trimmed <- trimws(item)
  is_numeric_code <- grepl("^[0-9]+$", trimmed)

  name_expr <- "LOWER(COALESCE(b.item_name, ''))"
  if (is_numeric_code) {
    padded <- formatC(as.integer(trimmed), width = 3, flag = "0")
    cat_name <- tolower(.item_name_for_code(con, padded))
    code_cond <- if (nzchar(cat_name)) {
      sprintf("(b.item_code = '%s' OR %s LIKE '%%%s%%')", padded, name_expr, cat_name)
    } else {
      sprintf("b.item_code = '%s'", padded)
    }
  } else {
    kw <- tolower(.sql_str(trimmed))
    code_cond <- sprintf("(LOWER(b.item_code) LIKE '%%%s%%' OR %s LIKE '%%%s%%')",
                         kw, name_expr, kw)
  }

  .ics_query(con, sprintf("
    WITH base AS (
      %s
    ),
    matched AS (
      SELECT * FROM base b
      WHERE %s
    )
    SELECT nss_round, round_year%s,
           MIN(item_code) AS matched_item,
           MIN(item_name) AS item_name,
           SUM(value * weight) / NULLIF(SUM(weight), 0) AS mean_monthly_value_rs,
           SUM(quantity * weight) / NULLIF(SUM(CASE WHEN quantity IS NOT NULL THEN weight ELSE 0 END), 0)
             AS mean_monthly_quantity,
           SUM(value * weight) AS total_weighted_value_rs,
           COUNT(*) AS n
    FROM matched
    GROUP BY %s
    ORDER BY %s
  ", .base_cte(con, round, era = "all"),
     code_cond,
     gk$outer_select,
     gk$order_by,
     gk$order_by))
}

.item_name_for_code <- function(con, padded_code) {
  if (!"item_catalogue" %in% DBI::dbListTables(con)) return("")
  nm <- DBI::dbGetQuery(con, sprintf(
    "SELECT item_name FROM item_catalogue WHERE item_code = '%s' LIMIT 1",
    .sql_str(padded_code)
  ))$item_name
  if (length(nm) == 0 || is.na(nm)) "" else nm
}

ics_safe_sql <- function(con, query, max_rows = 10000L) {
  q <- trimws(query)
  q <- sub(";\\s*$", "", q)
  if (!grepl("^(SELECT|WITH)\\b", toupper(q))) {
    stop("Only SELECT/WITH queries are allowed.", call. = FALSE)
  }
  if (grepl(";", q)) {
    stop("Multiple statements are not allowed.", call. = FALSE)
  }
  if (!grepl("\\bLIMIT\\b", toupper(q), ignore.case = TRUE)) {
    q <- sprintf("%s LIMIT %d", q, as.integer(max_rows))
  }
  .ics_query(con, q)
}
