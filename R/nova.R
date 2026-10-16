# NOVA ultra-processing classification

#' NOVA food processing classification
#'
#' Load the NOVA classification mapping HCES item codes to the 4-level
#' NOVA food processing system:
#' - **NOVA 1**: Unprocessed or minimally processed foods
#' - **NOVA 2**: Processed culinary ingredients
#' - **NOVA 3**: Processed foods
#' - **NOVA 4**: Ultra-processed food products (UPF)
#'
#' @return A tibble with columns: `item_code`, `nova_group` (1-4),
#'   `nova_label`.
#' @export
#' @examples
#' ics_nova_classification()
ics_nova_classification <- function() {
  path <- system.file("extdata", "concordance", "nova_classification.csv",
    package = "consumptionsurveyindia"
  )
  if (!nzchar(path)) {
    cli::cli_abort("NOVA classification file not found.")
  }
  utils::read.csv(path,
    stringsAsFactors = FALSE,
    colClasses = c(item_code = "character")
  ) |>
    tibble::as_tibble()
}

#' Query consumption by NOVA processing level
#'
#' Compute expenditure shares across the 4 NOVA processing levels
#' by round, state, or sector.
#'
#' @param con A DBI connection from [ics_connect()].
#' @param round Optional round filter.
#' @param by One of `"round"`, `"state"`, or `"sector"`.
#' @param era Optional era filter.
#' @return A tibble with NOVA group expenditure shares.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_consumption_by_nova(con, by = "round")
#' ics_disconnect(con)
ics_consumption_by_nova <- function(con,
                                    round = NULL,
                                    by = c("round", "state", "sector"),
                                    era = "all") {
  .check_con(con)
  by <- match.arg(by)

  # Register NOVA table if not present
  if (!"nova_classification" %in% DBI::dbListTables(con)) {
    nova <- ics_nova_classification()
    DBI::dbWriteTable(con, "nova_classification", nova, overwrite = TRUE)
  }

  state_expr <- .state_name_case()
  where <- .build_where(round, era)

  group_extra <- switch(by,
    round  = "",
    state  = sprintf(", %s", state_expr),
    sector = ", CASE WHEN sector = 1 THEN 'Rural' WHEN sector = 2 THEN 'Urban' ELSE NULL END"
  )
  col_extra <- switch(by,
    round  = "",
    state  = sprintf(", %s AS state_name", state_expr),
    sector = ", CASE WHEN sector = 1 THEN 'Rural' WHEN sector = 2 THEN 'Urban' ELSE NULL END AS sector_label"
  )
  alias_extra <- switch(by,
    round = "",
    state = ", state_name",
    sector = ", sector_label"
  )

  sql <- sprintf("
    WITH base AS (
      SELECT nss_round, round_year, t.state, t.sector,
             n.nova_group, n.nova_label,
             value, weight
      FROM consumption t
      INNER JOIN nova_classification n ON n.item_code = t.item_code
      WHERE value IS NOT NULL AND weight IS NOT NULL AND weight > 0
        AND is_subtotal = FALSE
        %s
    ),
    grouped AS (
      SELECT nss_round, round_year, nova_group, nova_label
             %s,
             SUM(value * weight) AS weighted_spending,
             COUNT(*) AS n
      FROM base
      GROUP BY nss_round, round_year, nova_group, nova_label %s
    )
    SELECT nss_round, round_year, nova_group, nova_label %s,
           weighted_spending, n,
           weighted_spending / SUM(weighted_spending) OVER (
             PARTITION BY nss_round, round_year %s
           ) AS spending_share
    FROM grouped
    ORDER BY round_year, nova_group
  ", where, col_extra, group_extra, alias_extra, alias_extra)

  DBI::dbGetQuery(con, sql) |> tibble::as_tibble()
}
