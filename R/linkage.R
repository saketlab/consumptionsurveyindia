# Cross-survey linkage with health data

#' Correlate food expenditure with disease costs
#'
#' Given health expenditure data by state (or district), compute
#' correlations between every food group/item expenditure share and
#' a specified disease category's hospitalization cost.
#'
#' This answers: "Which foods are most associated with spending on
#' cardiovascular disease / diabetes / cancer at the state level?"
#'
#' @param con A DBI connection from [ics_connect()].
#' @param health_df A data frame with columns `state_name` and at least
#'   one numeric disease expenditure column. Typically from
#'   the companion 'indiahealthsurvey' package.
#' @param disease Column name in `health_df` containing the disease cost
#'   to correlate against. Default `"mean_exp"`.
#' @param round Consumption survey round. Default `"HCES-2022-23"`.
#' @param level One of `"group"` (13 food groups), `"item"` (individual
#'   items), or `"both"`.
#' @param min_states Minimum states with data for a correlation to be
#'   computed. Default 10.
#' @return A tibble with columns: `food`, `type` ("group" or "item"),
#'   `correlation`, `n_states`, sorted by absolute correlation.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' # Toy health data: one value per state in the sample
#' states <- unique(ics_consumption_by_state(con, round = "HCES-2022-23", min_obs = 1)$state_name)
#' set.seed(1)
#' health <- data.frame(state_name = states, mean_exp = runif(length(states)))
#' ics_correlate_food_disease(con, health, level = "item", min_states = 5)
#' ics_disconnect(con)
ics_correlate_food_disease <- function(con,
                                       health_df,
                                       disease = "mean_exp",
                                       round = "HCES-2022-23",
                                       level = c("both", "group", "item"),
                                       min_states = 10L) {
  .check_con(con)
  .ensure_catalogue_table(con)
  level <- match.arg(level)

  if (!disease %in% names(health_df)) {
    cli::cli_abort("Column {.val {disease}} not found in health_df.")
  }
  if (!"state_name" %in% names(health_df)) {
    cli::cli_abort("Column {.val state_name} required in health_df.")
  }

  results <- list()

  # --- Food GROUP correlations ---
  if (level %in% c("both", "group")) {
    group_data <- ics_consumption_by_state(con,
      round = round,
      by_food_group = TRUE, min_obs = 30
    )
    if (nrow(group_data) > 0) {
      group_shares <- group_data |>
        dplyr::group_by(.data$state_name) |>
        dplyr::mutate(share = .data$total_value / sum(.data$total_value, na.rm = TRUE)) |>
        dplyr::ungroup()

      for (fg in unique(group_shares$food_group)) {
        fg_data <- group_shares |>
          dplyr::filter(.data$food_group == fg) |>
          dplyr::select("state_name", share = "share")

        merged <- dplyr::inner_join(fg_data, health_df, by = "state_name")
        if (nrow(merged) >= min_states) {
          r <- stats::cor(merged$share, merged[[disease]], use = "complete.obs")
          results[[length(results) + 1]] <- tibble::tibble(
            food = fg, type = "group", correlation = r,
            n_states = sum(!is.na(merged$share) & !is.na(merged[[disease]]))
          )
        }
      }
    }
  }

  # --- Food ITEM correlations ---
  if (level %in% c("both", "item")) {
    catalogue <- ics_item_catalogue()
    catalogue <- catalogue[!is.na(catalogue$item_name), ]

    state_expr <- .state_name_case()
    where <- .build_where(round = round)

    sql <- sprintf("
      SELECT %s AS state_name, t.item_code,
             SUM(value * weight) AS item_total
      FROM consumption t
      WHERE value IS NOT NULL AND weight IS NOT NULL AND weight > 0
        AND is_subtotal = FALSE AND state IS NOT NULL
        %s
      GROUP BY state, t.item_code
    ", state_expr, where)

    item_totals <- DBI::dbGetQuery(con, sql) |> tibble::as_tibble()

    # Compute per-state total food expenditure
    state_totals <- item_totals |>
      dplyr::group_by(.data$state_name) |>
      dplyr::summarise(state_total = sum(.data$item_total, na.rm = TRUE), .groups = "drop")

    item_shares <- dplyr::left_join(item_totals, state_totals, by = "state_name") |>
      dplyr::mutate(share = .data$item_total / .data$state_total)

    # Get item names
    code_to_name <- stats::setNames(catalogue$item_name, catalogue$item_code)

    for (code in unique(item_shares$item_code)) {
      code_data <- item_shares |>
        dplyr::filter(.data$item_code == code) |>
        dplyr::select("state_name", "share")

      merged <- dplyr::inner_join(code_data, health_df, by = "state_name")
      if (nrow(merged) >= min_states) {
        r <- stats::cor(merged$share, merged[[disease]], use = "complete.obs")
        item_name <- code_to_name[code]
        if (is.na(item_name)) item_name <- code
        results[[length(results) + 1]] <- tibble::tibble(
          food = paste0(item_name, " (", code, ")"),
          type = "item",
          correlation = r,
          n_states = sum(!is.na(merged$share) & !is.na(merged[[disease]]))
        )
      }
    }
  }

  if (length(results) == 0) {
    cli::cli_warn("No correlations computed. Check data overlap.")
    return(tibble::tibble())
  }

  dplyr::bind_rows(results) |>
    dplyr::arrange(dplyr::desc(abs(.data$correlation)))
}

#' Link consumption data with health expenditure
#'
#' Join state-level consumption aggregates with health expenditure data.
#'
#' @param con A DBI connection from [ics_connect()].
#' @param health_df A data frame with `state_name` and disease columns.
#' @param consumption_round Optional consumption round.
#' @return A tibble with both consumption shares and health columns.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' states <- ics_consumption_by_state(con, round = "HCES-2022-23", min_obs = 1)$state_name
#' health <- data.frame(state_name = unique(states), mean_exp = seq_along(unique(states)))
#' ics_link_health(con, health)
#' ics_disconnect(con)
ics_link_health <- function(con,
                            health_df,
                            consumption_round = "HCES-2022-23") {
  .check_con(con)

  consumption <- ics_consumption_by_state(con,
    round = consumption_round,
    by_food_group = TRUE, min_obs = 30
  )
  if (nrow(consumption) == 0L) {
    return(tibble::tibble())
  }

  consumption_wide <- consumption |>
    dplyr::group_by(.data$state_name) |>
    dplyr::mutate(
      total = sum(.data$total_value, na.rm = TRUE),
      share = .data$total_value / .data$total
    ) |>
    dplyr::ungroup() |>
    dplyr::select("state_name", "food_group", "share") |>
    tidyr::pivot_wider(
      names_from = "food_group", values_from = "share",
      names_prefix = "share_"
    )

  dplyr::inner_join(consumption_wide, health_df, by = "state_name")
}
