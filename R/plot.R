# Visualisation functions

#' Plot food group expenditure composition
#'
#' Stacked bar chart showing food group expenditure shares by round.
#'
#' @param shares Output from [ics_expenditure_shares()].
#' @param title Plot title.
#' @return A ggplot2 object.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_plot_composition(ics_expenditure_shares(con))
#' ics_disconnect(con)
ics_plot_composition <- function(shares,
                                 title = "Food expenditure composition by survey round") {
  shares |>
    dplyr::filter(!is.na(.data$food_group)) |>
    ggplot2::ggplot(ggplot2::aes(
      x = factor(.data$round_year),
      y = .data$spending_share,
      fill = .data$food_group
    )) +
    ggplot2::geom_col(position = "stack", width = 0.7) +
    scale_fill_ics() +
    ggplot2::scale_y_continuous(labels = scales::percent_format()) +
    ggplot2::labs(
      title = title,
      x = "Survey year",
      y = "Expenditure share",
      fill = "Food group"
    ) +
    theme_ics()
}

#' Plot consumption trends over time
#'
#' Line chart showing mean consumption expenditure by food group
#' across survey rounds.
#'
#' @param by_group Output from [ics_consumption_by_food_group()] or
#'   similar grouped data.
#' @param title Plot title.
#' @return A ggplot2 object.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_plot_trends(ics_consumption_by_food_group(con))
#' ics_disconnect(con)
ics_plot_trends <- function(by_group,
                            title = "Consumption trends by food group") {
  by_group |>
    dplyr::filter(!is.na(.data$food_group)) |>
    ggplot2::ggplot(ggplot2::aes(
      x = .data$round_year,
      y = .data$weighted_spending / 1000,
      colour = .data$food_group
    )) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_point(size = 2) +
    scale_colour_ics() +
    ggplot2::labs(
      title = title,
      x = "Survey year",
      y = "Weighted spending (thousands Rs.)",
      colour = "Food group"
    ) +
    theme_ics()
}

#' Plot state-level choropleth map
#'
#' Choropleth map of a consumption variable by state.
#'
#' @param state_data A data frame with `state_name` and a numeric column
#'   to map.
#' @param fill_var Name of the numeric column to use for fill.
#' @param title Plot title.
#' @return A ggplot2 object (requires sf package), or `NULL` if the
#'   boundaries cannot be downloaded.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   con <- ics_connect(ics_example_dir())
#'   by_state <- ics_consumption_by_state(con, round = "HCES-2022-23", min_obs = 1)
#'   ics_plot_map(by_state, "value_per_capita")
#'   ics_disconnect(con)
#' }
#' }
ics_plot_map <- function(state_data, fill_var, title = NULL) {
  if (!requireNamespace("sf", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg sf} is required for map plots.")
  }

  geo_data <- ics_attach_geometry(state_data, level = "state")
  if (is.null(geo_data)) {
    return(NULL)
  }

  ggplot2::ggplot(geo_data) +
    ggplot2::geom_sf(ggplot2::aes(fill = .data[[fill_var]]),
      colour = "white", linewidth = 0.2
    ) +
    ggplot2::scale_fill_viridis_c(option = "C") +
    ggplot2::labs(title = title, fill = fill_var) +
    theme_ics() +
    ggplot2::theme(
      axis.text = ggplot2::element_blank(),
      axis.ticks = ggplot2::element_blank(),
      panel.grid = ggplot2::element_blank()
    )
}
