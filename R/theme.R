# ggplot2 theme and colour scales

#' ICS colour palette
#'
#' Named character vector of colours for food groups,
#' using an Okabe-Ito colorblind-safe palette.
#'
#' @format A named character vector of hex colours.
#' @export
#' @examples
#' ics_colours["Cereals"]
ics_colours <- c(
  "Cereals"                      = "#E69F00",
  "Pulses"                       = "#56B4E9",
  "Milk & milk products"         = "#F0E442",
  "Edible oils"                  = "#D55E00",
  "Vegetables"                   = "#009E73",
  "Fruits"                       = "#CC79A7",
  "Egg fish & meat"              = "#0072B2",
  "Sugar & honey"                = "#999999",
  "Spices"                       = "#882255",
  "Beverages & processed foods"  = "#44AA99",
  "Other food"                   = "#BBBBBB",
  "Food eaten outside"           = "#332288",
  # Sector colours
  "Rural"                        = "#009E73",
  "Urban"                        = "#D55E00"
)

#' ICS ggplot2 theme
#'
#' A clean theme for consumption survey visualisations, adapted from
#' `theme_minimal()` with context-aware sizing.
#'
#' @param base_size Base font size. If `NULL`, determined by `context`.
#' @param base_family Font family. Default `""` (the device default).
#' @param context One of `"screen"`, `"print"`, or `"slide"`.
#' @return A ggplot2 theme.
#' @export
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(wt, mpg)) +
#'   geom_point() +
#'   theme_ics(context = "slide")
theme_ics <- function(base_size = NULL,
                      base_family = "",
                      context = c("screen", "print", "slide")) {
  context <- match.arg(context)

  defaults <- switch(context,
    print  = list(size = 8, line_w = 0.2, title_bump = 2, legend = "top"),
    screen = list(size = 11, line_w = 0.3, title_bump = 2, legend = "top"),
    slide  = list(size = 16, line_w = 0.5, title_bump = 4, legend = "right")
  )

  base_size <- base_size %||% defaults$size

  ggplot2::theme_minimal(base_size = base_size, base_family = base_family) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(
        size = base_size + defaults$title_bump,
        face = "bold",
        margin = ggplot2::margin(b = base_size / 2)
      ),
      plot.subtitle = ggplot2::element_text(
        colour = "grey40",
        margin = ggplot2::margin(b = base_size)
      ),
      legend.position = defaults$legend,
      panel.grid.minor = ggplot2::element_blank(),
      axis.title = ggplot2::element_text(size = base_size - 1),
      strip.text = ggplot2::element_text(face = "bold")
    )
}

#' Manual fill scale for food groups
#'
#' @param ... Additional arguments passed to [ggplot2::scale_fill_manual()].
#' @return A ggplot2 scale.
#' @export
#' @examples
#' library(ggplot2)
#' df <- data.frame(group = c("Cereals", "Pulses"), share = c(0.6, 0.4))
#' ggplot(df, aes(group, share, fill = group)) +
#'   geom_col() +
#'   scale_fill_ics()
scale_fill_ics <- function(...) {
  ggplot2::scale_fill_manual(values = ics_colours, ...)
}

#' Manual colour scale for food groups
#'
#' @param ... Additional arguments passed to [ggplot2::scale_colour_manual()].
#' @return A ggplot2 scale.
#' @export
#' @examples
#' library(ggplot2)
#' df <- data.frame(
#'   year = c(2012, 2023, 2012, 2023),
#'   group = rep(c("Rural", "Urban"), each = 2),
#'   v = 1:4
#' )
#' ggplot(df, aes(year, v, colour = group)) +
#'   geom_line() +
#'   scale_colour_ics()
scale_colour_ics <- function(...) {
  ggplot2::scale_colour_manual(values = ics_colours, ...)
}
