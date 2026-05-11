.onLoad <- function(libname, pkgname) {
  op <- options()
  op_ics <- list(
    ics.data_dir = NULL
  )
  toset <- !(names(op_ics) %in% names(op))
  if (any(toset)) options(op_ics[toset])

  # Update ggplot2 geom defaults for consistent typography
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    ggplot2::update_geom_defaults("text", list(family = "Arial"))
    ggplot2::update_geom_defaults("label", list(family = "Arial"))
  }

  invisible()
}
