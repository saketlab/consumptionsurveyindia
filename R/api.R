#' Start the consumptionsurveyindia REST API
#'
#' Launches the bundled plumber API so the package can be consumed by any
#' HTTP client. Reads the harmonized consumption parquet dataset and serves
#' it over REST.
#'
#' @param host Host address to bind. Default `"127.0.0.1"` (localhost only).
#'   Use `"0.0.0.0"` to accept external connections.
#' @param port Port number. Default `8795`.
#' @param data_dir Optional path to the consumption survey dataset directory.
#'   If `NULL`, the API uses `ICS_DATA_DIR` or its bundled default.
#' @param ... Additional arguments passed to `plumber`'s `$run()` method.
#'
#' @return Called for its side effect; does not return under normal operation.
#' @export
#' @examples
#' \dontrun{
#' serve()
#' serve(port = 9000)
#' serve(data_dir = "D:/Academics/DH307/consumptionsurveyindiadataset")
#' }
serve <- function(host = "127.0.0.1", port = 8795L, data_dir = NULL, ...) {
  rlang::check_installed("plumber", reason = "to start the REST API")
  plumber_r <- system.file("server", "api.R", package = "consumptionsurveyindia")
  if (nchar(plumber_r) == 0L) {
    cli::cli_abort("api.R not found. Re-install the {.pkg consumptionsurveyindia} package.")
  }
  if (!is.null(data_dir)) {
    Sys.setenv(ICS_DATA_DIR = data_dir)
  }
  cli::cli_alert_info("Starting consumptionsurveyindia API on http://{host}:{port}")
  plumber::plumb(plumber_r)[["run"]](host = host, port = port, quiet = FALSE, ...)
}
