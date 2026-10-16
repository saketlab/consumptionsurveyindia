# Stage 2 ETL: Harmonize raw data using concordance tables

#' Harmonize consumption expenditure data
#'
#' Apply food item and state concordance tables to raw Parquet files
#' produced by [ics_build()]. Writes a unified `consumption.parquet`
#' with harmonized food group codes, state names, and standardized
#' column names.
#'
#' This is Stage 2 of the two-stage ETL pipeline.
#'
#' @param data_dir Path to directory containing raw Parquet files from
#'   [ics_build()].
#' @param rounds Character vector of round names to harmonize. If `NULL`,
#'   harmonizes all rounds found in `data_dir`.
#' @param compression Parquet compression codec. Default `"zstd"`.
#' @return Invisibly returns `data_dir`.
#' @export
#' @examples
#' \dontrun{
#' # Needs raw Parquet files written by ics_build()
#' ics_harmonize("path/to/consumption_parquet", rounds = "68th")
#' }
ics_harmonize <- function(data_dir,
                          rounds = NULL,
                          compression = "zstd") {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg arrow} is required.")
  }

  data_dir <- normalizePath(data_dir, mustWork = TRUE)

  # Find raw Parquet files
  pq_files <- list.files(data_dir, pattern = "\\.parquet$", full.names = TRUE)
  pq_files <- pq_files[!grepl("^consumption\\.parquet$", basename(pq_files))]

  if (length(pq_files) == 0L) {
    cli::cli_abort("No raw Parquet files found in {.path {data_dir}}.")
  }

  # Filter to requested rounds
  if (!is.null(rounds)) {
    for (r in rounds) .validate_round(r)
    pq_files <- pq_files[grepl(
      paste0("^(", paste(rounds, collapse = "|"), ")_"),
      basename(pq_files)
    )]
  }

  cli::cli_inform(c("i" = "Harmonizing {length(pq_files)} raw file{?s}"))

  # Process each round
  all_consumption <- list()

  for (pq in pq_files) {
    tbl_name <- tools::file_path_sans_ext(basename(pq))
    round <- sub("_.*$", "", tbl_name)

    cli::cli_inform(c("i" = "Processing {.val {tbl_name}}"))

    df <- arrow::read_parquet(pq)

    # Extract consumption records using round-specific specs
    consumption <- .extract_consumption(df, round, tbl_name)
    if (is.null(consumption) || nrow(consumption) == 0L) next

    # Apply food item concordance
    consumption <- ics_map_food_groups(consumption, round)

    # Apply state concordance
    state_conc <- ics_state_concordance(round = round)
    if (nrow(state_conc) > 0L) {
      state_lookup <- stats::setNames(
        state_conc$state_name,
        as.character(state_conc$harmonized_code)
      )
      consumption$state_name <- state_lookup[as.character(consumption$state)]
    } else {
      consumption$state_name <- ICS_STATE_CODES[as.character(consumption$state)]
    }

    # Add era classification
    spec <- ICS_ROUNDS[[round]]
    consumption$era <- spec$era

    # Add sector labels
    consumption$sector_label <- ifelse(
      consumption$sector == 1L, "Rural",
      ifelse(consumption$sector == 2L, "Urban", NA_character_)
    )

    all_consumption[[tbl_name]] <- consumption
  }

  if (length(all_consumption) == 0L) {
    cli::cli_warn("No consumption records extracted. Check round-specific extraction specs.")
    return(invisible(data_dir))
  }

  # Combine all rounds
  combined <- dplyr::bind_rows(all_consumption)

  # Write harmonized output
  out_path <- file.path(data_dir, "consumption.parquet")
  arrow::write_parquet(combined, out_path, compression = compression)

  cli::cli_inform(c(
    "v" = "Harmonization complete.",
    "i" = "{nrow(combined)} records across {length(unique(combined$nss_round))} round{?s}",
    "i" = "Output: {.path {out_path}}"
  ))

  invisible(data_dir)
}

#' Extract consumption records from a raw dataset
#'
#' Round-specific extraction logic to pull food consumption item-level
#' records from raw parsed data.
#'
#' @param df Raw data frame from Parquet file.
#' @param round Round name.
#' @param tbl_name Source table name (e.g., "HCES-2022-23_ds01").
#' @return A tibble with standardized columns: `nss_round`, `round_year`,
#'   `state`, `district`, `sector`, `item_code`, `item_description`,
#'   `quantity`, `value`, `multiplier`, `weight`, or `NULL` if no
#'   extraction spec exists.
#' @noRd
.extract_consumption <- function(df, round, tbl_name) {
  # Round-specific extraction specs
  # Each spec maps raw column names to standardized names
  # These must be populated as we discover the actual column layouts

  spec <- .get_extraction_spec(round, tbl_name)
  if (is.null(spec)) {
    cli::cli_warn("No extraction spec for {.val {tbl_name}}. Skipping.")
    return(NULL)
  }

  # Map columns using the spec
  result <- tibble::tibble(
    nss_round   = round,
    round_year  = .safe_col(df, spec$round_year %||% "round_year", "integer"),
    state       = .safe_col(df, spec$state, "integer"),
    district    = .safe_col(df, spec$district %||% "district", "integer"),
    sector      = .safe_col(df, spec$sector, "integer"),
    item_code   = .safe_col(df, spec$item_code, "integer"),
    quantity    = .safe_col(df, spec$quantity %||% "quantity", "numeric"),
    value       = .safe_col(df, spec$value, "numeric"),
    multiplier  = .safe_col(df, spec$multiplier %||% "multiplier", "numeric")
  )

  # Compute weight from multiplier
  result$weight <- result$multiplier / 100

  # Drop rows with no item code
  result <- dplyr::filter(result, !is.na(.data$item_code))

  result
}

#' Get extraction spec for a round and table
#'
#' Returns a named list mapping standardized column names to raw column
#' names, or NULL if no spec exists.
#' @noRd
.get_extraction_spec <- function(round, tbl_name) {
  # Extraction specs are added per round as we discover column layouts
  # from the actual Nesstar/FWF metadata

  # Placeholder specs for target rounds
  # These need to be updated with actual column names after running
  # ics_build() and inspecting the raw Parquet files
  specs <- list()

  # HCES 2022-23: FDQ (Food items) questionnaire
  # Column names TBD after first parse
  # specs[["HCES-2022-23_ds01"]] <- list(
  #   state = "st",
  #   district = "dist",
  #   sector = "sec",
  #   item_code = "item_code",
  #   quantity = "qty",
  #   value = "val",
  #   multiplier = "mult",
  #   round_year = NULL  # uses df$round_year added by ics_build()
  # )

  specs[[tbl_name]]
}
