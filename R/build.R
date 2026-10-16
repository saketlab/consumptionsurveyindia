# Stage 1 ETL: Download and parse raw data to Parquet

#' Build consumption expenditure data from MOSPI downloads
#'
#' Download unit-level microdata from microdata.gov.in via mospiR,
#' parse Nesstar binary or fixed-width files via nesstarR, and write
#' raw Parquet files. This is Stage 1 of the two-stage ETL; run
#' [ics_harmonize()] afterwards to apply concordance tables.
#'
#' @param round Character string identifying the survey round. Must match
#'   a key in [ics_rounds()]. Examples: `"68th"`, `"HCES-2022-23"`.
#' @param raw_dir Path to directory containing downloaded raw data files.
#'   If `NULL`, downloads to a temp directory via mospiR.
#' @param output_dir Path where Parquet files and labels.duckdb will be
#'   written. Created if it does not exist.
#' @param api_key MOSPI API key. If `NULL`, reads from environment
#'   variable `MOSPI_API_KEY`.
#' @param compression Parquet compression codec. Default `"zstd"`.
#' @return Invisibly returns `output_dir`.
#' @export
#' @examples
#' \dontrun{
#' # Downloads several hundred MB and needs a MOSPI API key
#' ics_build("68th", output_dir = tempfile("ics_"))
#' }
ics_build <- function(round,
                      raw_dir = NULL,
                      output_dir,
                      api_key = NULL,
                      compression = "zstd") {
  .validate_round(round)
  spec <- ICS_ROUNDS[[round]]

  if (!requireNamespace("arrow", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg arrow} is required. Install with {.code install.packages('arrow')}.")
  }

  dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)
  api_key <- api_key %||% Sys.getenv("MOSPI_API_KEY", unset = NA_character_)

  cli::cli_inform(c("i" = "Building {.val {round}} ({spec$description})"))

  # Stage 1a: Download if raw_dir not provided
  if (is.null(raw_dir)) {
    raw_dir <- .download_round(round, spec, api_key)
  }

  if (!dir.exists(raw_dir)) {
    cli::cli_abort("Raw data directory not found: {.path {raw_dir}}")
  }

  # Stage 1b: Parse based on format
  if (spec$format == "nesstar") {
    .build_nesstar(round, spec, raw_dir, output_dir, compression)
  } else if (spec$format == "fwf") {
    .build_fwf(round, spec, raw_dir, output_dir, compression)
  } else {
    cli::cli_abort("Unknown format {.val {spec$format}} for round {.val {round}}")
  }

  cli::cli_inform(c("v" = "Build complete for {.val {round}}. Output: {.path {output_dir}}"))
  invisible(output_dir)
}

#' Download round data via mospiR
#' @noRd
.download_round <- function(round, spec, api_key) {
  if (!requireNamespace("mospiR", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg mospiR} is required for downloading data.",
      "i" = "Install with {.code remotes::install_github('saketkc/mospiR')}",
      "i" = "Or download data manually and pass {.arg raw_dir}."
    ))
  }

  if (is.na(api_key) || !nzchar(api_key)) {
    cli::cli_abort(c(
      "MOSPI API key not found.",
      "i" = "Set {.envvar MOSPI_API_KEY} environment variable.",
      "i" = "Get a key from {.url https://microdata.gov.in}"
    ))
  }

  if (is.null(spec$idno)) {
    cli::cli_abort(c(
      "No dataset ID registered for round {.val {round}}.",
      "i" = "Use {.code mospiR::list_datasets()} to find the ID, then update ICS_ROUNDS."
    ))
  }

  dl_dir <- file.path(tempdir(), paste0("ics_", round))
  dir.create(dl_dir, recursive = TRUE, showWarnings = FALSE)

  cli::cli_inform(c("i" = "Downloading {.val {spec$idno}} from microdata.gov.in..."))

  # List and download all files for this dataset
  tryCatch(
    {
      files <- mospiR::list_files(spec$idno, api_key = api_key)
      cli::cli_inform(c("i" = "Found {nrow(files)} file{?s} to download"))

      for (i in seq_len(nrow(files))) {
        mospiR::download_file(
          dataset_id = spec$idno,
          file_name = files$file_name[i],
          folder_path = dl_dir,
          api_key = api_key
        )
      }
    },
    error = function(e) {
      cli::cli_abort(c(
        "Download failed for round {.val {round}}:",
        "x" = conditionMessage(e),
        "i" = "Check your API key and network connection."
      ))
    }
  )

  dl_dir
}

#' Parse Nesstar format files
#' @noRd
.build_nesstar <- function(round, spec, raw_dir, output_dir, compression) {
  if (!requireNamespace("nesstarR", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg nesstarR} is required. Install with {.code remotes::install_github('saketkc/nesstarR')}.")
  }

  # Find .Nesstar files in raw_dir
  nesstar_files <- list.files(raw_dir,
    pattern = "\\.Nesstar$|\\.NSDstat$",
    full.names = TRUE, recursive = TRUE
  )
  if (length(nesstar_files) == 0L) {
    cli::cli_abort("No Nesstar files found in {.path {raw_dir}}")
  }

  # Initialize labels database
  labels_db <- file.path(output_dir, "labels.duckdb")
  labels_con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), dbdir = labels_db)
  on.exit(DBI::dbDisconnect(labels_con, shutdown = TRUE), add = TRUE)

  DBI::dbExecute(labels_con, "
    CREATE TABLE IF NOT EXISTS meta_variable_labels (
      table_name VARCHAR,
      variable VARCHAR,
      variable_label VARCHAR
    )
  ")
  DBI::dbExecute(labels_con, "
    CREATE TABLE IF NOT EXISTS meta_value_labels (
      table_name VARCHAR,
      variable VARCHAR,
      value VARCHAR,
      label VARCHAR
    )
  ")

  for (nf in nesstar_files) {
    cli::cli_inform(c("i" = "Parsing {.file {basename(nf)}}"))

    parsed <- nesstarR::nesstar_parse(nf)
    datasets <- nesstarR::nesstar_datasets(parsed)
    n_datasets <- nrow(datasets)

    for (ds_idx in seq_len(n_datasets)) {
      ds <- nesstarR::nesstar_read_dataset(parsed, ds_idx)
      tbl_name <- sprintf("%s_ds%02d", round, ds_idx)

      # Add round metadata
      ds$nss_round <- round
      ds$round_year <- spec$year

      # Write Parquet
      pq_path <- file.path(output_dir, paste0(tbl_name, ".parquet"))
      arrow::write_parquet(ds, pq_path, compression = compression)
      cli::cli_inform(c("v" = "  {.val {tbl_name}}: {nrow(ds)} rows, {ncol(ds)} cols"))

      # Extract and store variable labels
      tryCatch(
        {
          meta <- nesstarR::nesstar_metadata(parsed)
          vars <- nesstarR::nesstar_variables(parsed, ds_idx)
          if (!is.null(vars) && nrow(vars) > 0L) {
            var_labels <- tibble::tibble(
              table_name = tbl_name,
              variable = vars$name,
              variable_label = vars$label
            )
            DBI::dbAppendTable(labels_con, "meta_variable_labels", var_labels)
          }
        },
        error = function(e) {
          cli::cli_warn("Could not extract labels for {.val {tbl_name}}: {conditionMessage(e)}")
        }
      )
    }
  }
}

#' Parse fixed-width format files
#' @noRd
.build_fwf <- function(round, spec, raw_dir, output_dir, compression) {
  fwf_specs <- .get_fwf_specs(round)

  if (is.null(fwf_specs)) {
    cli::cli_abort("No fixed-width specs defined for round {.val {round}}.")
  }

  # Initialize labels database
  labels_db <- file.path(output_dir, "labels.duckdb")
  labels_con <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE), dbdir = labels_db)
  on.exit(DBI::dbDisconnect(labels_con, shutdown = TRUE), add = TRUE)

  DBI::dbExecute(labels_con, "
    CREATE TABLE IF NOT EXISTS meta_variable_labels (
      table_name VARCHAR, variable VARCHAR, variable_label VARCHAR
    )
  ")
  DBI::dbExecute(labels_con, "
    CREATE TABLE IF NOT EXISTS meta_value_labels (
      table_name VARCHAR, variable VARCHAR, value VARCHAR, label VARCHAR
    )
  ")

  for (level_name in names(fwf_specs)) {
    level_spec <- fwf_specs[[level_name]]
    pattern <- level_spec$pattern
    files <- list.files(raw_dir,
      pattern = pattern, full.names = TRUE,
      recursive = TRUE
    )

    if (length(files) == 0L) {
      cli::cli_warn("No files matching {.val {pattern}} in {.path {raw_dir}}")
      next
    }

    for (f in files) {
      cli::cli_inform(c("i" = "Parsing {.file {basename(f)}}"))

      lines <- readLines(f, warn = FALSE)
      if (length(lines) == 0L) next

      # Parse fixed-width columns
      widths <- level_spec$widths
      col_names <- level_spec$col_names
      col_labels <- level_spec$col_labels %||% col_names

      # Use readr if available, otherwise base R
      if (requireNamespace("readr", quietly = TRUE)) {
        df <- readr::read_fwf(
          f,
          col_positions = readr::fwf_widths(widths, col_names),
          col_types = readr::cols(.default = readr::col_character()),
          show_col_types = FALSE
        )
      } else {
        # Base R fallback
        starts <- c(1L, cumsum(widths[-length(widths)]) + 1L)
        ends <- cumsum(widths)
        df <- data.frame(
          lapply(seq_along(col_names), function(i) {
            substr(lines, starts[i], ends[i])
          }),
          stringsAsFactors = FALSE
        )
        names(df) <- col_names
        df <- tibble::as_tibble(df)
      }

      # Try numeric conversion for columns that look numeric
      for (col in col_names) {
        vals <- trimws(df[[col]])
        suppressWarnings({
          num_vals <- as.numeric(vals)
        })
        if (!all(is.na(num_vals[nzchar(vals)]))) {
          non_na <- vals[nzchar(vals)]
          num_non_na <- as.numeric(non_na)
          if (sum(is.na(num_non_na)) / length(num_non_na) < 0.01) {
            df[[col]] <- num_vals
          }
        }
      }

      # Add metadata
      df$nss_round <- round
      df$round_year <- spec$year

      tbl_name <- sprintf("%s_%s", round, level_name)
      pq_path <- file.path(output_dir, paste0(tbl_name, ".parquet"))
      arrow::write_parquet(df, pq_path, compression = compression)
      cli::cli_inform(c("v" = "  {.val {tbl_name}}: {nrow(df)} rows, {ncol(df)} cols"))

      # Store variable labels
      if (!is.null(col_labels)) {
        var_labels <- tibble::tibble(
          table_name = tbl_name,
          variable = col_names,
          variable_label = col_labels
        )
        DBI::dbAppendTable(labels_con, "meta_variable_labels", var_labels)
      }
    }
  }
}

#' Get fixed-width file specs for a round
#'
#' Returns named list of level specs, each with: pattern, widths,
#' col_names, col_labels.
#' @noRd
.get_fwf_specs <- function(round) {
  # FWF specs will be added per round as needed
  # Placeholder: returns NULL for rounds without defined specs
  specs <- list()

  # Add specs for specific rounds here as they are researched
  # Example structure:
  # specs[["38th"]] <- list(
  #   lvl01 = list(

  #     pattern = "lvl.?01\\.txt$",
  #     widths = c(2, 3, 5, ...),
  #     col_names = c("round", "state", "district", ...),
  #     col_labels = c("Round", "State code", "District code", ...)
  #   )
  # )

  specs[[round]]
}
