# State codes and geographic grouping

#' NSS state code mapping
#'
#' Named character vector mapping 2-digit NSS state codes to state names.
#' Covers all states and union territories as of 2024. Codes follow
#' the NSS coding scheme used across consumer expenditure surveys.
#'
#' @format A named character vector; names are state codes.
#' @export
#' @examples
#' ICS_STATE_CODES[c("27", "32")]
ICS_STATE_CODES <- c(
  "1"  = "Jammu & Kashmir",
  "2"  = "Himachal Pradesh",
  "3"  = "Punjab",
  "4"  = "Chandigarh",
  "5"  = "Uttarakhand",
  "6"  = "Haryana",
  "7"  = "Delhi",
  "8"  = "Rajasthan",
  "9"  = "Uttar Pradesh",
  "10" = "Bihar",
  "11" = "Sikkim",
  "12" = "Arunachal Pradesh",
  "13" = "Nagaland",
  "14" = "Manipur",
  "15" = "Mizoram",
  "16" = "Tripura",
  "17" = "Meghalaya",
  "18" = "Assam",
  "19" = "West Bengal",
  "20" = "Jharkhand",
  "21" = "Odisha",
  "22" = "Chhattisgarh",
  "23" = "Madhya Pradesh",
  "24" = "Gujarat",
  "25" = "Daman & Diu",
  "27" = "Maharashtra",
  "28" = "Andhra Pradesh",
  "29" = "Karnataka",
  "30" = "Goa",
  "31" = "Lakshadweep",
  "32" = "Kerala",
  "33" = "Tamil Nadu",
  "34" = "Puducherry",
  "35" = "Andaman & Nicobar Islands",
  "36" = "Telangana",
  "37" = "Ladakh",
  "38" = "Dadra & Nagar Haveli & Daman & Diu"
)

#' Group by state
#'
#' Add `state` to the dplyr grouping of a lazy table or data frame.
#'
#' @param tbl A `tbl_dbi` or data frame with a `state` column.
#' @return The input with `state` added to grouping.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_table(con, "consumption") |>
#'   ics_by_state() |>
#'   dplyr::summarise(n = dplyr::n()) |>
#'   dplyr::collect()
#' ics_disconnect(con)
ics_by_state <- function(tbl) {
  dplyr::group_by(tbl, .data$state, .add = TRUE)
}

#' Group by state and district
#'
#' Add `state` and `district` to the dplyr grouping.
#'
#' @param tbl A `tbl_dbi` or data frame with `state` and `district` columns.
#' @return The input with `state` and `district` added to grouping.
#' @export
#' @examples
#' con <- ics_connect(ics_example_dir())
#' ics_table(con, "consumption") |>
#'   dplyr::filter(nss_round == "HCES-2022-23") |>
#'   ics_by_district() |>
#'   dplyr::summarise(n = dplyr::n()) |>
#'   dplyr::collect()
#' ics_disconnect(con)
ics_by_district <- function(tbl) {
  dplyr::group_by(tbl, .data$state, .data$district, .add = TRUE)
}

#' Get LGD boundary geometry
#'
#' Download and cache state or district boundaries from bharatviz.org.
#' Uses the Local Government Directory (LGD) boundaries.
#'
#' @param level One of `"state"` or `"district"`.
#' @return An `sf` object with state_name, district_name, and geometry, or
#'   `NULL` (with a message) if the boundaries cannot be downloaded.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   states <- ics_get_boundaries("state")
#' }
#' }
ics_get_boundaries <- function(level = c("state", "district")) {
  level <- match.arg(level)

  if (!requireNamespace("sf", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg sf} is required. Install with {.code install.packages('sf')}.")
  }

  bharatviz_base <- "https://bharatviz.org"
  geojson_url <- switch(level,
    state    = paste0(bharatviz_base, "/India_LGD_states.geojson"),
    district = paste0(bharatviz_base, "/India_LGD_districts.geojson")
  )

  cache_key <- paste0("geo_", level)
  if (is.null(.geo_cache[[cache_key]])) {
    cli::cli_inform("Downloading {level} boundaries from bharatviz.org...")
    geo <- tryCatch(
      suppressWarnings(sf::st_read(geojson_url, quiet = TRUE)),
      error = function(e) {
        cli::cli_inform(c(
          "!" = "Could not download boundaries from {.url {geojson_url}}.",
          "x" = conditionMessage(e)
        ))
        NULL
      }
    )
    if (is.null(geo)) {
      return(NULL)
    }
    .geo_cache[[cache_key]] <- geo
  }
  .geo_cache[[cache_key]]
}

#' Attach geometry for choropleth mapping
#'
#' Join LGD boundary geometry to a data frame containing state or
#' district-level summary data. Handles state name normalisation
#' (e.g., "A & N Islands" to "Andaman & Nicobar Islands").
#'
#' @param df A data frame. For state-level: must have `state_name`.
#'   For district-level: must have `state_name` and `district_name`.
#' @param level One of `"state"` or `"district"`.
#' @return An `sf` object with geometry column attached, or `NULL` if the
#'   boundaries cannot be downloaded.
#' @export
#' @examples
#' \donttest{
#' if (requireNamespace("sf", quietly = TRUE)) {
#'   state_data <- data.frame(
#'     state_name = c("Kerala", "Tamil Nadu"),
#'     mean_exp = c(500, 400)
#'   )
#'   ics_attach_geometry(state_data, "state")
#' }
#' }
ics_attach_geometry <- function(df, level = c("state", "district")) {
  level <- match.arg(level)
  geo <- ics_get_boundaries(level)
  if (is.null(geo)) {
    return(NULL)
  }

  # Normalise state names for joining
  df$state_name <- .normalize_state_name(df$state_name)

  if (level == "state") {
    geo$state_name <- .normalize_state_name(geo$state_name)
    result <- dplyr::left_join(geo, df, by = "state_name")
  } else {
    geo$state_name <- .normalize_state_name(geo$state_name)
    if ("district_name" %in% names(df)) {
      result <- dplyr::left_join(geo, df, by = c("state_name", "district_name"))
    } else {
      cli::cli_abort("Column {.var district_name} not found in data frame.")
    }
  }
  result
}

#' List districts for a survey round
#'
#' Returns all districts present in a given survey round, with state
#' names and district names (where available from the DDI XML metadata).
#'
#' @param round Survey round name (e.g., `"HCES-2022-23"`, `"61st"`).
#'   If `NULL`, returns all rounds.
#' @return A tibble with columns: `round`, `round_year`, `state`,
#'   `state_name`, `district`, `district_name`.
#' @export
#' @examples
#' # Districts in HCES 2022-23
#' ics_districts("HCES-2022-23")
#' # All rounds
#' ics_districts()
ics_districts <- function(round = NULL) {
  # Load district codes per round
  codes_path <- system.file("extdata", "concordance", "district_codes_by_round.csv",
    package = "consumptionsurveyindia"
  )
  if (!nzchar(codes_path)) {
    cli::cli_abort("District crosswalk not found. Run data-raw/build_district_crosswalk.R.")
  }
  codes <- utils::read.csv(codes_path, stringsAsFactors = FALSE)

  # Load district names (from DDI XML)
  names_path <- system.file("extdata", "concordance", "district_names.csv",
    package = "consumptionsurveyindia"
  )
  if (nzchar(names_path)) {
    district_names <- utils::read.csv(names_path, stringsAsFactors = FALSE)
    district_names <- district_names[!is.na(district_names$district_name), ]
    # Build lookup: state_code-district_code -> district_name
    district_names$key <- paste(district_names$state_code, district_names$district_code, sep = "-")
    name_lookup <- stats::setNames(district_names$district_name, district_names$key)
  } else {
    name_lookup <- character(0)
  }

  # Add district names to codes
  codes$key <- paste(codes$state, codes$district, sep = "-")
  codes$district_name <- unname(name_lookup[codes$key])
  codes$key <- NULL

  if (!is.null(round)) {
    codes <- codes[codes$round == round, ]
  }

  tibble::as_tibble(codes)
}

#' Summary of district coverage across rounds
#'
#' Shows how many districts exist per round, which GeoJSON boundary
#' set best matches each round, and the name coverage rate.
#'
#' @return A tibble with per-round district statistics.
#' @export
#' @examples
#' ics_district_summary()
ics_district_summary <- function() {
  codes_path <- system.file("extdata", "concordance", "district_codes_by_round.csv",
    package = "consumptionsurveyindia"
  )
  if (!nzchar(codes_path)) {
    return(tibble::tibble())
  }
  codes <- utils::read.csv(codes_path, stringsAsFactors = FALSE)

  # Recommended GeoJSON per round year
  geojson_map <- function(year) {
    if (year <= 1995) {
      "India-1991-districts (478 districts)"
    } else if (year <= 2001) {
      "India-2001-districts (594 districts)"
    } else if (year <= 2012) {
      "India-2011-districts (641 districts)"
    } else if (year <= 2023) {
      "NFHS5-districts (711 districts)"
    } else {
      "LGD-districts (785 districts)"
    }
  }

  # Load names for coverage check
  districts_df <- ics_districts()

  codes |>
    dplyr::group_by(.data$round, .data$round_year) |>
    dplyr::summarise(
      n_districts = dplyr::n(),
      n_states = dplyr::n_distinct(.data$state, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      recommended_geojson = vapply(.data$round_year, geojson_map, character(1))
    ) |>
    dplyr::arrange(.data$round_year) |>
    tibble::as_tibble()
}

#' Normalise state names for cross-source joining
#' @noRd
.normalize_state_name <- function(x) {
  x <- trimws(x)
  # Common variations
  x <- gsub("Andaman and Nicobar Islands", "Andaman & Nicobar Islands", x)
  x <- gsub("A & N Islands", "Andaman & Nicobar Islands", x)
  x <- gsub("A&N Islands", "Andaman & Nicobar Islands", x)
  x <- gsub("Dadra & Nagar Haveli and Daman & Diu", "Dadra & Nagar Haveli & Daman & Diu", x)
  x <- gsub("Dadra and Nagar Haveli and Daman and Diu", "Dadra & Nagar Haveli & Daman & Diu", x)
  x <- gsub("Dadra & Nagar Haveli And Daman & Diu", "Dadra & Nagar Haveli & Daman & Diu", x)
  x <- gsub("Orissa", "Odisha", x)
  x <- gsub("Pondicherry", "Puducherry", x)
  x <- gsub("Uttaranchal", "Uttarakhand", x)
  x <- gsub("Chattisgarh", "Chhattisgarh", x)
  x
}

# Internal geometry cache
.geo_cache <- new.env(parent = emptyenv())
