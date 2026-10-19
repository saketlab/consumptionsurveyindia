# State codes and geographic grouping

#' Census state codes
#'
#' Named character vector mapping census 2011 state codes to state names,
#' with 36 Telangana, 37 Ladakh and 38 for the merged Dadra & Nagar Haveli
#' and Daman & Diu. These are the `state` codes of the 57th to 68th rounds
#' and, except 25, of HCES 2022-23 and 2023-24.
#'
#' NSS used other codes before the 57th round: alphabetical lists that
#' changed in the 44th, 49th and 56th rounds (`state = 2` is Andhra Pradesh
#' in the 38th-56th rounds, Himachal Pradesh from the 57th). HCES uses 25
#' for the merged Dadra & Nagar Haveli and Daman & Diu. Do not use this
#' vector to name the `state` column of `consumption`; use
#' [ics_state_concordance()], keyed by round and code. The
#' `harmonized_code` column of that table uses these
#' codes.
#'
#' @format A named character vector; names are state codes.
#' @seealso [ics_state_concordance()]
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
  "26" = "Dadra & Nagar Haveli",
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
#' Download and cache state or district boundaries from bharatviz
#' (geo.bharatviz.org).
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

  bharatviz_base <- "https://geo.bharatviz.org/geojsons/districts"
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
#' names and district names. Both are looked up by round and code: state
#' names follow the round's state codes ([ics_state_concordance()]), and
#' district names come from the district code list that the round's codes
#' follow (NSS lists of regions and their composition, sub-stratum tables
#' and the 68th district code list), because NSS renumbered districts
#' between rounds. District names are spelled as printed in that list. A
#' code that is not in the list has `NA` as its name.
#'
#' @param round Survey round name (e.g., `"HCES-2022-23"`, `"61st"`).
#'   If `NULL`, returns all rounds.
#' @return A data frame with columns: `round`, `round_year`, `state`,
#'   `state_name`, `district`, `district_name`, `source` (the list and
#'   page that gives the name).
#' @export
#' @examples
#' # Districts in HCES 2022-23
#' head(ics_districts("HCES-2022-23"))
#' # District 1 of Andhra Pradesh: Srikakulam in the 55th, Adilabad in the 61st
#' d <- ics_districts()
#' d[d$state_name == "Andhra Pradesh" & d$district == 1 &
#'   d$round %in% c("55th", "61st"), c("round", "district_name")]
ics_districts <- function(round = NULL) {
  if (!is.null(round)) .validate_round(round)
  codes <- .read_concordance("district_codes_by_round.csv")
  district_names <- .read_concordance("district_names.csv")
  key <- function(x) paste(x$round, x$state, x$district, sep = "|")
  i <- match(key(codes), key(district_names))
  codes$district_name <- district_names$district_name[i]
  codes$source <- district_names$source[i]
  if (!is.null(round)) {
    codes <- codes[codes$round %in% round, ]
  }
  rownames(codes) <- NULL
  codes
}

#' Summary of district coverage across rounds
#'
#' Shows how many districts exist per round, how many of them have a name
#' ([ics_districts()]), and which GeoJSON boundary set best matches each
#' round.
#'
#' @return A tibble with per-round district statistics: `round`,
#'   `round_year`, `n_districts`, `n_named`, `n_states`,
#'   `recommended_geojson`.
#' @export
#' @examples
#' ics_district_summary()
ics_district_summary <- function() {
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

  ics_districts() |>
    dplyr::group_by(.data$round, .data$round_year) |>
    dplyr::summarise(
      n_districts = dplyr::n(),
      n_named = sum(!is.na(.data$district_name)),
      n_states = dplyr::n_distinct(.data$state, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      recommended_geojson = vapply(.data$round_year, geojson_map, character(1))
    ) |>
    dplyr::arrange(.data$round_year, .data$round) |>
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
  x <- gsub("^D & N Haveli$", "Dadra & Nagar Haveli", x)
  x <- gsub("Orissa", "Odisha", x)
  x <- gsub("Pondicherry", "Puducherry", x)
  x <- gsub("Uttaranchal", "Uttarakhand", x)
  x <- gsub("Chattisgarh", "Chhattisgarh", x)
  # Misspellings in the 57th-62nd CSV releases
  x <- gsub("^Chhatisgarh$", "Chhattisgarh", x)
  x <- gsub("^Tamilnadu$", "Tamil Nadu", x)
  x <- gsub("^Andaman & Nicob[ae]r( Is\\.?)?$", "Andaman & Nicobar Islands", x)
  x <- gsub("^Andhra Pardesh$", "Andhra Pradesh", x)
  x <- gsub("^Maharastra$", "Maharashtra", x)
  x <- gsub("^Gujrat$", "Gujarat", x)
  x <- gsub("^Pondicheri$", "Puducherry", x)
  x
}

# Internal geometry cache
.geo_cache <- new.env(parent = emptyenv())
