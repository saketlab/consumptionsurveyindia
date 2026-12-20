# consumptionsurveyindia <img src="man/figures/logo.png" align="right" height="139" alt="consumptionsurveyindia logo" />

<!-- badges: start -->
[![pkgdown](https://img.shields.io/badge/docs-consumptionsurveyindia.saketlab.org-blue)](https://consumptionsurveyindia.saketlab.org)
[![License: MIT](https://img.shields.io/badge/license-MIT-green.svg)](https://opensource.org/licenses/MIT)
<!-- badges: end -->

`consumptionsurveyindia` provides access to India's National Sample Survey (NSS) Household Consumption Expenditure Surveys. It covers 26 surveys (28 datasets) from 1983 to 2023-24 and harmonizes their 83 million unit-level records into a single Parquet file. Query food and non-food consumption by state, food group, sector, and round via DuckDB.

## Installation

```r
# install.packages("pak")
pak::pak("saketlab/consumptionsurveyindia")
```

## Data setup

Build the consumption database from MOSPI source data. You need a MOSPI API key from <https://microdata.gov.in> (My Account > API Keys) in `~/.Renviron` as `MOSPI_KEY`.

```r
library(consumptionsurveyindia)

ics_rounds()                                      # 28 datasets, 38th round to HCES 2023-24
ics_download("~/data/consumption_raw")            # raw files via mospiR (~3 GB)
ics_build("~/data/consumption_raw", "~/data/consumption_parquet")
ics_harmonize("~/data/consumption_parquet")       # -> consumption.parquet
```

The same steps are available from the shell. Install the `ics` command one time from R. The directory must be on your `PATH`:

```r
consumptionsurveyindia::ics_install_cli("~/.local/bin")
```

```bash
ics list                        # every round and its local status
ics download 68th-T1 68th-T2    # some rounds; no rounds means all
ics build
ics harmonize
ics get                         # download + build + harmonize
```

You can also search and estimate from the shell:

```bash
ics indicators protein                          # list or search the indicators
ics items brinjl --fuzzy                        # search the food items
ics estimate energy_kcal --round HCES-2023-24 --by state --sort asc --top 10
ics estimate item_households --item rice        # one item across the rounds
ics estimate nova_share --by sector --out nova.csv
ics help
```

`ics` uses `~/data/consumption_raw` and `~/data/consumption_parquet`. Change them with `--raw` and `--data`, or with the `ICS_RAW_DIR` and `ICS_DATA_DIR` environment variables.

Set the default data directory:

```r
options(ics.data_dir = "~/data/consumption_parquet")
```

## Quick start

A small bundled sample (`ics_example_dir()`) lets you try every function without downloading the full data. Its estimates are not representative.

```r
library(consumptionsurveyindia)
library(dplyr)

con <- ics_connect("~/data/consumption_parquet")

# What rounds are available?
ics_available_data(con)

# State-level consumption expenditure
ics_consumption_by_state(con)

# Break down by food group
ics_consumption_by_state(con, by_food_group = TRUE)

# Food group expenditure shares over time
ics_expenditure_shares(con)

# Query a specific item (by name or code)
ics_query_item(con, "rice", by = "state")

# Search available food items
ics_search_items("milk")

# Consumption by food group, by state or sector
ics_consumption_by_food_group(con, by = "state")

# Diet-disease linkage with healthsurveyindia
ics_correlate_food_disease(con, health_df)

# Per capita intake of energy, protein, fat, carbohydrate (NSS nutrition charts,
# or IFCT 2017 with composition = "ifct", which needs the 'thali' package, not public yet)
ics_nutrient_intake(con, c("68th-T1", "HCES-2023-24"), composition = "nss")

ics_disconnect(con)
```

## Core concepts

- All rounds are unified into a single `consumption` table with consistent columns (`state`, `sector`, `item_code`, `food_group`, `value`, `quantity`, `weight`). Item codes are linked to a bundled catalogue with food group classifications.

- HCES 2022-23 introduced a three-visit design. Pre-2022 and post-2022 rounds are not directly comparable. The `era` parameter filters by methodology period.

- Nutrient intake: `ics_nutrient_intake()` uses a crosswalk of every food item of every round to the NSS nutrition charts and to IFCT 2017 foods (`ics_ifct_crosswalk()`). With the NSS charts it reproduces the published "Nutritional Intake in India" estimates (`data-raw/validation/validate_nutrients.out`); see `data-raw/ifct_crosswalk/README.md` for the rules and the gaps of the IFCT composition.

- Section 5.x uses 30-day recall; Sections 6.x/7.x use 7-day recall (normalized to monthly).

## Other surveys

[bharatverse](https://bharatverse.saketlab.org) joins this package with the National Family Health Surveys, the Longitudinal Ageing Study in India and the education survey, and tells you which indicators are comparable.
