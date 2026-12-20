# consumptionsurveyindia 0.1.0

* The `ics` command-line tool also lists and searches indicators and food items
  and calculates estimates (`ics indicators`, `ics items`, `ics estimate`), with
  export to CSV, TSV, JSON, Parquet or DuckDB. New `ics_install_cli()` puts `ics`
  on the `PATH`. New `ics_indicators()` is the catalogue of indicators.

* New `ics_nutrient_intake()`: per capita intake per day of energy, protein,
  fat, carbohydrate and fibre by round and sector (or State), with
  `composition = "nss"` (the NSS nutrition charts) or `"ifct"` (Indian Food
  Composition Tables 2017, from the suggested 'thali' package). With the NSS
  charts it reproduces the published all-India intake of the 50th, 55th,
  61st, 66th and 68th rounds within 2% (the 50th and 68th exactly) and of
  HCES 2022-23 and 2023-24 within 1% for energy. New
  `ics_ifct_crosswalk()` returns the item -> IFCT crosswalk, the NSS charts
  (Reports 405, 471, 513, 540, 560) and the nutrient factors.
  `ics_published_nutrient_intake("hces")` gives Table 1 of the MoSPI press
  note of 2 July 2025.
  `food_group = TRUE` splits the intake by food group (where the energy and
  protein come from).

* `ics_consumption_by_state()` and `ics_query_item()` return per capita
  estimates: `value_per_capita` (and `qty_per_capita`, `pct_households` for
  items), the survey-weighted sum over households divided by the weighted
  persons of all households of the group, as in the NSS reports. They
  replace `mean_value` and `mean_qty`, which were weighted means per item
  record (not per person or household). Rice in the 68th round (Type 1) is
  5.97 kg per person rural and 4.48 kg urban; Report 555 gives 5.98 and 4.49.

* New `ics_food_intake()`: per capita weight of food eaten per day (g, as
  purchased and edible), by sector, State and food group, with the share of
  food spending that has no weight (cooked meals, items converted by value).
  The series for every round is in `data-raw/validation/food_series.out`.

* HCES 2022-23: the value of the Section 7 items (Level 6: packaged and
  served processed food, cooked meals, bread, baby food) was read from the
  source code column `b7pt1q5` (about 1) instead of `b7pt1q4`. Fixed in
  `harmonize_specs.csv` (re-run `ics_harmonize()`).

* 57th-62nd rounds: subtotal rows whose names begin with an item name
  ("sugar: s.t. (260-264)", "egg, fish & meat: s.t.", "pan", "tobacco",
  "intoxicants") were kept as items and double counted in food-group totals.
  `item_name_concordance.csv` now matches every "s.t." or "sub-total" name
  first; `ics_harmonize()` drops 865,037 more rows.

* State names are now looked up by round and state code. NSS used four
  alphabetical code lists before the 57th round, so `state_name` in
  `ics_consumption_by_state()`, `ics_consumption_by_food_group()`,
  `ics_query_item()`, `ics_consumption_by_nova()` and
  `ics_correlate_food_disease()` was wrong for the 38th-56th rounds (for
  example, code 2 was labelled Himachal Pradesh, but it is Andhra Pradesh in
  those rounds). HCES code 25 is now "Dadra & Nagar Haveli & Daman & Diu",
  not "Daman & Diu". `ics_state_concordance()` covers every round (it had
  HCES 2022-23 only).

* District names are now looked up by round, state code and district code.
  NSS renumbered districts between rounds (its own lists up to the 58th
  round, census 2001 numbers from the 57th and 59th, new lists for the 66th,
  68th and HCES), so one name list keyed by state and district gave wrong
  names. `ics_districts()` now covers all 21 datasets with districts (45th,
  51st-68th, HCES; it had no rows for the 64th-68th and no state names for
  the 57th and 60th-62nd) and names nearly every district code, with
  the list and page each name comes from in a new `source` column. The names
  come from the district lists in the survey documents, read with
  pdfexorcist (`data-raw/district_codes/`), and are checked against the NSS
  region of every district in the unit data
  (`data-raw/validation/validate_districts.R`). `ics_district_summary()` has
  a new `n_named` column.

* `ics_district_crosswalk()` now returns the HCES district list (695
  districts, from the HCES 2022-23 instructions). The old table lacked 25
  districts formed after 2011 and gave Dadra & Nagar Haveli the code 26.

* `ics_get_boundaries()` downloads from geo.bharatviz.org. The old
  bharatviz.org address now returns a web page, not GeoJSON.

* Validation: Report 527 (63rd round) Table 7U prints the urban Uttar
  Pradesh and Uttaranchal cereal rows under swapped labels.
  `published_estimates.csv` keeps the printed values, and
  `data-raw/validation/published_errata.csv` gives the correct state of
  each row; the validation scripts apply it. `validate_published.R` now
  leaves cereal substitutes out of cereals, as `validate_states.R` does. The
  60th round is compared with Schedule Type 1 households and the Type 1
  tables only.

* Initial CRAN submission.
