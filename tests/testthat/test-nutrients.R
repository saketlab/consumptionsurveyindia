test_that("the crosswalk covers every food item of every round", {
  xw <- ics_ifct_crosswalk()
  expect_s3_class(xw, "tbl_df")
  expect_true(all(xw$rule %in% c("ifct", "nss_chart", "value", "zero", "excluded")))
  items <- ics_item_codes()
  items <- items[!items$is_subtotal, ]
  expect_setequal(paste(xw$round, xw$item_code), paste(items$round, items$item_code))
  ifct <- xw[xw$rule == "ifct", ]
  expect_true(all(grepl("^([A-S][0-9]{3}:[0-9.]+;?)+$", ifct$ifct_codes)))
  expect_true(all(ifct$grams_per_unit > 0 & ifct$edible_fraction > 0 & ifct$edible_fraction <= 1))
  qty <- xw[xw$rule %in% c("ifct", "nss_chart"), ]
  expect_true(all(qty$unit %in% c("kg", "g", "litre", "no.", "glass")))
})

test_that("the NSS charts are complete and corrected", {
  ch <- ics_ifct_crosswalk("chart")
  expect_equal(nrow(ch), 802)
  expect_setequal(unique(ch$report_no), c("405", "471", "513", "540", "560"))
  expect_true(all(ch$min_engines >= 4))
  rice <- ch[ch$item_code == "101" & ch$report_no == "560", ]
  expect_equal(c(rice$kcal, rice$protein_g, rice$fat_g), c(3460, 75, 5))
  barley <- ch[ch$item_code == "118" & ch$report_no == "471", ]
  expect_equal(barley$protein_printed, "1151")
  expect_equal(barley$protein_g, 115)
  chilli <- ch[ch$item_code == "216" & ch$report_no == "513", ]
  expect_equal(c(chilli$protein_g, chilli$protein_g_tab), c(29, 290))
  re <- ch[ch$unit == "Re" & ch$report_no != "471" & ch$report_no != "405", ]
  expect_true(all(re$sector %in% c("rural", "urban")))
})

test_that("nutrient factors have one row per round, item, sector and composition", {
  f <- ics_ifct_crosswalk("factors")
  expect_true(all(f$composition %in% c("nss", "ifct")))
  expect_true(all(f$basis %in% c("quantity", "value", "none")))
  expect_false(anyDuplicated(f[c("round", "item_code", "sector", "composition")]) > 0)
  oil <- f[f$round == "68th-T1" & f$item_code == "181" & f$composition == "nss", ]
  expect_equal(unique(oil$kcal), 9000) # per kg: 68th quantities and the chart are in kg
  expect_equal(unique(oil$fat_g), 1000)
})

test_that("ics_nutrient_intake returns per capita intake by sector", {
  con <- ics_connect(ics_example_dir())
  on.exit(ics_disconnect(con))
  x <- ics_nutrient_intake(con, "68th-T2")
  expect_s3_class(x, "tbl_df")
  expect_equal(x$sector, c("rural", "urban"))
  expect_true(all(x$kcal > 0 & x$protein_g > 0 & x$fat_g > 0 & x$carb_g > 0))
  expect_true(all(is.na(x$fibre_g)))
  # Atwater shares of protein, fat and carbohydrate (chart carbohydrate is the remainder)
  expect_true(all(abs(x$pct_energy_protein + x$pct_energy_fat + x$pct_energy_carb - 100) < 10))
  s <- ics_nutrient_intake(con, "HCES-2022-23", by = "state")
  expect_true(all(c("state", "state_name") %in% names(s)))
  expect_error(ics_nutrient_intake(con, "99th"), "Unknown round")
})

test_that("composition = 'ifct' uses IFCT 2017 from thali", {
  skip_if_not_installed("thali")
  con <- ics_connect(ics_example_dir())
  on.exit(ics_disconnect(con))
  x <- ics_nutrient_intake(con, "68th-T2", composition = "ifct")
  expect_true(all(x$fibre_g > 0 & x$pct_kcal_ifct > 0 & x$pct_kcal_ifct < 100))
  f <- consumptionsurveyindia:::.ifct_factors("68th-T1")
  rice <- f[f$item_code == "101" & f$sector == "rural", ]
  p <- as.data.frame(consumptionsurveyindia:::.thali("thali_proximate"))
  kcal <- p[["Energy_ENERC(KJ)"]][p[["Food code"]] %in% c("A014", "A015")] / 4.184
  expect_equal(rice$kcal, 1000 * mean(kcal) / 100) # per kg, edible fraction 1
})

test_that("published HCES intake is available", {
  h <- ics_published_nutrient_intake("hces")
  expect_equal(nrow(h), 24)
  expect_equal(h$value[h$nss_round == "HCES-2022-23" & h$sector == "rural" &
    h$per == "per_capita" & h$nutrient == "kcal"], 2233)
})

test_that("food_group = TRUE splits intake into groups that add up to the total", {
  con <- ics_connect(ics_example_dir())
  on.exit(ics_disconnect(con))
  tot <- ics_nutrient_intake(con, "68th-T2")
  grp <- ics_nutrient_intake(con, "68th-T2", food_group = TRUE)
  expect_true("food_group" %in% names(grp))
  sums <- tapply(grp$kcal, grp$sector, sum)
  expect_equal(as.vector(sums[tot$sector]), tot$kcal, tolerance = 1e-8)
  expect_equal(as.vector(tapply(grp$pct_kcal, grp$sector, sum)), c(100, 100))
})

test_that("ics_food_intake gives grams per capita per day", {
  con <- ics_connect(ics_example_dir())
  on.exit(ics_disconnect(con))
  f <- ics_food_intake(con, "68th-T2")
  expect_equal(f$sector, c("rural", "urban"))
  expect_true(all(f$grams > 0 & f$grams_edible <= f$grams))
  expect_true(all(f$pct_value_unweighed >= 0 & f$pct_value_unweighed <= 100))
  g <- ics_food_intake(con, "68th-T2", food_group = TRUE)
  expect_equal(as.vector(tapply(g$grams, g$sector, sum)[f$sector]), f$grams, tolerance = 1e-8)
  expect_false(any(g$food_group %in% ICS_NON_FOOD_GROUPS))
  # items converted by value (biscuits, snacks) carry no weight
  xw <- ics_ifct_crosswalk()
  expect_true(all(c("value", "ifct", "nss_chart") %in% xw$rule))
  s <- ics_food_intake(con, "HCES-2022-23", by = "state")
  expect_true(all(c("state", "state_name") %in% names(s)))
})

test_that("ics_item_nutrient_profile returns multi-table thali profiles and handles non-IFCT rules", {
  skip_if_not_installed("thali")

  # IFCT blend item (rice = A015:0.5;A014:0.5) across multiple tables
  p100 <- ics_item_nutrient_profile(
    round = "HCES-2023-24", food_key = "rice",
    tables = c("proximate", "minerals", "amino_acids"), per = "100g", se = TRUE
  )
  expect_s3_class(p100, "tbl_df")
  expect_true(all(c("proximate", "minerals", "amino_acids") %in% p100$table))
  expect_true("se" %in% names(p100))
  expect_true(all(p100$source == "IFCT 2017"))

  # per = "unit" scales per-100g tables by grams_per_unit * edible_fraction / 100
  # but keeps amino_acids in g per 100 g protein
  punit <- ics_item_nutrient_profile(
    round = "HCES-2023-24", food_key = "rice",
    tables = c("proximate", "amino_acids"), per = "unit"
  )
  rice_100 <- p100[p100$item_code == punit$item_code[[1L]], ]
  rice_u <- punit[punit$item_code == punit$item_code[[1L]], ]
  # rice unit is kg (1000 g, edible_fraction 1 -> x10)
  expect_equal(
    rice_u$value[rice_u$nutrient == "Protein_PROTCNT(g)"],
    rice_100$value[rice_100$nutrient == "Protein_PROTCNT(g)"] * 10,
    tolerance = 1e-8
  )
  expect_equal(
    rice_u$value[rice_u$nutrient == "Lysine_LYS(g)"],
    rice_100$value[rice_100$nutrient == "Lysine_LYS(g)"],
    tolerance = 1e-8
  )

  # Edible oil / ghee gets both NSS chart macros and IFCT edible_oils fatty acids
  oil_p <- ics_item_nutrient_profile(
    round = "HCES-2023-24", food_key = "ghee",
    tables = c("proximate", "edible_oils"), per = "100g"
  )
  expect_true(all(c("NSS chart", "IFCT 2017 (edible oils)") %in% oil_p$source))
  expect_true("Total_SFA(%)" %in% oil_p$nutrient)

  # Readable item name search works directly
  by_word <- ics_item_nutrient_profile("mustard oil",
    round = "HCES-2023-24",
    tables = c("proximate", "edible_oils")
  )
  expect_true(all(c("NSS chart", "IFCT 2017 (edible oils)") %in% by_word$source))

  # Value-only and zero items handled cleanly
  v_p <- ics_item_nutrient_profile(round = "HCES-2023-24", food_key = c("biscuits", "salt"))
  expect_true("NSS value (per rupee)" %in% v_p$source)
  expect_true("zero" %in% v_p$source)
  expect_true(all(is.na(v_p$value[v_p$rule == "value"])))
  expect_true(all(v_p$value[v_p$rule == "zero"] == 0))
})

test_that("the IFCT functions give a clear error without thali", {
  skip_if(requireNamespace("thali", quietly = TRUE), "thali is installed")
  con <- ics_connect(ics_example_dir())
  on.exit(ics_disconnect(con))
  expect_error(ics_nutrient_intake(con, "68th-T2", composition = "ifct"), "thali")
  expect_error(ics_item_nutrient_profile("rice"), "thali")
})
