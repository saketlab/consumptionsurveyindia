test_that("published nutrient intake has the expected shape", {
  x <- ics_published_nutrient_intake()
  expect_s3_class(x, "tbl_df")
  expect_true(all(c(
    "report_no", "nss_round", "survey_year", "geography", "state_code",
    "sector", "mpce_class", "food_group", "nutrient", "value", "unit", "page"
  ) %in% names(x)))
  expect_setequal(unique(x$report_no), c("405", "471", "513", "540", "560"))
  expect_true(all(x$sector %in% c("rural", "urban")))
  expect_true(all(x$verification == "page_image" |
    grepl("^engines:[345]/5$", x$verification)))
})

test_that("printed all-India values come back unchanged", {
  x <- ics_published_nutrient_intake()
  pick <- function(rep, tab, sec, nut) {
    v <- x$value[x$report_no == rep & x$source_table == tab & x$sector == sec &
      x$nutrient == nut & x$level == "all_india" & x$per == "per_capita" &
      (is.na(x$mpce_class) | grepl("^all", x$mpce_class, ignore.case = TRUE))]
    unique(v)
  }
  expect_equal(pick("405", "Statement 2", "rural", "kcal"), 2153)
  expect_equal(pick("471", "Statement 2", "urban", "protein_g"), 58.5)
  expect_equal(pick("560", "Statement 3S", "rural", "kcal"), 2233)
  expect_equal(pick("540", "Statement 3A", "urban", "fat_g"), 47.9)
})

test_that("food-group shares are percentages", {
  x <- ics_published_nutrient_intake()
  s <- x[x$unit == "%" & !is.na(x$value), ]
  expect_true(all(s$value >= 0 & s$value <= 100))
})

test_that("derived summary follows the Atwater 4/4/9 arithmetic", {
  d <- ics_published_nutrient_intake("derived")
  expect_true(all(c("kcal", "protein_g", "fat_g", "carbohydrate_g") %in% names(d)))
  carb <- (d$kcal - 4 * d$protein_g - 9 * d$fat_g) / 4
  expect_equal(d$carbohydrate_g, round(carb, 1))
  expect_equal(d$pct_energy_protein + d$pct_energy_fat + d$pct_energy_carb,
    rep(100, nrow(d)),
    tolerance = 1e-6
  )
})
