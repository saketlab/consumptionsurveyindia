test_that("item catalogue loads correctly", {
  cat <- ics_item_catalogue()
  expect_s3_class(cat, "tbl_df")
  expect_true(nrow(cat) > 150)
  expect_named(cat, c("item_code", "item_name", "category", "section", "recall_days"))
})

test_that("item catalogue has correct item assignments", {
  cat <- ics_item_catalogue()
  # Rice (code 102) is Cereals
  rice <- cat[cat$item_code == "102", ]
  expect_equal(rice$category, "Cereals")
  expect_equal(rice$recall_days, 30L)

  # Paneer (code 003) is Milk, NOT Cereals
  paneer <- cat[cat$item_code == "003", ]
  expect_equal(paneer$category, "Milk & Milk Products")

  # Chicken (code 196) is Egg Fish & Meat
  chicken <- cat[cat$item_code == "196", ]
  expect_equal(chicken$category, "Egg, Fish & Meat")
})

test_that("food groups summary works", {
  groups <- ics_food_groups()
  expect_s3_class(groups, "tbl_df")
  expect_true("Cereals" %in% groups$category)
  expect_true("Milk & Milk Products" %in% groups$category)
  expect_true(all(groups$recall_days %in% c(7L, 30L)))
})

test_that("subtotal codes are correct", {
  codes <- ics_subtotal_codes()
  expect_true("129" %in% codes) # Cereals subtotal
  expect_true("299" %in% codes) # Packaged food subtotal
  expect_false("102" %in% codes) # Rice is not a subtotal
})

test_that("classify_items works", {
  result <- ics_classify_items(c("102", "003", "170"))
  expect_equal(nrow(result), 3)
  expect_equal(result$category[1], "Cereals") # 102 = Rice
  expect_equal(result$category[2], "Milk & Milk Products") # 003 = Paneer
})

test_that("map_food_groups adds correct columns and excludes subtotals", {
  df <- data.frame(item_code = c("102", "003", "129", "999"))
  result <- ics_map_food_groups(df)
  expect_true("food_group" %in% names(result))
  expect_true("recall_days" %in% names(result))
  # Subtotal 129 should be excluded by default
  expect_false("129" %in% result$item_code)
  # Unknown code 999 should have NA food_group
  expect_true(is.na(result$food_group[result$item_code == "999"]))
})

test_that("map_food_groups keeps subtotals when asked", {
  df <- data.frame(item_code = c("102", "129"))
  result <- ics_map_food_groups(df, exclude_subtotals = FALSE)
  expect_true("129" %in% result$item_code)
  expect_true(result$is_subtotal[result$item_code == "129"])
})

test_that("normalize_monthly adjusts 7-day recall correctly", {
  # 7-day item: 100 Rs/week -> 100 * 30/7 = 428.57 Rs/month
  expect_equal(ics_normalize_monthly(100, 7L), 100 * 30 / 7)
  # 30-day item: unchanged
  expect_equal(ics_normalize_monthly(100, 30L), 100)
})

test_that("state concordance loads", {
  conc <- ics_state_concordance()
  expect_s3_class(conc, "tbl_df")
  expect_true(nrow(conc) > 0)
})
