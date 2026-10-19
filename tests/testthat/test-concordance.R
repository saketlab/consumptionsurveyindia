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

test_that("item codes are read per round", {
  items <- ics_item_codes()
  name <- function(r, code) items$item_name[items$round == r & items$item_code == code]
  expect_match(name("56th", "190"), "potato")
  expect_match(name("66th-T1", "190"), "vanaspati")
  expect_match(name("68th-T1", "190"), "egg")
  expect_equal(items$unit[items$round == "68th-T1" & items$item_code == "190"], "no.")
  expect_false("189" %in% ics_subtotal_codes("66th-T1")) # salt
  expect_true("189" %in% ics_subtotal_codes("68th-T1")) # edible oil sub-total
  expect_false(anyDuplicated(items[c("round", "item_code")]) > 0)

  df <- data.frame(nss_round = c("56th", "HCES-2022-23"), item_code = "190")
  expect_equal(ics_map_food_groups(df)$food_group, c("Vegetables", "Egg, Fish & Meat"))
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

test_that("state concordance covers every round with one name per code", {
  conc <- ics_state_concordance()
  expect_setequal(unique(conc$round), ics_rounds()$round)
  expect_equal(anyDuplicated(conc[c("round", "original_code")]), 0L)
  expect_false(anyNA(conc$state_name))
  # harmonized codes are census codes, named as in ICS_STATE_CODES
  other <- conc$state_name != "Goa, Daman & Diu"
  expect_equal(conc$state_name[other], unname(ICS_STATE_CODES[as.character(conc$harmonized_code[other])]))
})

test_that("state codes are read with the round's scheme", {
  name <- function(round, code) {
    conc <- ics_state_concordance(round)
    conc$state_name[conc$original_code == code]
  }
  # Code 2 is Andhra Pradesh in the 38th-56th rounds, Himachal Pradesh later
  expect_equal(name("38th", 2), "Andhra Pradesh")
  expect_equal(name("50th", 2), "Andhra Pradesh")
  expect_equal(name("68th-T2", 2), "Himachal Pradesh")
  expect_equal(name("HCES-2022-23", 2), "Himachal Pradesh")
  # The four pre-census schemes
  expect_equal(name("43rd", 7), "Himachal Pradesh")
  expect_equal(name("43rd", 29), "Goa, Daman & Diu")
  expect_equal(name("46th", 33), "Daman & Diu")
  expect_equal(name("50th", 3), "Arunachal Pradesh")
  expect_equal(name("50th", 25), "Uttar Pradesh")
  expect_equal(name("56th", 34), "Jharkhand")
  expect_equal(name("56th", 35), "Chhattisgarh")
  expect_equal(name("56th", 36), "Uttarakhand")
  # New states and the merged UT
  expect_length(name("55th", 34), 0)
  expect_length(name("68th-T2", 36), 0)
  expect_equal(name("HCES-2023-24", 36), "Telangana")
  expect_equal(name("HCES-2022-23", 25), "Dadra & Nagar Haveli & Daman & Diu")
  expect_equal(name("68th-T2", 25), "Daman & Diu")
})

test_that("district names are looked up by round", {
  d <- ics_districts()
  expect_setequal(unique(d$round), c(
    "45th", "51st", "52nd", "53rd", "54th", "55th", "56th", "57th", "58th",
    "59th", "60th", "61st", "62nd", "63rd", "64th", "66th-T1", "66th-T2",
    "68th-T1", "68th-T2", "HCES-2022-23", "HCES-2023-24"
  ))
  expect_false(anyNA(d$state_name))
  expect_false(anyDuplicated(d[, c("round", "state", "district")]) > 0)
  # nearly every code has a name; the rest are codes missing from the lists
  expect_gt(mean(!is.na(d$district_name)), 0.995)
  name <- function(round, state, district) {
    x <- d[d$round == round & d$state_name == state & d$district == district, ]
    x$district_name
  }
  # old district numbers to the 56th (and 58th), census 2001 from the 57th
  expect_equal(name("55th", "Andhra Pradesh", 1), "Srikakulam")
  expect_equal(name("58th", "Andhra Pradesh", 1), "Srikakulam")
  expect_equal(name("57th", "Andhra Pradesh", 1), "Adilabad")
  expect_equal(name("61st", "Andhra Pradesh", 11), "Srikakulam")
  expect_equal(name("HCES-2022-23", "Jammu & Kashmir", 1), "Kupwara")
  expect_equal(name("HCES-2023-24", "Telangana", 22), "Hyderabad")
  expect_equal(name("68th-T1", "West Bengal", 17), "Kolkata")
  expect_equal(name("64th", "West Bengal", 17), "Kolkata")
  # the 56th round codes Jharkhand districts like Bihar's
  expect_equal(name("56th", "Jharkhand", 38), "Ranchi")
  expect_identical(ics_districts("61st"), d[d$round == "61st", ], ignore_attr = TRUE)
  expect_error(ics_districts("99th"), "Unknown round")
  s <- ics_district_summary()
  expect_true(all(s$n_named <= s$n_districts))
})
