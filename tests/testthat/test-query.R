con <- ics_connect(ics_example_dir())
withr::defer(ics_disconnect(con), teardown_env())

test_that("available data covers both eras in the sample", {
  av <- ics_available_data(con)
  expect_setequal(av$era, c("pre2022", "post2022"))
  expect_true(all(av$n_records > 0))
})

test_that("available items joins the catalogue", {
  items <- ics_available_items(con, food_group = "Cereals")
  expect_gt(nrow(items), 0)
  expect_true(all(items$food_group == "Cereals"))
})

test_that("food group shares sum to one within each round", {
  shares <- ics_expenditure_shares(con)
  totals <- tapply(shares$spending_share, shares$nss_round, sum)
  expect_equal(as.vector(totals), rep(1, length(totals)))
})

test_that("round and era filters are applied", {
  st <- ics_consumption_by_state(con, round = "HCES-2022-23", min_obs = 1)
  expect_equal(unique(st$nss_round), "HCES-2022-23")
  by_sector <- ics_consumption_by_food_group(con, by = "sector", era = "pre2022")
  expect_equal(unique(by_sector$nss_round), "68th-T2")
  expect_setequal(by_sector$sector_label, c("Rural", "Urban"))
})

test_that("item query accepts names and codes", {
  expect_gt(nrow(ics_query_item(con, "rice")), 0)
  expect_gt(nrow(ics_query_item(con, "102")), 0)
})

test_that("NOVA shares are computed", {
  nova <- ics_consumption_by_nova(con)
  expect_true(all(nova$nova_group %in% 1:4))
})

test_that("closed connections are rejected", {
  tmp <- ics_connect(ics_example_dir())
  ics_disconnect(tmp)
  expect_error(ics_tables(tmp), "Invalid or closed connection")
})
