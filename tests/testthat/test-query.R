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

test_that("state names follow each round's codes", {
  st <- ics_consumption_by_state(con, min_obs = 1)
  conc <- ics_state_concordance()
  expect_false(anyNA(st$state_name))
  expect_true(all(paste(st$nss_round, st$state_name) %in% paste(conc$round, conc$state_name)))
  # The sample's HCES Telangana and merged Dadra & Nagar Haveli and Daman & Diu
  hces <- st$state_name[st$nss_round == "HCES-2022-23"]
  expect_true("Telangana" %in% hces)
  expect_false("Daman & Diu" %in% hces)
  expect_false("ics_state_codes" %in% ics_tables(con))
})

test_that("state codes are named per round, not with one map", {
  tmp <- DBI::dbConnect(duckdb::duckdb(shared_home = FALSE))
  withr::defer(DBI::dbDisconnect(tmp, shutdown = TRUE))
  DBI::dbWriteTable(tmp, "consumption", data.frame(
    nss_round = c("50th", "68th-T2"), round_year = c(1994L, 2012L), era = "pre2022",
    state = 2L, sector = 1L, item_name = "rice", food_group = "Cereals",
    value = c(10, 20), quantity = 1, weight = 1, hhid = c("a", "b"), hh_size = 1L
  ))
  st <- ics_consumption_by_state(tmp, min_obs = 1)
  expect_equal(st$state_name[st$nss_round == "50th"], "Andhra Pradesh")
  expect_equal(st$state_name[st$nss_round == "68th-T2"], "Himachal Pradesh")
  fg <- ics_consumption_by_food_group(tmp, by = "state")
  expect_setequal(fg$state_name, c("Andhra Pradesh", "Himachal Pradesh"))
  it <- ics_query_item(tmp, "rice", by = "state")
  expect_setequal(it$state_name, c("Andhra Pradesh", "Himachal Pradesh"))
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

test_that("per capita estimates divide by the weighted persons of all households", {
  con <- ics_connect(ics_example_dir())
  on.exit(ics_disconnect(con))
  hh <- DBI::dbGetQuery(con, "
    SELECT hhid, ANY_VALUE(weight) w, ANY_VALUE(hh_size) s,
           SUM(CASE WHEN item_code = '102' THEN value END) v
    FROM consumption WHERE nss_round = '68th-T2' AND weight > 0 AND hh_size > 0
    GROUP BY hhid")
  it <- ics_query_item(con, "102", round = "68th-T2")
  expect_equal(it$value_per_capita, sum(hh$v * hh$w, na.rm = TRUE) / sum(hh$s * hh$w))
  expect_equal(it$pct_households, 100 * sum(hh$w[!is.na(hh$v)]) / sum(hh$w))
})
