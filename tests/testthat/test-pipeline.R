test_that("registry has one row per MOSPI dataset", {
  r <- ics_rounds()
  expect_equal(nrow(r), 28)
  expect_false(anyDuplicated(r$idno) > 0)
  expect_setequal(r$era[startsWith(r$round, "HCES")], "post2022")
})

test_that("every harmonize spec names a registered round", {
  expect_true(all(.read_concordance("harmonize_specs.csv")$round %in% ics_rounds()$round))
})

test_that("CLI parses rounds and directories", {
  o <- .parse_cli(c("build", "68th-T1,68th-T2", "55th", "--data", "/x"))
  expect_equal(o$command, "build")
  expect_equal(o$rounds, c("68th-T1", "68th-T2", "55th"))
  expect_equal(o$data, "/x")
  expect_error(ics_cli(c("build", "99th")), "Unknown round")
  expect_error(.parse_cli(c("build", "--bogus")), "Unknown option")
})

test_that("extraction maps codes, state names and weights", {
  specs <- .read_concordance("harmonize_specs.csv")
  df <- data.frame(
    B5_q1 = c("rice - other sources", "cereal: s.t.", NA),
    B5_q3 = 1:3, B5_q4 = c(10, 20, 30),
    State = c("Kerala", "Orissa", "Kerala"), Sector = c("1", "2", "1"),
    District = 1:3, HHID = c("a", "b", "c"), Wgt_Combined = 100
  )
  out <- .extract_consumption(
    df, as.list(specs[specs$round == "57th", ]), "f.parquet",
    .read_concordance("item_name_concordance.csv")
  )
  expect_equal(out$state, 32L)
  expect_equal(out$food_group, "Cereals")
  expect_equal(out$weight, 100)

  df2 <- data.frame(
    Item_Code = c(61, NA), State_code = 27, Sector = 2,
    District = 5, HHID = "h", Combined_Multiplier = 250,
    Total_Consumption_Quantity = 1, Total_Consumption_Value = 9
  )
  out2 <- .extract_consumption(
    df2, as.list(specs[specs$round == "68th-T2", ]), "f",
    .read_concordance("item_name_concordance.csv")
  )
  expect_equal(out2$item_code, "061")
  expect_equal(out2$weight, 250)
  expect_equal(out2$district, 5L)

  # 68th grams become kg, eggs (190) are counted, the cereal subtotal (129) goes
  df3 <- transform(df2[c(1, 1, 1), ], Item_Code = c(101, 190, 129), Total_Consumption_Quantity = c(16000, 12, 16000))
  out3 <- .extract_consumption(
    df3, as.list(specs[specs$round == "68th-T1", ]), "f",
    .read_concordance("item_name_concordance.csv")
  )
  expect_equal(out3$item_code, c("101", "190"))
  expect_equal(out3$quantity, c(16, 12))
  expect_equal(out3$food_group, c("Cereals", "Egg, Fish & Meat"))
  expect_match(out3$item_name[2], "egg")
})

test_that("text sectors, composite keys and household joins are mapped", {
  expect_equal(.sector_codes(c("Rural", " urban", "2", NA)), c(1L, 2L, 2L, NA))
  expect_equal(.state_codes(c("Tamilnadu", "Andaman & Nicobar Is.", "Gujrat"), TRUE), c(33L, 35L, 24L))

  df <- data.frame(a = c("1", "1"), b = c("01", "02"))
  expect_equal(.hhid(df, "a+b"), c("1_1", "1_2"))
  expect_equal(.hhid(data.frame(a = 1L, b = 1), "a+b"), .hhid(data.frame(a = "01", b = "1"), "a+b"))
  expect_equal(.hhid(df, "a"), c("1", "1"))
  expect_true(all(is.na(.hhid(df, "zz"))))
  expect_equal(.spec_cols(list(hhid_col = "a+b", value_col = "v", weight_divisor = 1)), c("a", "b", "v"))

  dir <- withr::local_tempdir()
  arrow::write_parquet(
    data.frame(HHID = c("h1", "h2"), State = c(3L, 9L)),
    file.path(dir, "45th_Blocks_1_3_x.parquet")
  )
  spec <- list(round = "45th", hhid_col = "HHID", hh_table = "Blocks_1_3")
  items <- data.frame(HHID = c("h2", "h1", "h2"), B5_q1 = 1:3)
  out <- .join_household(items, spec, dir, list.files(dir), c("HHID", "B5_q1", "State"))
  expect_equal(out$State, c(9L, 3L, 9L))

  arrow::write_parquet(data.frame(HH_ID = c("a", "a", "b")), file.path(dir, "64th_Demographic.parquet"))
  spec <- list(round = "64th", hh_table = "Demographic", hhid_col = "HH_ID", hh_size_col = "count")
  out <- .join_household(data.frame(HH_ID = c("b", "a")), spec, dir, list.files(dir), c("HH_ID", "count"))
  expect_equal(out$count, c(1L, 2L))
  expect_equal(.recall_days(c("181", "330", "101"), "180-329"), c(7L, 30L, 30L))
  expect_equal(.recall_days(c("200", "101", "999"), "catalogue"), c(7L, 30L, 30L))
  expect_equal(.recall_days(c("1", "2", "3"), "SubSample=2", data.frame(SubSample = c(1, 2, NA))), c(30L, 7L, 30L))
})

test_that("build detects formats from archive contents, not names", {
  skip_if_not_installed("readr")
  ds_dir <- withr::local_tempdir()
  data_dir <- withr::local_tempdir()
  src <- withr::local_tempdir()
  write.csv(data.frame(x = 1:3), file.path(src, "Block 5.csv"), row.names = FALSE)
  writeLines("doc", file.path(src, "readme.pdf"))
  withr::with_dir(src, utils::zip(file.path(ds_dir, "CSV_data_NSSO_47.zip"),
    c("Block 5.csv", "readme.pdf"),
    flags = "-q"
  ))

  n <- suppressMessages(.build_round(.round_info("47th"), ds_dir, data_dir, "zstd"))
  expect_equal(n, 1L)
  out <- arrow::read_parquet(file.path(data_dir, "47th_Block_5.parquet"))
  expect_equal(names(out), "x")
  expect_equal(out$x, 1:3)
})

test_that("item name concordance is clean text", {
  conc <- .read_concordance("item_name_concordance.csv")
  expect_false(anyNA(as.logical(conc$is_subtotal)))
  expect_false(any(grepl("[^ -~]", c(conc$item_name_pattern, conc$food_group))))
})
