run <- function(...) .ics_cli_main(c(..., "--no-color"))
text <- function(expr) paste(capture.output(expr), collapse = "\n")

test_that("ics_install_cli() writes a launcher that runs the CLI and blocks -e injection", {
  expect_true(file.exists(ics_cli_path()))
  dir <- withr::local_tempdir()
  expect_message(path <- ics_install_cli(dir), "Installed")
  expect_error(ics_install_cli(dir), "overwrite")
  expect_no_error(suppressMessages(ics_install_cli(dir, overwrite = TRUE)))
  skip_on_cran()
  skip_on_os("windows")
  out <- system2(path, "help", stdout = TRUE, stderr = TRUE)
  expect_true(any(grepl("download", out)))
  inj <- suppressWarnings(
    system2(path, shQuote(c("-e", "cat('INJECTED')")), stdout = TRUE, stderr = TRUE)
  )
  expect_false(any(grepl("INJECTED", inj, fixed = TRUE)))
  expect_true(any(grepl("Unknown command", inj, fixed = TRUE)))
})

test_that("ics_install_cli() does not write to the home directory without consent", {
  skip_if(interactive())
  expect_error(ics_install_cli(), "No launcher directory")
})

test_that("ics_cli() returns the exit status", {
  expect_output(expect_equal(ics_cli(character(0)), 0L), "Usage: ics")
  expect_message(expect_equal(ics_cli("nope"), 1L), "Unknown command")
})

test_that("a wrong data directory never reads other data", {
  good <- withr::local_tempdir()
  file.create(file.path(good, "x.parquet"))
  withr::local_envvar(ICS_DATA_DIR = good)
  expect_equal(.ics_cli_resolve_data_dir(), normalizePath(good))
  expect_error(.ics_cli_resolve_data_dir(tempfile("no_data_")), "no Parquet files")
})

test_that("CLI discovery commands work without data", {
  expect_match(text(run("indicators")), "energy_kcal", fixed = TRUE)
  expect_match(text(run("indicators", "protien", "--fuzzy")), "protein_g", fixed = TRUE)
  expect_message(text(run("indicators", "protien")), "--fuzzy")
  expect_match(text(run("explain", "energy_kcal")), "ics_nutrient_intake", fixed = TRUE)
  expect_match(text(run("items", "milk", "--round", "HCES-2022-23")), "milk", fixed = TRUE)
  expect_match(text(run("items", "brinjl", "--fuzzy")), "brinjal", ignore.case = TRUE)
  expect_match(text(run("completion", "bash")), "HCES-2023-24", fixed = TRUE)
  expect_error(run("indicators", "--bogus"), "Unknown option")
  expect_error(run("build", "99th"), "Unknown round")
})

test_that("every indicator of the catalogue can be estimated", {
  con <- suppressMessages(ics_connect(ics_example_dir()))
  withr::defer(ics_disconnect(con))
  for (i in seq_len(nrow(.ICS_INDICATORS))) {
    ind <- .ICS_INDICATORS[i, ]
    for (by in strsplit(ind$by, ",")[[1]]) {
      res <- .ics_estimate(con, ind$name, "HCES-2022-23", by, item = if (ind$name == "item_quantity") "102" else "rice")
      expect_true(nrow(res) > 0 && is.numeric(res$value), label = paste(ind$name, by))
      expect_true(by == "round" || by %in% names(res), label = paste(ind$name, by))
    }
  }
})

test_that("CLI estimates agree with the R functions", {
  on_data <- function(...) run(..., "--data", ics_example_dir())
  csv <- withr::local_tempfile(fileext = ".csv")
  suppressMessages(on_data("estimate", "energy_kcal", "--round", "68th-T2", "--out", csv))
  con <- suppressMessages(ics_connect(ics_example_dir()))
  withr::defer(ics_disconnect(con))
  expect_equal(utils::read.csv(csv)$value, ics_nutrient_intake(con, "68th-T2")$kcal, tolerance = 1e-6)

  expect_match(text(on_data("estimate", "item_households", "--item", "rice")), "HCES-2022-23", fixed = TRUE)
  expect_match(text(on_data("estimate", "nova_share", "--by", "sector")), "Ultra-processed", fixed = TRUE)
  expect_error(on_data("estimate", "item_households"), "--item")
  expect_error(on_data("estimate", "energy_kcal", "--by", "round"), "available by")
  expect_match(text(suppressMessages(on_data("list"))), "68th-T2", fixed = TRUE)
})

test_that("CLI passes the rounds and directories to the pipeline", {
  seen <- list()
  local_mocked_bindings(
    ics_download = function(...) seen$download <<- list(...),
    ics_build = function(...) seen$build <<- list(...),
    ics_harmonize = function(...) seen$harmonize <<- list(...),
    ics_status = function(...) data.frame(round = ICS_ROUNDS$round, raw_files = 1, tables = 1)
  )
  suppressMessages(run("get", "68th-T1,68th-T2", "55th", "--raw", "/r", "--data", "/x", "--overwrite"))
  rounds <- c("68th-T1", "68th-T2", "55th")
  expect_equal(seen$download, list("/r", rounds, overwrite = TRUE))
  expect_equal(seen$build, list("/r", "/x", rounds))
  expect_equal(seen$harmonize, list("/x"))
  # no rounds: all rounds
  suppressMessages(run("build", "--raw", "/r", "--data", "/x"))
  expect_equal(seen$build, list("/r", "/x", NULL))
})

test_that("CLI options that cannot apply are errors", {
  on_data <- function(...) run(..., "--data", ics_example_dir())
  expect_error(on_data("estimate", "energy_kcal", "--by", "sector", "--state", "Kerala"), "needs estimates by state")
  expect_error(on_data("estimate", "nova_share", "--round", "68th-T2"), "No estimates|no ")
  # oil and oilseeds have different units
  expect_error(on_data("estimate", "item_quantity", "--item", "oil", "--round", "HCES-2022-23"), "matches")
  empty <- withr::local_tempdir()
  expect_error(suppressMessages(run("build", "68th-T1", "--raw", empty, "--data", empty)), "Not built")
})

test_that("a query accepts more than one round", {
  con <- suppressMessages(ics_connect(ics_example_dir()))
  withr::defer(ics_disconnect(con))
  res <- ics_query_item(con, "rice", round = c("68th-T2", "HCES-2022-23"))
  expect_setequal(res$nss_round, c("68th-T2", "HCES-2022-23"))
})

test_that("a table that cannot be read gives exit status 1, and the next build tries again", {
  skip_if_not_installed("jsonlite")
  raw <- withr::local_tempdir()
  data <- withr::local_tempdir()
  ds <- file.path(raw, .round_info("68th-T1")$idno)
  dir.create(ds)
  src <- withr::local_tempdir()
  make <- function(bad) {
    writeLines('[{"a":1}]', file.path(src, "good.json"))
    writeLines(bad, file.path(src, "bad.json"))
    unlink(file.path(ds, "x.zip"))
    withr::with_dir(src, utils::zip(file.path(ds, "x.zip"), c("good.json", "bad.json"), flags = "-q"))
  }
  skip_if(!nzchar(Sys.which("zip")))
  build <- function() suppressMessages(ics_cli(c("build", "68th-T1", "--raw", raw, "--data", data)))
  make("[{")
  expect_equal(build(), 1L)
  expect_equal(.built_tables(data, "68th-T1"), 1L)
  expect_equal(build(), 1L)
  make('[{"a":2}]')
  expect_equal(build(), 0L)
  expect_equal(.built_tables(data, "68th-T1"), 2L)
})

test_that("an item is literal text, and a failed download gives exit status 1", {
  on_data <- function(...) run(..., "--data", ics_example_dir())
  expect_error(on_data("estimate", "item_quantity", "--item", " oil ", "--round", "HCES-2022-23"), "matches")
  con <- suppressMessages(ics_connect(ics_example_dir()))
  withr::defer(ics_disconnect(con))
  expect_warning(expect_equal(nrow(ics_query_item(con, "r%e")), 0L), "No records")
  local_mocked_bindings(ics_download = function(...) cli::cli_warn("Download failed", class = "ics_download_failed"))
  expect_equal(suppressMessages(ics_cli(c("download", "68th-T1", "--raw", tempdir()))), 1L)
})
