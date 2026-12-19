panel_path <- here::here("analysis", "panel-dictionary-2017-2023")
source(file.path(panel_path, "panel.R"))

testthat::test_that("2023 zone mapping aggregates children and rejects unmatched IDs", {
  lookup <- c("11" = 1L, "12" = 1L, "13" = 2L)
  testthat::expect_equal(map_zones(c(11, 12, 13), lookup), c(1L, 1L, 2L))
  testthat::expect_error(map_zones(c(11, 99), lookup), "zone IDs")
})

testthat::test_that("panel distinguishes absent coverage, observed zero, and unknown code", {
  records <- data.frame(
    code_zone_2017 = c(1, 1, 2),
    weight = c(8, 2, 10),
    category = c("age_00_03", NA, "age_04_06")
  )
  grid <- data.frame(
    code_zone_2017 = 1:4,
    resident_coverage = c(
      "all_observed",
      "partly_observed",
      "all_missing",
      "all_observed"
    )
  )
  out <- distribution(records, grid, "age_band", "resident_age", "residence")
  rows <- out[out$category %in% c("age_00_03", "age_04_06"), ]
  testthat::expect_equal(
    rows$estimate[rows$category == "age_00_03"],
    c(8, 0, NA, 0)
  )
  testthat::expect_equal(
    rows$estimate[rows$category == "age_04_06"],
    c(0, 10, NA, 0)
  )
  testthat::expect_equal(
    rows$denominator[rows$category == "age_00_03"],
    c(8, 10, NA, 0)
  )
  testthat::expect_equal(
    rows$unclassified_weight[rows$category == "age_00_03"],
    c(2, 0, NA, 0)
  )
  testthat::expect_equal(
    rows$share[rows$category == "age_00_03"],
    c(1, 0, NA, NA)
  )
  testthat::expect_identical(
    rows$n[rows$category == "age_00_03"],
    c(1L, 0L, NA, 0L)
  )
  testthat::expect_identical(
    rows$n[rows$category == "age_04_06"],
    c(0L, 1L, NA, 0L)
  )
  testthat::expect_equal(sum(rows$estimate, na.rm = TRUE), 18)
})

testthat::test_that("trip zeros and residence coverage are independent", {
  empty <- data.frame(
    code_zone_2017 = integer(),
    weight = numeric(),
    category = character()
  )
  grid <- data.frame(code_zone_2017 = 1L, resident_coverage = "all_missing")
  out <- distribution(
    empty,
    grid,
    "mode_group",
    "trip_mode_group",
    "destination"
  )
  testthat::expect_true(all(out$estimate == 0))
  testthat::expect_true(all(out$n == 0L))
  testthat::expect_true(all(is.na(out$resident_coverage)))
  testthat::expect_true(all(is.na(out$share)))
})

source(file.path(panel_path, "benchmarks.R"))

testthat::test_that("trip category blanks require an independent zero margin", {
  table <- data.frame(
    zone = c("11", "12", "Total RMSP"),
    count = c(NA, "20", "20")
  )
  lookup <- c("11" = 1L, "12" = 2L)
  eligible <- read_category_table(table, lookup, 2L, "bus", 11L)
  testthat::expect_equal(eligible$published, c(0, 20, 20))
  testthat::expect_identical(
    eligible$published_blank_as_zero,
    c(TRUE, FALSE, FALSE)
  )
  testthat::expect_error(
    read_category_table(table, lookup, 2L, "bus", integer()),
    "without a confirmed zero"
  )
})

testthat::test_that("a published difference passes only when it equals the known gap", {
  expected <- data.frame(
    code_zone_2017 = c(1L, 1L, 2L, 2L, NA, NA),
    category = rep(c("low", "high"), 3),
    published = c(10, 20, 10, 20, 20, 40)
  )
  results <- data.frame(
    code_zone_2017 = c(1L, 1L, 2L, 2L, NA, NA),
    category = rep(c("low", "high"), 3),
    observed = c(13, 17, 15, 15, 28, 32)
  )
  gap <- data.frame(code_zone_2017 = 1:2, gap = c(3, 3))
  strict <- cell_check(expected, results, "Tab5", "income", "residence")
  testthat::expect_true(all(strict$status == "fail"))
  known <- cell_check(
    expected,
    results,
    "Tab5",
    "income",
    "residence",
    known_gap = gap
  )
  testthat::expect_identical(
    known$status,
    rep(c("source_difference", "fail", "source_difference"), each = 2)
  )
})
