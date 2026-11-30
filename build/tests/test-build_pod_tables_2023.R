# Tests for the OD2023 site-table reader. Run from the repo root:
#   Rscript -e 'testthat::test_dir("build/tests")'

`%||%` <- rlang::`%||%`
source(here::here("build", "build_pod_tables_2023.R"))

test_that("'-' becomes NA and numbers parse", {
  expect_equal(
    parse_pod_number(c("1.5", "-", " 2 ", NA), "households", "Tab1"),
    c(1.5, NA, 2, NA)
  )
  expect_equal(parse_pod_number(c(1, 2), "households", "Tab1"), c(1, 2))
})

test_that("any other non-numeric cell aborts and names the cell", {
  expect_error(
    parse_pod_number(c("1", "n/a", "-"), "households", "Tab1"),
    "Tab1.*households.*n/a"
  )
})

test_that("the table cleaner applies the rules to value columns only", {
  raw <- tibble::tibble(
    zone_id = c("1", "2", "Total RMSP"),
    zone_name = c("Sé", "Parque", NA),
    households = c("10", "-", "10")
  )
  clean <- suppressWarnings(pod_clean_table_basic(raw, "Tab1"))
  expect_equal(clean$zone_id, c(1, 2))
  expect_equal(clean$zone_name, c("Sé", "Parque"))
  expect_equal(clean$households, c(10, NA))

  raw$households[2] <- "x"
  expect_error(
    suppressWarnings(pod_clean_table_basic(raw, "Tab1")),
    "non-numeric"
  )
})
