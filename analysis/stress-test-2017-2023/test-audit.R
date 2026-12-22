source(here::here("analysis", "stress-test-2017-2023", "checks.R"))

crosswalk <- data.frame(
  parent = c(1L, 1L, 2L),
  child = 11:13,
  weight_pop = c(.75, .25, 1),
  weight_jobs = c(.5, .5, 1)
)

testthat::test_that("pair checks catch dropped and repeated links", {
  official <- crosswalk[c("parent", "child")]
  testthat::expect_true(pairs_match(crosswalk, official))
  testthat::expect_false(pairs_match(crosswalk[-1, ], official))
  testthat::expect_false(pairs_match(
    rbind(crosswalk, crosswalk[1, ]),
    official
  ))
})

testthat::test_that("key checks catch extra, missing and repeated zones", {
  testthat::expect_true(keys_match(1:3, 3:1))
  testthat::expect_false(keys_match(1:3, 1:4))
  testthat::expect_false(keys_match(1:3, 1:2))
  testthat::expect_false(keys_match(1:3, c(1, 2, 2, 3)))
})

testthat::test_that("source weights detect swaps that conserve totals", {
  expected <- crosswalk
  swapped <- crosswalk
  swapped$weight_pop[1:2] <- rev(swapped$weight_pop[1:2])
  testthat::expect_true(weights_match(crosswalk, expected))
  testthat::expect_true(weights_match(crosswalk[nrow(crosswalk):1, ], expected))
  testthat::expect_true(weights_close(swapped, c("weight_pop", "weight_jobs")))
  testthat::expect_false(weights_match(swapped, expected))
})

testthat::test_that("observed zero stays distinct from missing coverage", {
  testthat::expect_true(same_missing(c(0, NA, 1), c(0, NA, 1)))
  testthat::expect_false(same_missing(c(0, 0, 1), c(0, NA, 1)))
  testthat::expect_identical(sum_observed(c(NA_real_, NA_real_)), NA_real_)
  testthat::expect_equal(sum_observed(c(NA, 0)), 0)
})

testthat::test_that("both OD axes are recoded and aggregate to the right cells", {
  od <- expand.grid(origin = 11:13, destination = 11:13)
  od$trips <- 1:9
  out <- recode_od(od, crosswalk)
  testthat::expect_equal(
    out$trips[order(out$destination, out$origin)],
    c(12, 9, 15, 9)
  )
  testthat::expect_equal(sum(out$trips), 45)
})
