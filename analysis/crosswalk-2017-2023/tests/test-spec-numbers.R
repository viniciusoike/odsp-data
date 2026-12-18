# Checks that the pipeline outputs reproduce the numbers SPEC.md reports.
# Run from the odsp-data repo root after the pipeline:
#   Rscript -e 'testthat::test_dir("analysis/crosswalk-2017-2023/tests")'

out <- function(...) {
  return(here::here("analysis", "crosswalk-2017-2023", "output", ...))
}

numbers <- function() {
  files <- list.files(out(), pattern = "^numbers_.*\\.csv$", full.names = TRUE)
  dat <- do.call(rbind, lapply(files, utils::read.csv))
  return(stats::setNames(dat$value, dat$name))
}

wape <- function(file, method, var, col = "wape") {
  dat <- utils::read.csv(out(file))
  return(dat[[col]][dat$method == method & dat$var == var])
}

test_that("official correspondence matches the polygon overlay", {
  n <- numbers()
  expect_equal(n[["pairs_official"]], 527)
  expect_equal(n[["pairs_matching_overlay"]], 527)
  expect_equal(n[["pieces_non_sliver"]], 527)
  expect_equal(n[["n_unchanged"]], 298)
  expect_equal(n[["n_renumbered"]], 211)
  expect_equal(n[["n_split_parents"]], 8)
  expect_equal(n[["n_split_children"]], 18)
  expect_equal(n[["zones_2017"]], 517)
  expect_equal(n[["zones_2023"]], 527)
})

test_that("the 2017 sample sits almost entirely in the main children", {
  n <- numbers()
  expect_equal(n[["hh17_split_parents"]], 350)
  expect_equal(n[["hh17_split_main_child"]], 349)
  expect_equal(n[["nonmain_children"]], 10)
  expect_equal(n[["nonmain_children_without_hh17"]], 9)
  expect_equal(n[["nonmain_children_with_jobs23"]], 6)
  expect_equal(round(100 * n[["census_nonmain_share_min"]]), 3)
  # SPEC.md says "3-34%". Per parent the top is 36% (390); 34% is the
  # largest single non-main child (461).
  expect_equal(round(100 * n[["census_nonmain_share_max"]]), 36)
  expect_equal(round(100 * n[["census_nonmain_child_share_max"]]), 34)
})

test_that("split-child WAPE matches the SPEC table", {
  m <- utils::read.csv(out("metrics.csv"))
  m <- m[m$set == "split" & m$direction == "2017->2023", ]
  get <- function(method, var) {
    round(100 * m$wape[m$method == method & m$var == var], 1)
  }
  expect_equal(get("M1b_area", "hh"), 119.2)
  expect_equal(get("M1b_area", "jobs"), 110.3)
  expect_equal(get("M3_hh23tab", "hh"), 1.0)
  expect_equal(get("M3_hh23tab", "jobs"), 5.9)
  expect_equal(get("M4_census", "hh"), 31.7)
  expect_equal(get("M4_census", "jobs"), 24.1)
  expect_equal(get("M5b_jobs23tab", "hh"), 5.2)
  expect_equal(get("M5b_jobs23tab", "jobs"), 6.3)
  expect_true(all(m$n_gt10[m$method == "M1b_area"] == 18))
  area <- 100 * m$wape[m$method == "M1b_area"]
  expect_true(all(area >= 110 & area < 120))
})

test_that("cross-fit and census-referenced WAPE match the SPEC table", {
  expect_equal(wape("crossfit_split.csv", "M1b_area", "jobs"), 109.8)
  expect_equal(wape("crossfit_split.csv", "M3_hh23tab", "jobs"), 6.2)
  expect_equal(wape("crossfit_split.csv", "M4_census", "jobs"), 25.1)
  expect_equal(wape("crossfit_split.csv", "M5b_jobs23tab", "jobs"), 7.5)
  f <- "census_referenced_split.csv"
  expect_equal(wape(f, "M1b_area", "hh", "wape_vs_census"), 88.2)
  expect_equal(wape(f, "M3_hh23tab", "hh", "wape_vs_census"), 32.7)
  expect_equal(wape(f, "M4_census", "hh", "wape_vs_census"), 0)
})

test_that("bootstrap intervals match the SPEC claims", {
  ci <- utils::read.csv(out("boot_ci_split.csv"))
  m6b <- ci[ci$method == "M6b_jobs_fallback_area" & ci$var == "jobs", ]
  expect_equal(c(m6b$lo, m6b$hi), c(0.1, 34.5))
  expect_equal(ci$sd[ci$method == "M2_hh_same" & ci$var == "hh"], 0)
})

test_that("2023 to 2017 is a plain aggregation under every method", {
  m <- utils::read.csv(out("metrics.csv"))
  m <- m[m$direction == "2023->2017" & m$method != "M1a_area_raw", ]
  # Every method gives the same prediction; what is left is points located
  # outside their declared zone.
  spread <- tapply(m$wape, paste(m$set, m$var), \(x) diff(range(x)))
  expect_true(all(spread < 1e-9))
  expect_true(all(abs(m$wape[m$set == "split"]) < 1e-9))
})

test_that("like-for-like growth matches the SPEC table", {
  g <- utils::read.csv(out("like_for_like.csv"))
  g <- g[order(g$z17), ]
  expect_equal(g$z17, c(299, 390, 413, 414, 415, 416, 453, 475))
  expect_equal(
    round(g$census_share, 2),
    c(0.81, 0.64, 0.88, 0.97, 0.88, 0.95, 0.66, 0.80)
  )
  expect_equal(round(100 * g$growth_m3), c(40, -20, 1, -4, -7, 12, -33, -7))
  expect_equal(round(100 * g$growth_m4), c(73, 25, 14, -1, 6, 17, 2, 15))
  expect_equal(round(g$ratio_to_census_parent[g$z17 == 413], 2), 0.87)
  expect_equal(round(100 * numbers()[["pop_growth_total"]], 1), 2.0)
})

test_that("zone 453 jobs allocation matches the SPEC", {
  j <- utils::read.csv(out("jobs_split_alloc.csv"))
  r <- j[j$z23 == 461, ]
  expect_equal(round(r$jobs17_parent), 6289)
  expect_equal(round(r$m4), 2146)
  expect_equal(round(r$jobs23), 378)
  expect_equal(round(r$m5b), 511)
})

test_that("other headline numbers hold", {
  n <- numbers()
  expect_equal(n[["zones23_na_hh"]], 35)
  expect_equal(round(100 * n[["census_pop_share_straddling"]]), 2)
  expect_equal(n[["jobs17_points_split_min"]], 16)
  expect_equal(n[["jobs17_points_split_max"]], 74)
})

test_that("older correspondences are parsed", {
  s <- utils::read.csv(out("older_correspondence_summary.csv"))
  expect_setequal(s$pair, c("1997-2007", "2007-2017"))
  expect_equal(s$n_pairs, c(460, 517))
  expect_equal(s$old_split, c(59, 48))
  expect_equal(s$new_with_several_old, c(0, 0))
  expect_equal(s$overlay_matching_official, s$n_pairs)
})
