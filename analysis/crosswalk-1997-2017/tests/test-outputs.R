# Checks the committed outputs against the numbers README.md reports.
# Run from the odsp-data repo root after the pipeline.

out <- function(file) {
  return(utils::read.csv(
    here::here("analysis", "crosswalk-1997-2017", "output", file)
  ))
}

test_that("Metrô's tables cover every zone and only split zones", {
  dat <- out("correspondence_check.csv")
  expect_equal(dat$pair, c("1997-2007", "2007-2017"))
  expect_equal(dat$pairs, c(460, 517))
  expect_true(all(dat$covers_all_zones))
  expect_equal(dat$new_zones_with_two_parents, c(0, 0))
  expect_equal(dat$old_zones_split, c(59, 48))
})

test_that("the overlay shows moves that the tables leave out", {
  dat <- out("correspondence_check.csv")
  expect_equal(dat$unlisted_ge_5pct, c(57, 13))
  expect_equal(dat$unlisted_ge_25pct, c(8, 0))
})

test_that("unlisted moves are small in 2007-2017 and larger in 1997-2007", {
  dat <- out("boundary_moves.csv")
  residents <- dat[dat$measure == "residents", ]
  old <- residents[residents$pair == "1997-2007", ]
  new <- residents[residents$pair == "2007-2017", ]
  # Survey records and census tracts agree on the size of the moves.
  expect_true(all(old$moved_gross_pct > 1.5 & old$moved_gross_pct < 1.6))
  expect_true(all(new$moved_gross_pct > 0.1 & new$moved_gross_pct < 0.15))
  survey <- dat[grepl("^OD", dat$source), ]
  expect_equal(survey$zones_gt_5pct[survey$pair == "1997-2007"], c(61, 96, 84))
  expect_equal(survey$zones_gt_5pct[survey$pair == "2007-2017"], c(12, 39, 32))
})

test_that("each boundary move takes from one zone what it gives to another", {
  dat <- out("zone_differences.csv")
  net <- aggregate(difference ~ pair + source + measure, dat, sum)
  total <- aggregate(official ~ pair + source + measure, dat, sum)
  expect_true(all(abs(net$difference) / total$official < 1e-9))
})

test_that("the crosswalk weights do as well as any alternative", {
  dat <- out("split_weights.csv")
  wape <- function(measure, method) {
    return(dat$wape[dat$measure == measure & dat$method == method])
  }
  expect_equal(wape("residents", "census_2010"), 20.2, tolerance = 0.005)
  expect_lt(wape("residents", "census_2010"), wape("residents", "area"))
  expect_equal(wape("jobs", "jobs_2017"), 21.7, tolerance = 0.005)
  expect_equal(wape("jobs", "jobs_2017"), min(dat$wape[dat$measure == "jobs"]))
})

test_that("only merged areas remove the 1997-2007 differences", {
  dat <- out("options_1997_2007.csv")
  residents <- dat[dat$measure == "residents", ]
  zones_off <- stats::setNames(residents$zones_gt_5pct, residents$option)
  expect_equal(zones_off[["official"]], 61)
  expect_equal(zones_off[["census"]], 56)
  expect_equal(zones_off[["merge moves >= 5%"]], 2)
  areas <- stats::setNames(residents$zones, residents$option)
  expect_equal(areas[["merge moves >= 5%"]], 287)
})
