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
  expect_equal(survey$zones_gt_5pct[survey$pair == "1997-2007"], c(61, 95, 84))
  expect_equal(survey$zones_gt_5pct[survey$pair == "2007-2017"], c(12, 39, 32))
})

test_that("1997-2007 has more moves at every threshold", {
  dat <- out("move_sensitivity.csv")
  dat <- dat[dat$sheet == "official" & dat$measure == "residents", ]
  old <- dat[dat$pair == "1997-2007", ]
  new <- dat[dat$pair == "2007-2017", ]
  expect_equal(old$min_share, new$min_share)
  expect_true(all(old$moved_gross_pct > 6 * new$moved_gross_pct))
})

test_that("Metrô's first 1997-2007 sheet fits the maps better", {
  dat <- out("move_sensitivity.csv")
  dat <- dat[dat$pair == "1997-2007" & dat$min_share == 0.01, ]
  first <- dat$moved_gross_pct[dat$sheet == "official"]
  second <- dat$moved_gross_pct[dat$sheet == "official_long"]
  expect_true(all(first < second))
})

test_that("jobs count second jobs, as in Metrô's Table 1", {
  dat <- out("boundary_moves.csv")
  jobs <- dat$total[dat$measure == "jobs"]
  expect_equal(round(jobs), c(9065736, 9366771))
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
  expect_equal(wape("jobs", "jobs_2017"), 21.4, tolerance = 0.005)
  expect_equal(wape("jobs", "jobs_2017"), min(dat$wape[dat$measure == "jobs"]))
})

test_that("only merged areas reduce the 1997-2007 differences", {
  dat <- out("options_1997_2007.csv")
  residents <- dat[dat$measure == "residents", ]
  zones_off <- stats::setNames(residents$zones_gt_5pct, residents$option)
  expect_equal(zones_off[["official"]], 61)
  expect_equal(zones_off[["census"]], 56)
  expect_equal(zones_off[["merge moves >= 5%"]], 2)
  areas <- stats::setNames(residents$zones, residents$option)
  expect_equal(areas[["merge moves >= 5%"]], 287)

  held_out <- stats::setNames(residents$heldout_moved_pct, residents$option)
  expect_equal(held_out[["official"]], 1.31, tolerance = 0.005)
  expect_equal(held_out[["merge moves >= 5%"]], 0.37, tolerance = 0.005)
  held_out_off <- residents$heldout_zones_gt_5pct
  expect_gt(held_out_off[residents$option == "merge moves >= 5%"], 10)
})

test_that("the census confirms the 5% merge and shows what remains", {
  dat <- out("census_test_1997_2007.csv")
  dat <- dat[startsWith(dat$source, "Census"), ]
  official <- dat[dat$option == "official", ]
  merged <- dat[dat$option == "merged", ]
  expect_equal(official$zones_gt_5pct, c(65, 68))
  expect_equal(merged$zones_gt_5pct, c(20, 23))
  expect_equal(round(merged$moved_pct, 2), c(0.47, 0.50))
  expect_equal(round(merged$gross_pct, 2), c(0.53, 0.56))

  # A move takes from one area what it gives to another.
  gaps <- out("area_differences_1997_2007.csv")
  net <- tapply(gaps$difference, gaps$source, sum)
  expect_true(all(abs(net) < 1e-3))
})

test_that("the published areas are the groups of this analysis", {
  # run.R computes the groups again before this test.
  groups <- out("merged_areas_1997_2007.csv")
  areas <- vroom::vroom(
    here::here("data", "harmonized_areas_1997_2007.csv.gz"),
    show_col_types = FALSE
  )
  areas <- areas[areas$year == 1997, ]
  expect_equal(
    areas$code_area[match(groups$code_zone_1997, areas$code_zone)],
    groups$area_5pct
  )
})

test_that("census shares do not beat the official table on held-out homes", {
  dat <- out("options_1997_2007.csv")
  zones_off <- \(option) dat$heldout_zones_gt_5pct[dat$option == option]
  expect_true(all(zones_off("census") > zones_off("official")))
})
