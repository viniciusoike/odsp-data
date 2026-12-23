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

# Sampling errors, residence trips and trip-weight factors -------------------

testthat::test_that("sampling errors match a clustered survey design", {
  testthat::skip_if_not_installed("survey")
  set.seed(1)
  households <- data.frame(
    id_dom = sprintf("h%02d", 1:24),
    stratum = rep(1:3, each = 8)
  )
  records <- households[rep(1:20, times = rep(1:5, 4)), ]
  records$weight <- runif(nrow(records), 1, 20)
  records$code_zone_2017 <- sample(1:2, nrow(records), TRUE)
  records$category <- sample(c("a", "b", "c"), nrow(records), TRUE)
  out <- sampling_errors(records, table(households$stratum))

  # Households without records still count towards the variance.
  empty <- households[21:24, ]
  empty[c("weight", "code_zone_2017", "category")] <- list(0, 0, "none")
  full <- rbind(records, empty)
  design <- survey::svydesign(
    ~id_dom,
    strata = ~stratum,
    weights = ~weight,
    data = full
  )
  for (i in seq_len(nrow(out))) {
    in_zone <- full$code_zone_2017 == out$code_zone_2017[i]
    in_cell <- in_zone & full$category == out$category[i]
    design <- update(design, cell = as.numeric(in_cell))
    total <- survey::svytotal(~cell, design)
    share <- survey::svymean(~cell, design[in_zone, ])
    testthat::expect_equal(out$estimate_se[i], survey::SE(total)[[1]])
    testthat::expect_equal(out$share_se[i], survey::SE(share)[[1]])
    testthat::expect_equal(
      out$n_households[i],
      length(unique(full$id_dom[in_cell]))
    )
  }
})

testthat::test_that("a share of one has no sampling error, and strata need two households", {
  records <- data.frame(
    code_zone_2017 = 1L,
    category = "a",
    weight = 10,
    id_dom = "h1",
    stratum = 1L
  )
  out <- sampling_errors(records, c("1" = 2L))
  testthat::expect_equal(out$estimate_se, 10)
  testthat::expect_true(is.na(out$share_se))
  testthat::expect_error(
    sampling_errors(records, c("1" = 1L)),
    "two households"
  )
})

main_mode <- function(x) {
  return(haven::labelled(x, c("Metrô" = 1, "Bicicleta" = 15)))
}

wave_records <- function() {
  # Residents of zone 1 (a and b) and zone 2 (c and d). Person "a" travels from
  # zone 2 to zone 1 by metro and "c" cycles inside zone 2.
  return(data.frame(
    id_dom = c("a", "b", "c", "d"),
    id_fam = c("a", "b", "c", "d"),
    id_pess = c("a", "b", "c", "d"),
    zona = c(1, 1, 2, 2),
    fe_pess = c(10, 20, 30, 40),
    fe_fam = c(10, 20, 30, 40),
    fe_via = c(12, NA, 60, NA),
    idade = c(30, 40, 50, 60),
    renda_fa = c(1000, 2000, 3000, 4000),
    cd_renfa = 1,
    zona_o = c(2, NA, 2, NA),
    zona_d = c(1, NA, 2, NA),
    modoprin = main_mode(c(1, NA, 15, NA)),
    tipvg = c(1, NA, 4, NA),
    motivo_o = c(8, NA, 8, NA),
    motivo_d = c(4, NA, 5, NA)
  ))
}
wave_coverage <- data.frame(
  code_zone_2017 = 1:3,
  resident_coverage = c("all_observed", "all_observed", "all_missing")
)
wave_lookup <- c("1" = 1L, "2" = 2L, "3" = 3L)

testthat::test_that("trips are also counted at the zone of residence", {
  panel <- assemble_wave(
    wave_records(),
    wave_lookup,
    wave_coverage,
    2017L
  )$panel
  modes <- panel[panel$measure == "trip_mode_group", ]
  pick <- function(axis, category, column) {
    rows <- modes[modes$axis == axis & modes$category == category, ]
    return(rows[[column]][order(rows$code_zone_2017)])
  }
  testthat::expect_equal(pick("origin", "collective", "estimate"), c(0, 12, 0))
  testthat::expect_equal(
    pick("residence", "collective", "estimate"),
    c(12, 0, NA)
  )
  testthat::expect_equal(
    pick("residence", "bicycle", "estimate_person_weighted"),
    c(0, 30, NA)
  )
  testthat::expect_identical(
    pick("residence", "bicycle", "n_households"),
    c(0L, 1L, NA)
  )
  # A zero count has no usable sampling error.
  testthat::expect_true(is.na(pick("residence", "bicycle", "estimate_se")[1]))
  testthat::expect_identical(
    pick("residence", "walk", "resident_coverage"),
    wave_coverage$resident_coverage
  )
  testthat::expect_true(all(is.na(
    panel$estimate_person_weighted[!startsWith(panel$measure, "trip_")]
  )))
})

testthat::test_that("trip factors are the ratio of trip to person weights by mode", {
  trips <- data.frame(
    modoprin = main_mode(c(1, 1, 15)),
    fe_pess = c(10, 20, 10),
    fe_via = c(12, 24, 25)
  )
  out <- trip_factors(trips, 2017L)
  testthat::expect_equal(out$factor, c(1.2, 2.5))
  testthat::expect_equal(out$n, c(2L, 1L))
  testthat::expect_identical(out$category, c("rail", "bicycle"))
  testthat::expect_identical(out$label_pt, c("Metrô", "Bicicleta"))
  trips$fe_via[2] <- 40
  testthat::expect_error(trip_factors(trips, 2017L), "factor")
})

testthat::test_that("blank household ids are filled from the same family", {
  records <- data.frame(id_dom = c("", "h1", "h2"), id_fam = c(1, 1, 2))
  testthat::expect_identical(fill_id_dom(records)$id_dom, c("h1", "h1", "h2"))
  records$id_fam[1] <- 3
  testthat::expect_error(fill_id_dom(records), "id_dom")
})

testthat::test_that("the panel check rejects missing axes and damaged columns", {
  panel <- assemble_wave(
    wave_records(),
    wave_lookup,
    wave_coverage,
    2017L
  )$panel
  damage <- function(rows, column, value) {
    panel[[column]][rows] <- value
    return(panel)
  }
  check <- function(x) check_panel(x, waves = 2017L, zones = 1:3)
  testthat::expect_no_error(check(panel))

  residence_mode <- panel$measure == "trip_mode_group" &
    panel$axis == "residence"
  testthat::expect_error(check(panel[!residence_mode, ]), "keys")
  testthat::expect_error(check(rbind(panel, panel[1, ])), "keys")

  testthat::expect_error(
    check(damage(TRUE, "share_se", -panel$share_se)),
    "sampling error"
  )
  observed <- which(panel$n > 0)[1]
  testthat::expect_error(
    check(damage(observed, "estimate_se", Inf)),
    "sampling error"
  )

  testthat::expect_error(
    check(damage(TRUE, "estimate_person_weighted", NA_real_)),
    "person-weighted"
  )
  resident <- which(panel$measure == "resident_age_group")[1]
  testthat::expect_error(
    check(damage(resident, "estimate_person_weighted", 1)),
    "person-weighted"
  )

  # Doubling a zone's counts and denominator keeps its shares but breaks the
  # regional total shared by the three axes.
  doubled <- panel
  rows <- residence_mode & panel$code_zone_2017 == 1
  doubled[rows, c("estimate", "denominator")] <-
    2 * doubled[rows, c("estimate", "denominator")]
  testthat::expect_error(check(doubled), "differ between")
  testthat::expect_error(
    check(damage(observed, "estimate", panel$estimate[observed] + 1)),
    "denominator"
  )
})
