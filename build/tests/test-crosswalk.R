# Tests for the 2007 <-> 2017 and 2017 <-> 2023 zone crosswalks. Run from the
# repo root:
#   Rscript -e 'testthat::test_dir("build/tests")'
#
# Most check the built artifacts, data/crosswalk_*.csv.gz, so run
# `Rscript build/crosswalk.R` first. The builder and guard tests run
# build_crosswalk() and check_crosswalk() directly. The official-sheet and 2007
# tests need the raw inputs (DATA_ROOT), and the totals tests need odsp's 2017
# and 2023 tables.

`%||%` <- rlang::`%||%`
source(here::here("build", "raw_dir.R"))
source(here::here("build", "crosswalk.R"))

read_crosswalk <- function() {
  path <- here::here("data", "crosswalk_2017_2023.csv.gz")
  skip_if_not(file.exists(path), "data/crosswalk_2017_2023.csv.gz not built")
  vroom::vroom(path, show_col_types = FALSE)
}

forward <- function(xw) xw[xw$year_from == 2017, ]
backward <- function(xw) xw[xw$year_from == 2023, ]
pair_key <- function(from, to) paste(from, to, sep = "-")

# Schema ---------------------------------------------------------------------

test_that("the crosswalk has the documented columns and no NA", {
  xw <- read_crosswalk()
  expect_named(
    xw,
    c(
      "year_from",
      "year_to",
      "code_zone_from",
      "code_zone_to",
      "name_zone_from",
      "name_zone_to",
      "relation",
      "weight_pop",
      "weight_jobs"
    )
  )
  expect_equal(nrow(xw), 1054)
  expect_false(anyNA(xw))
  expect_type(xw$code_zone_from, "double")
  expect_type(xw$code_zone_to, "double")
  expect_type(xw$name_zone_from, "character")
  expect_setequal(paste(xw$year_from, xw$year_to), c("2017 2023", "2023 2017"))
  expect_true(all(xw$relation %in% c("unchanged", "renumbered", "split")))
  expect_true(all(xw$weight_pop >= 0 & xw$weight_pop <= 1))
  expect_true(all(xw$weight_jobs >= 0 & xw$weight_jobs <= 1))
})

test_that("each pair appears once and weights sum to 1 by source zone", {
  xw <- read_crosswalk()
  expect_false(
    anyDuplicated(xw[c("year_from", "code_zone_from", "code_zone_to")]) > 0
  )

  sums <- xw |>
    dplyr::summarise(
      pop = sum(weight_pop),
      jobs = sum(weight_jobs),
      .by = c(year_from, code_zone_from)
    )
  expect_equal(sums$pop, rep(1, nrow(sums)), tolerance = 1e-12)
  expect_equal(sums$jobs, rep(1, nrow(sums)), tolerance = 1e-12)
})

test_that("2023 -> 2017 maps each 2023 zone once with weight 1", {
  bw <- backward(read_crosswalk())
  expect_equal(nrow(bw), 527)
  expect_equal(sort(bw$code_zone_from), as.numeric(1:527))
  expect_equal(length(unique(bw$code_zone_to)), 517)
  expect_true(all(bw$weight_pop == 1 & bw$weight_jobs == 1))
})

test_that("2017 -> 2023 has 517 sources, 527 targets and splits only in 'split'", {
  fw <- forward(read_crosswalk())
  expect_equal(nrow(fw), 527)
  expect_equal(sort(unique(fw$code_zone_from)), as.numeric(1:517))
  expect_equal(sort(fw$code_zone_to), as.numeric(1:527))
  not_split <- fw[fw$relation != "split", ]
  expect_true(all(not_split$weight_pop == 1 & not_split$weight_jobs == 1))
})

test_that("the two directions hold the same pairs, swapped", {
  xw <- read_crosswalk()
  fw <- forward(xw)
  bw <- backward(xw)
  expect_setequal(
    pair_key(fw$code_zone_from, fw$code_zone_to),
    pair_key(bw$code_zone_to, bw$code_zone_from)
  )
  # Each pair keeps its relation and names in both directions.
  joined <- dplyr::inner_join(
    fw,
    bw,
    by = c(code_zone_from = "code_zone_to", code_zone_to = "code_zone_from")
  )
  expect_equal(nrow(joined), 527)
  expect_equal(joined$relation.x, joined$relation.y)
  expect_equal(joined$name_zone_from.x, joined$name_zone_to.y)
  expect_equal(joined$name_zone_to.x, joined$name_zone_from.y)
})

test_that("each direction has 298 unchanged, 211 renumbered and 18 split", {
  xw <- read_crosswalk()
  for (direction in list(forward(xw), backward(xw))) {
    counts <- table(direction$relation)
    expect_equal(
      as.vector(counts[c("unchanged", "renumbered", "split")]),
      c(298, 211, 18)
    )
  }
  fw <- forward(xw)
  expect_true(all(
    fw$code_zone_from[fw$relation == "unchanged"] ==
      fw$code_zone_to[fw$relation == "unchanged"]
  ))
  expect_setequal(
    unique(fw$code_zone_from[fw$relation == "split"]),
    c(299, 390, 413, 414, 415, 416, 453, 475)
  )
})

# Official correspondence ----------------------------------------------------

test_that("the 2017 -> 2023 pairs equal Metrô's official sheet", {
  path <- odsp_raw_dir("2023", "rev_190225", "Corresp2017_2023_190225.xlsx")
  skip_if_not(file.exists(path), "official correspondence sheet not found")
  fw <- forward(read_crosswalk())
  official <- read_corresp(path)
  expect_equal(nrow(official), 527)
  expect_setequal(
    pair_key(fw$code_zone_from, fw$code_zone_to),
    pair_key(official$code_zone_from, official$code_zone_to)
  )
})

test_that("zone names match odsp's own boundaries", {
  # The sheet misspells two 2023 names, so names come from the zones.
  xw <- read_crosswalk()
  fw <- forward(xw)
  zones_2017 <- sf::st_drop_geometry(odsp::read_od_zones(2017))
  zones_2023 <- sf::st_drop_geometry(odsp::read_od_zones(2023))
  expect_equal(
    fw$name_zone_from,
    zones_2017$name_zone[match(fw$code_zone_from, zones_2017$code_zone)]
  )
  expect_equal(
    fw$name_zone_to,
    zones_2023$name_zone[match(fw$code_zone_to, zones_2023$code_zone)]
  )
})

# Split weights --------------------------------------------------------------

test_that("the 18 split weights match the approved census and jobs shares", {
  expected <- tibble::tribble(
    ~code_zone_from , ~code_zone_to , ~weight_pop        , ~weight_jobs       ,
                299 ,           299 , 0.8091869705702559 , 0.9571726914921778 ,
                299 ,           300 , 0.1908130294297441 , 0.0428273085078222 ,
                390 ,           391 , 0.6422180131931291 , 0.8751391723500823 ,
                390 ,           392 , 0.1022140944419045 , 0.0468402593457098 ,
                390 ,           393 , 0.2555678923649664 , 0.0780205683042079 ,
                413 ,           416 , 0.8805464057353226 , 0.9702841892705725 ,
                413 ,           417 , 0.1194535942646774 , 0.0297158107294275 ,
                414 ,           418 , 0.9714314590843244 , 0.9869506051311667 ,
                414 ,           419 , 0.0285685409156756 , 0.0130493948688333 ,
                415 ,           420 , 0.8768583081173530 , 1.0000000000000000 ,
                415 ,           421 , 0.1231416918826470 , 0.0000000000000000 ,
                416 ,           422 , 0.9543155333589448 , 1.0000000000000000 ,
                416 ,           423 , 0.0456844666410552 , 0.0000000000000000 ,
                453 ,           460 , 0.6587814332571315 , 0.9187550147472745 ,
                453 ,           461 , 0.3412185667428685 , 0.0812449852527255 ,
                475 ,           483 , 0.8035323310465625 , 1.0000000000000000 ,
                475 ,           484 , 0.0851700481681506 , 0.0000000000000000 ,
                475 ,           485 , 0.1112976207852868 , 0.0000000000000000
  )
  fw <- forward(read_crosswalk())
  split <- fw[fw$relation == "split", ] |>
    dplyr::arrange(code_zone_from, code_zone_to)
  expect_equal(split$code_zone_from, expected$code_zone_from)
  expect_equal(split$code_zone_to, expected$code_zone_to)
  expect_equal(split$weight_pop, expected$weight_pop, tolerance = 1e-6)
  expect_equal(split$weight_jobs, expected$weight_jobs, tolerance = 1e-6)
})

# Totals ---------------------------------------------------------------------

crosswalk_totals <- function(tbl, xw) {
  tbl |>
    dplyr::select(code_zone, hh, pop, jobs) |>
    dplyr::inner_join(xw, by = c(code_zone = "code_zone_from")) |>
    dplyr::summarise(
      hh = sum(hh * weight_pop, na.rm = TRUE),
      pop = sum(pop * weight_pop, na.rm = TRUE),
      jobs = sum(jobs * weight_jobs, na.rm = TRUE)
    )
}

source_totals <- function(tbl) {
  dplyr::summarise(
    tbl,
    dplyr::across(c(hh, pop, jobs), \(x) sum(x, na.rm = TRUE))
  )
}

test_that("crosswalked hh, pop and jobs keep the source totals", {
  skip_if_not_installed("odsp")
  xw <- read_crosswalk()
  tbl_2017 <- odsp::read_od_table(2017)
  tbl_2023 <- odsp::read_od_table(2023)

  expect_equal(
    crosswalk_totals(tbl_2017, forward(xw)),
    source_totals(tbl_2017),
    tolerance = 1e-9
  )
  expect_equal(
    crosswalk_totals(tbl_2023, backward(xw)),
    source_totals(tbl_2023),
    tolerance = 1e-9
  )
})

# Builder and guard ----------------------------------------------------------

official_sheet <- function() {
  path <- odsp_raw_dir("2023", "rev_190225", "Corresp2017_2023_190225.xlsx")
  skip_if_not(file.exists(path), "official correspondence sheet not found")
  read_corresp(path)
}

test_that("the builder maps census to weight_pop and jobs to weight_jobs", {
  corresp <- official_sheet()
  zones_2023 <- odsp::read_od_zones(2023)
  codes <- zones_2023$code_zone
  # Distinct, known inputs: population grows with the code, jobs shrink.
  census_pop <- tibble::tibble(code_zone = codes, pop = codes)
  jobs_2023 <- tibble::tibble(code_zone = codes, jobs = 1000 - codes)

  xw <- build_crosswalk(
    corresp,
    years = c(2017L, 2023L),
    zones_from = odsp::read_od_zones(2017),
    zones_to = zones_2023,
    census_pop = census_pop,
    jobs = jobs_2023
  )
  split <- forward(xw)[forward(xw)$relation == "split", ]
  expected <- split |>
    dplyr::mutate(
      pop = code_zone_to / sum(code_zone_to),
      jobs = (1000 - code_zone_to) / sum(1000 - code_zone_to),
      .by = code_zone_from
    )
  expect_equal(split$weight_pop, expected$pop)
  expect_equal(split$weight_jobs, expected$jobs)
})

test_that("check_crosswalk() rejects corrupt crosswalks", {
  corresp <- official_sheet()
  xw <- read_crosswalk()
  expect_silent(check_crosswalk(xw, corresp))

  bad_year <- xw
  bad_year$year_to[1] <- 2024L
  expect_error(check_crosswalk(bad_year, corresp), "year pairs")

  # Swap labels of an unchanged and a renumbered row in both directions.
  bad_label <- xw
  i <- which(bad_label$relation == "unchanged")[1]
  j <- which(bad_label$relation == "renumbered")[1]
  bad_label$relation[c(i, j)] <- bad_label$relation[c(j, i)]
  expect_error(check_crosswalk(bad_label, corresp), "relation")

  # Swap the targets of two one-to-one zones consistently in both directions.
  bad_pair <- xw
  fw <- which(bad_pair$year_from == 2017L & bad_pair$relation == "renumbered")
  a <- fw[1]
  b <- fw[2]
  ta <- bad_pair$code_zone_to[a]
  tb <- bad_pair$code_zone_to[b]
  bad_pair$code_zone_to[c(a, b)] <- c(tb, ta)
  bw_a <- which(bad_pair$year_from == 2023L & bad_pair$code_zone_from == ta)
  bw_b <- which(bad_pair$year_from == 2023L & bad_pair$code_zone_from == tb)
  bad_pair$code_zone_to[c(bw_a, bw_b)] <- bad_pair$code_zone_to[c(bw_b, bw_a)]
  expect_error(check_crosswalk(bad_pair, corresp), "official pairs")

  # Reverse direction relabelled.
  bad_mirror <- xw
  k <- which(bad_mirror$year_from == 2023L & bad_mirror$relation == "split")[1]
  bad_mirror$relation[k] <- "renumbered"
  expect_error(check_crosswalk(bad_mirror, corresp), "mirror")
})

test_that("build_crosswalk() rejects a sheet that misses a zone", {
  corresp <- tibble::tibble(code_zone_from = c(1, 1), code_zone_to = c(1, 2))
  zones <- \(codes) data.frame(code_zone = codes, name_zone = letters[codes])
  size <- tibble::tibble(code_zone = 1:3, pop = 1, jobs = 1)
  build <- \(from, to) {
    build_crosswalk(
      corresp,
      c(2007L, 2017L),
      zones(from),
      zones(to),
      size,
      size
    )
  }

  expect_equal(build(1, 1:2)$weight_pop[1:2], c(0.5, 0.5))
  expect_error(build(1:2, 1:2), "every source zone")
  expect_error(build(1, 1:3), "every target zone")
})

# 2007 <-> 2017 --------------------------------------------------------------

read_crosswalk_2007 <- function() {
  path <- here::here("data", "crosswalk_2007_2017.csv.gz")
  skip_if_not(file.exists(path), "data/crosswalk_2007_2017.csv.gz not built")
  vroom::vroom(path, show_col_types = FALSE)
}

test_that("the 2007 crosswalk has the columns of the 2017-2023 one", {
  xw <- read_crosswalk_2007()
  expect_named(xw, names(read_crosswalk()))
  expect_equal(nrow(xw), 1034)
  expect_false(anyNA(xw))
  expect_setequal(paste(xw$year_from, xw$year_to), c("2007 2017", "2017 2007"))
})

test_that("the 2007 pairs equal Metrô's official sheet and only split", {
  path <- path_corresp_2007()
  skip_if_not(length(path) == 1, "official 2007-2017 sheet not found")
  xw <- read_crosswalk_2007()
  expect_silent(check_crosswalk(xw, read_corresp(path)))

  fw <- xw[xw$year_from == 2007, ]
  expect_setequal(fw$code_zone_from, 1:460)
  expect_equal(sort(fw$code_zone_to), as.numeric(1:517))
  expect_equal(
    as.vector(table(fw$relation)[c("unchanged", "renumbered", "split")]),
    c(63, 349, 105)
  )
  expect_length(unique(fw$code_zone_from[fw$relation == "split"]), 48)
})

test_that("the 2007 weights are the 2010 census and 2017 jobs shares", {
  split <- read_crosswalk_2007() |>
    dplyr::filter(year_from == 2007, relation == "split")
  census <- census_pop_by_zone(
    read_census_tracts(2010),
    odsp::read_od_zones(2017)
  )
  table_2017 <- odsp::read_od_table(2017)
  in_table <- match(split$code_zone_to, table_2017$code_zone)

  expected <- split |>
    dplyr::mutate(
      pop = dplyr::coalesce(
        census$pop[match(code_zone_to, census$code_zone)],
        0
      ),
      jobs = table_2017$jobs[in_table],
      residents = table_2017$pop[in_table]
    ) |>
    dplyr::mutate(
      pop = pop / sum(pop),
      jobs = jobs / sum(jobs),
      residents = residents / sum(residents),
      .by = code_zone_from
    )
  expect_equal(nrow(split), 105)
  expect_equal(split$weight_pop, expected$pop)
  expect_equal(split$weight_jobs, expected$jobs)

  # Metrô's 2017 residents are an independent check on the census shares.
  expect_lt(mean(abs(split$weight_pop - expected$residents)), 0.02)
})

test_that("2007 and 2017 totals survive the crosswalk", {
  path <- odsp_raw_dir(
    "metro",
    "od_2007",
    "Tabelas-OD2007",
    "Tab01_OD2007.xlsx"
  )
  skip_if_not(file.exists(path), "Tab01_OD2007.xlsx not found")
  raw <- readxl::read_excel(
    path,
    range = readxl::cell_limits(c(10, 1), c(469, 7)),
    col_names = c("code_zone", "name", "hh", "fami", "pop", "enrolled", "jobs")
  )
  expect_equal(raw$code_zone, 1:460)
  # Regional totals printed in Metrô's Table 1.
  expect_equal(round(sum(raw$pop)), 19534620)

  xw <- read_crosswalk_2007()
  tbl_2017 <- odsp::read_od_table(2017)
  expect_equal(
    crosswalk_totals(raw, xw[xw$year_from == 2007, ]),
    source_totals(raw),
    tolerance = 1e-9
  )
  expect_equal(
    crosswalk_totals(tbl_2017, xw[xw$year_from == 2017, ]),
    source_totals(tbl_2017),
    tolerance = 1e-9
  )
})
