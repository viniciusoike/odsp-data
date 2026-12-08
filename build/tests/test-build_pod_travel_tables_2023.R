# Tests for the OD2023 travel tables. Run from the repo root:
#   Rscript -e 'testthat::test_dir("build/tests")'
#
# The target schema is the 2017 travel artifact in data/. The fixture tests run
# without the raw inputs; the last block builds from the real workbook and skips
# when the data drive is not mounted.

`%||%` <- rlang::`%||%`
source(here::here("build", "build_pod_travel_tables_2023.R"))

target <- readr::read_rds(here::here("data", "tbl_pod_travel.rds"))
target_geo <- readr::read_rds(here::here("data", "geo_pod_travel.rds"))

# Fixture ----------------------------------------------------------------------
# Three zones. Zone 3 attracts no trips: Metrô writes "-" in Tab21 and Tab23,
# so the reader drops its Tab21 row and leaves NA in Tab23. Its residents make
# no trips either, so Tab20 has no travel time.

mode_cols <- c(
  "mode_subway",
  "mode_train",
  "mode_bus",
  "mode_charter",
  "mode_school_bus",
  "mode_car_driver",
  "mode_car_passenger",
  "mode_taxi",
  "mode_ridehail",
  "mode_moto_driver",
  "mode_moto_passenger",
  "mode_bicycle",
  "mode_walking",
  "mode_other"
)
motive_cols <- c(
  "purpose_work_industry",
  "purpose_work_commerce",
  "purpose_work_services",
  "purpose_education",
  "purpose_shopping",
  "purpose_health",
  "purpose_leisure",
  "purpose_job_search",
  "purpose_personal",
  "purpose_meal"
)

od <- matrix(c(10, 2, 0, 3, 20, 0, 1, 1, 0), nrow = 3, byrow = TRUE)
attracted <- colSums(od)

fixture_tables <- function() {
  t21 <- as.data.frame(matrix(
    1,
    nrow = 2,
    ncol = 14,
    dimnames = list(NULL, mode_cols)
  ))
  t21[1, "mode_subway"] <- attracted[1] - 13
  t21[2, "mode_walking"] <- attracted[2] - 13
  t23 <- as.data.frame(matrix(
    1,
    nrow = 3,
    ncol = 10,
    dimnames = list(NULL, motive_cols)
  ))
  t23[1, "purpose_work_services"] <- attracted[1] - 9
  t23[2, "purpose_shopping"] <- attracted[2] - 9
  t23[3, ] <- NA
  list(
    table_20 = tibble::tibble(
      zone_id_origin = c(1, 2, 3),
      avg_time_public = c(40, 50, NA),
      avg_time_private = c(20, 25, NA),
      avg_time_walking = c(10, 12, NA),
      avg_time_bicycle = c(15, 18, NA)
    ),
    table_21 = tibble::tibble(
      zone_id_destination = c(1, 2),
      t21,
      total = attracted[1:2]
    ),
    table_23 = tibble::tibble(
      zone_id_destination = c(1, 2, 3),
      t23,
      total = attracted
    ),
    table_30 = tibble::tibble(
      zone_id_origin = c(1, 2, 3),
      zone_dest_1 = od[, 1],
      zone_dest_2 = od[, 2],
      zone_dest_3 = od[, 3],
      total = rowSums(od)
    )
  )
}

fixture_zones <- function() {
  square <- function(x) {
    sf::st_polygon(list(rbind(
      c(x, 0),
      c(x + 1, 0),
      c(x + 1, 1),
      c(x, 1),
      c(x, 0)
    )))
  }
  sf::st_sf(
    code_zone = c(1, 2, 3),
    name_zone = c("A", "B", "C"),
    geom = sf::st_sfc(square(0), square(1), square(2), crs = 4326)
  ) |>
    sf::st_cast("MULTIPOLYGON")
}

# Schema helpers ---------------------------------------------------------------

# Leaf name -> column classes, e.g. "travel_mode/mode_pt" -> c(code_zone = "integer", ...)
leaf_classes <- function(x, prefix = NULL) {
  if (is.data.frame(x)) {
    out <- list(vapply(x, \(col) class(col)[1], ""))
    names(out) <- prefix
    return(out)
  }
  unlist(
    lapply(names(x), \(n) {
      leaf_classes(x[[n]], paste(c(prefix, n), collapse = "/"))
    }),
    recursive = FALSE
  )
}

leaf_rows <- function(x) {
  if (is.data.frame(x)) {
    return(nrow(x))
  }
  unlist(lapply(x, leaf_rows))
}

# Fixture tests ----------------------------------------------------------------

travel <- build_pod_travel_tables_2023(fixture_tables())

test_that("the list, tables, columns and types match the 2017 artifact", {
  expect_identical(leaf_classes(travel), leaf_classes(target))
})

test_that("every zone appears in every zone table, with no NA zone codes", {
  expect_setequal(travel$travel_mode$mode$code_zone, 1:3)
  expect_equal(nrow(travel$travel_mode$mode), 3 * 14)
  expect_equal(nrow(travel$travel_motive$motive), 3 * 10)
  expect_equal(nrow(travel$travel_mode$mode_pt), 3)
  expect_equal(nrow(travel$travel_motive$motive_grouped), 3)
  expect_equal(nrow(travel$travel_time), 3 * 4)
  expect_equal(nrow(travel$travel_od$origin_destination), 3 * 3)
  zone_codes <- c(
    travel$travel_mode$mode$code_zone,
    travel$travel_motive$motive$code_zone,
    travel$travel_time$code_zone,
    travel$travel_od$origin_destination$code_zone_origin,
    travel$travel_od$origin_destination$code_zone_destination
  )
  expect_false(anyNA(zone_codes))
})

test_that("a zone Metrô marks '-' attracts zero trips", {
  mode3 <- travel$travel_mode$mode[travel$travel_mode$mode$code_zone == 3, ]
  motive3 <- travel$travel_motive$motive[
    travel$travel_motive$motive$code_zone == 3,
  ]
  expect_equal(sum(mode3$ntravel), 0)
  expect_equal(sum(motive3$ntravel), 0)
  expect_true(all(is.na(travel$travel_time$travel_time[
    travel$travel_time$code_zone == 3
  ])))
})

test_that("attracted trips add up to the OD matrix columns", {
  by_zone <- function(x) as.vector(tapply(x$ntravel, x$code_zone, sum))
  expect_equal(unname(by_zone(travel$travel_mode$mode)), unname(attracted))
  expect_equal(unname(by_zone(travel$travel_motive$motive)), unname(attracted))
  od_long <- travel$travel_od$origin_destination
  expect_equal(sum(od_long$ntravel), sum(od))
  expect_equal(
    od_long$ntravel[
      od_long$code_zone_origin == 2 & od_long$code_zone_destination == 1
    ],
    od[2, 1]
  )
  expect_equal(
    travel$travel_motive$motive_grouped$total_trabalho[1],
    attracted[[1]] - 9 + 3
  )
})

test_that("motive categories and groups equal 2017's", {
  key <- c("motive", "motive_group", "motive_subgroup")
  expect_identical(
    unique(travel$travel_motive$motive[key]),
    unique(target$travel_motive$motive[key])
  )
})

test_that("modes reuse the 2017 groups; renamed 2023 modes join their 2017 group", {
  key <- c(
    "transport_mode",
    "transport_mode_group",
    "transport_type",
    "transport_active"
  )
  modes <- unique(travel$travel_mode$mode[key])
  modes_2017 <- unique(target$travel_mode$mode[key])
  shared <- modes[modes$transport_mode %in% modes_2017$transport_mode, ]
  expect_equal(nrow(shared), 12)
  expect_identical(
    shared,
    modes_2017[modes_2017$transport_mode %in% shared$transport_mode, ]
  )
  renamed <- modes[!modes$transport_mode %in% modes_2017$transport_mode, ]
  expect_identical(renamed$transport_mode_group, c("Táxi", "Moto"))
  expect_identical(unique(renamed$transport_type), "Individual")
  expect_identical(unique(renamed$transport_active), "Passivo")
  expect_setequal(
    travel$travel_mode$mode_grouped$cat,
    unique(target$travel_mode$mode_grouped$cat)
  )
})

test_that("travel times keep the 2017 trip types", {
  expect_identical(
    unique(travel$travel_time$transport_mode),
    unique(target$travel_time$transport_mode)
  )
  expect_equal(
    travel$travel_time$travel_time[travel$travel_time$code_zone == 1],
    c(40, 20, 10, 15)
  )
})

test_that("the geo artifact joins zone geometry like 2017's", {
  geo <- geo_pod_travel_2023(travel, fixture_zones())
  expect_identical(leaf_classes(geo), leaf_classes(target_geo))
  expect_s3_class(geo$travel_time, "sf")
  expect_equal(nrow(geo$travel_time), 3 * 4)
  expect_identical(attr(geo$travel_time, "sf_column"), "geom")
})

# Real build -------------------------------------------------------------------

test_that("the 2023 workbook builds 527-zone tables in the 2017 schema", {
  skip_if(Sys.getenv("DATA_ROOT") == "", "DATA_ROOT is not set")
  workbook <- file.path(
    Sys.getenv("DATA_ROOT"),
    "odsp",
    "raw",
    "2023",
    "rev_190225",
    "Tabelas_Site_OD2023_REV_190225.xlsx"
  )
  skip_if_not(file.exists(workbook), "the 2023 workbook is not available")

  tables <- suppressMessages(read_travel_tables_2023())
  real <- build_pod_travel_tables_2023(tables)

  expect_identical(leaf_classes(real), leaf_classes(target))
  expect_equal(length(unique(real$travel_mode$mode$code_zone)), 527)
  expect_equal(length(unique(real$travel_motive$motive$code_zone)), 527)
  expect_equal(length(unique(real$travel_time$code_zone)), 527)
  expect_equal(nrow(real$travel_od$origin_destination), 527^2)
  expect_false(anyNA(real$travel_od$origin_destination))

  grand_total <- sum(tables$table_30$total)
  expect_equal(sum(real$travel_mode$mode$ntravel), grand_total)
  expect_equal(sum(real$travel_motive$motive$ntravel), grand_total)
  expect_equal(sum(real$travel_od$origin_destination$ntravel), grand_total)
})
