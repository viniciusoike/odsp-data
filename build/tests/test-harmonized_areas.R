# Checks data/harmonized_areas_1997_2007.csv.gz and its builder.

source(here::here("build", "raw_dir.R"))
source(here::here("build", "crosswalk.R"))
source(here::here("build", "harmonized_areas.R"))

read_areas <- function() {
  path <- here::here("data", "harmonized_areas_1997_2007.csv.gz")
  return(vroom::vroom(path, show_col_types = FALSE))
}

# Zone rows of Metrô's Table 1, up to the last zone of the region.
read_table_1 <- function(...) {
  raw <- readxl::read_excel(
    odsp_raw_dir("metro", ...),
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  )[, c(1, 5)] |>
    setNames(c("code_zone", "pop"))
  raw <- raw[grepl("^[0-9]+$", raw$code_zone), ]
  return(dplyr::mutate(raw, dplyr::across(dplyr::everything(), as.numeric)))
}

# Builder --------------------------------------------------------------------

test_that("each zone takes the area of its 1997 zone", {
  # 1997 zones 1 and 2 are merged; zone 3 stays alone and splits in 2007.
  merged <- data.frame(code_zone = 1:3, code_area = c(1, 1, 3))
  pairs <- data.frame(old = c(1, 2, 3, 3), new = c(10, 20, 30, 31))
  zones_1997 <- data.frame(code_zone = 1:3, name_zone = c("A", "B", "C"))
  zones_2007 <- data.frame(
    code_zone = c(10, 20, 30, 31),
    name_zone = c("A", "B", "C1", "C2")
  )
  build <- \(m = merged, p = pairs) {
    build_harmonized_areas(m, p, zones_1997, zones_2007)
  }

  areas <- build()
  expect_named(
    areas,
    c("year", "code_zone", "name_zone", "code_area", "is_merged")
  )
  expect_equal(areas$year, rep(c(1997, 2007), c(3, 4)))
  expect_equal(areas$code_area, c(1, 1, 3, 1, 1, 3, 3))
  # A zone that only splits is not merged: its 1997 detail survives.
  expect_equal(areas$is_merged, c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE, FALSE))

  expect_error(build(p = pairs[-3, ]), "every 2007 zone")
  expect_error(build(m = merged[-1, ]), "every 1997 zone")
})

# File -----------------------------------------------------------------------

test_that("every zone of both years has one area", {
  areas <- read_areas()
  expect_false(anyNA(areas))
  expect_false(anyDuplicated(areas[c("year", "code_zone")]) > 0)
  expect_setequal(areas$code_zone[areas$year == 1997], 1:389)
  expect_setequal(areas$code_zone[areas$year == 2007], 1:460)
  # Both years cover the same areas.
  expect_setequal(
    areas$code_area[areas$year == 1997],
    areas$code_area[areas$year == 2007]
  )
})

test_that("the file is the reviewed one and the build reproduces it", {
  # A wrong area in the committed groups can still pass the other checks.
  # Change this md5 only after rerunning analysis/crosswalk-1997-2017/run.R.
  file <- "harmonized_areas_1997_2007.csv.gz"
  md5 <- "22fab412834b58cde6efe102f3538ed6"
  expect_equal(unname(tools::md5sum(here::here("data", file))), md5)

  out_dir <- withr::local_tempdir()
  callr::rscript(
    here::here("build", "harmonized_areas.R"),
    cmdargs = out_dir,
    wd = here::here(),
    show = FALSE
  )
  expect_equal(unname(tools::md5sum(file.path(out_dir, file))), md5)
})

test_that("165 zones of 1997 join 63 areas and 224 stay alone", {
  old <- read_areas() |> dplyr::filter(year == 1997)
  size <- table(old$code_area)
  expect_length(size, 287)
  expect_equal(sum(size > 1), 63)
  expect_equal(sum(size[size > 1]), 165)
  expect_equal(old$is_merged, as.vector(size[as.character(old$code_area)] > 1))
  # The area code is the smallest 1997 code in the area.
  smallest <- tapply(old$code_zone, old$code_area, min)
  expect_equal(as.vector(smallest), as.numeric(names(smallest)))
})

test_that("2007 zones follow Metrô's correspondence", {
  # Metrô's second file is an independent copy of the pairs. It differs only in
  # 2007 zone 368, which the first file puts in 372 (see the analysis README).
  second <- readxl::read_excel(
    odsp_raw_dir(
      "metro",
      "od_1997",
      "Banco de Dados",
      "Domiciliar",
      "corresp_zonasOD2007e1997.xls"
    ),
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  )[, 1:2] |>
    setNames(c("new", "old")) |>
    dplyr::filter(grepl("^[0-9]+$", new)) |>
    dplyr::mutate(dplyr::across(dplyr::everything(), as.numeric))
  second$old[second$new == 368] <- 372

  areas <- read_areas()
  area_1997 <- areas[areas$year == 1997, ]
  area_2007 <- areas[areas$year == 2007, ]
  parent <- second$old[match(area_2007$code_zone, second$new)]
  expect_equal(
    area_2007$code_area,
    area_1997$code_area[match(parent, area_1997$code_zone)]
  )
})

test_that("merged areas are contiguous on the 1997 map", {
  map <- sf::st_read(
    odsp_raw_dir("metro", "od_1997", "Mapas", "Shape", "Zonas1997_region.shp"),
    quiet = TRUE
  )
  map <- sf::st_set_crs(sf::st_make_valid(sf::st_zm(map)), 22523)
  names(map)[1] <- "code_zone"
  areas <- read_areas() |> dplyr::filter(year == 1997, is_merged)

  # Closing gaps of 1 m between zones, each area is a single polygon.
  parts <- vapply(
    split(areas$code_zone, areas$code_area),
    \(codes) {
      shape <- sf::st_geometry(map[as.numeric(map$code_zone) %in% codes, ])
      shape <- sf::st_union(sf::st_buffer(shape, 1))
      zone_parts <- lengths(sf::st_intersects(
        sf::st_cast(shape, "POLYGON"),
        sf::st_geometry(map[as.numeric(map$code_zone) %in% codes, ])
      ))
      return(max(zone_parts) >= length(codes))
    },
    logical(1)
  )
  expect_true(all(parts))
})

test_that("1997 and 2007 totals survive the areas", {
  areas <- read_areas()
  tables <- list(
    "1997" = read_table_1("od_1997", "Tabelas", "Tab01_OD97.xls"),
    "2007" = read_table_1("od_2007", "Tabelas-OD2007", "Tab01_OD2007.xlsx")
  )
  for (wave in names(tables)) {
    raw <- tables[[wave]]
    joined <- dplyr::inner_join(
      raw,
      areas[areas$year == as.numeric(wave), ],
      by = "code_zone",
      relationship = "one-to-one"
    )
    by_area <- dplyr::summarise(joined, pop = sum(pop), .by = code_area)
    expect_equal(nrow(by_area), 287)
    expect_equal(sum(by_area$pop), sum(raw$pop))
  }
  # Regional totals printed in Metrô's tables.
  expect_equal(round(sum(tables[["1997"]]$pop)), 16792421)
  expect_equal(round(sum(tables[["2007"]]$pop)), 19534620)
})
