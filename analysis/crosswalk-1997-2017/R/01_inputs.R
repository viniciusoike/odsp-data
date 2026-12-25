# 01. Zones, correspondences, sample points and census tracts --------------
# Reads the raw files and saves them as .rds for the next scripts:
#   zones.rds    zones of 1997, 2007 and 2017
#   pairs.rds    official pairs and polygon overlays of both correspondences
#   points.rds   2007 and 2017 records with the zone polygon they fall in
#   tracts.rds   2000 and 2010 census tracts with the zone they fall in
# Records without coordinates or outside the maps keep NA. The 1997 microdata
# has no coordinates, so that wave has no points.

source(here::here("analysis", "crosswalk-1997-2017", "R", "_common.R"))

# Zones ---------------------------------------------------------------------

read_zones <- function(wave) {
  folder <- c(
    "1997" = "od_1997/Mapas/Shape",
    "2007" = "od_2007/Mapas-OD2007/Shape-OD2007",
    "2017" = "od_2017/Mapas-OD2017/Shape-OD2017"
  )[[wave]]
  file <- c(
    "1997" = "Zonas1997_region.shp",
    "2007" = "Zonas2007_region.shp",
    "2017" = "Zonas_2017_region.shp"
  )[[wave]]

  zones <- sf::st_read(odsp_raw_dir("metro", folder, file), quiet = TRUE) |>
    sf::st_zm() |>
    sf::st_make_valid()
  names(zones)[1:3] <- c("code_zone", "name_zone", "code_muni")
  sf::st_crs(zones) <- crs_metro

  zones <- zones |>
    group_by(code_zone = as.numeric(code_zone)) |>
    summarise(
      name_zone = first(name_zone),
      code_muni = first(as.numeric(code_muni)),
      .groups = "drop"
    )
  zones$area <- as.numeric(sf::st_area(zones))
  return(zones)
}

zones <- lapply(setNames(waves, waves), read_zones)

# Official pairs ------------------------------------------------------------

# Metrô ships the 1997-2007 correspondence twice: a sheet of 50-row blocks in
# the 2007 folder and a long table in the 1997 folder. The 2017-2023 analysis
# already parses the first one. They differ only in 2007 zone 368, whose 1997
# zone is 372 in the first sheet and 375 in the second. The analysis uses the
# first one, and 02 reports what changes with the second.
pairs_1997 <- read.csv(here::here(
  "analysis",
  "crosswalk-2017-2023",
  "output",
  "correspondence_1997_2007.csv"
)) |>
  select(old = z1997, new = z2007)

pairs_1997_long <- readxl::read_excel(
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
  filter(grepl("^[0-9]+$", new)) |>
  mutate(across(everything(), as.numeric))

pairs_2007 <- read_corresp(path_corresp_2007()) |>
  select(old = code_zone_from, new = code_zone_to)

# Overlays ------------------------------------------------------------------

overlay <- function(old_wave, new_wave, pairs) {
  old <- select(zones[[old_wave]], old = code_zone, area_old = area)
  new <- select(zones[[new_wave]], new = code_zone, area_new = area)
  pieces <- suppressWarnings(sf::st_intersection(old, new))
  pieces$area <- as.numeric(sf::st_area(pieces))

  pieces <- pieces |>
    sf::st_drop_geometry() |>
    summarise(area = sum(area), .by = c(old, new, area_old, area_new)) |>
    filter(area > 0) |>
    mutate(
      share_old = area / area_old,
      share_new = area / area_new,
      share = pmax(share_old, share_new),
      is_listed = paste(old, new) %in% paste(pairs$old, pairs$new)
    )
  return(pieces)
}

pairs <- list(
  "1997-2007" = list(
    official = pairs_1997,
    official_long = pairs_1997_long,
    pieces = overlay("1997", "2007", pairs_1997)
  ),
  "2007-2017" = list(
    official = pairs_2007,
    pieces = overlay("2007", "2017", pairs_2007)
  )
)

# Sample points -------------------------------------------------------------

read_points <- function(wave) {
  folder <- c(
    "2007" = "od_2007/Banco de Dados-OD2007/OD_2007_v2d.sav",
    "2017" = "od_2017/Banco de Dados-OD2017/OD_2017_v1.sav"
  )[[wave]]
  records <- haven::read_sav(odsp_raw_dir("metro", folder)) |>
    haven::zap_labels()
  names(records) <- tolower(names(records))

  people <- filter(records, !duplicated(id_pess))
  # Metrô's job totals count the first and the second job of each person.
  jobs <- bind_rows(
    select(
      people,
      id_dom,
      zone = zonatra1,
      x = co_tr1_x,
      y = co_tr1_y,
      w = fe_pess
    ),
    select(
      people,
      id_dom,
      zone = zonatra2,
      x = co_tr2_x,
      y = co_tr2_y,
      w = fe_pess
    )
  )
  points <- bind_rows(
    residents = people |>
      select(id_dom, zone = zona, x = co_dom_x, y = co_dom_y, w = fe_pess),
    jobs = jobs,
    trips = records |>
      select(id_dom, zone = zona_o, x = co_o_x, y = co_o_y, w = fe_via),
    .id = "measure"
  ) |>
    mutate(zone = as.numeric(zone)) |>
    filter(zone %in% zones[[wave]]$code_zone, w > 0)

  has_xy <- !is.na(points$x) & !is.na(points$y) & points$x > 0
  located <- sf::st_as_sf(
    points[has_xy, ],
    coords = c("x", "y"),
    crs = crs_metro
  )
  for (k in waves) {
    column <- paste0("in_", k)
    points[[column]] <- NA_real_
    points[[column]][has_xy] <- locate(located, zones[[k]])
  }
  return(points)
}

points <- lapply(c("2007" = "2007", "2017" = "2017"), read_points)

# Census tracts -------------------------------------------------------------

read_tract_points <- function(year) {
  variable <- c("2000" = "Var12", "2010" = "V002")[[as.character(year)]]
  tracts <- geobr::read_census_tract(
    year = year,
    code_tract = "SP",
    simplified = TRUE,
    showProgress = FALSE
  )
  population <- censobr::read_tracts(year, "Basico", showProgress = FALSE) |>
    select(code_tract, residents = all_of(variable)) |>
    collect() |>
    mutate(across(everything(), as.character))

  tracts <- tracts |>
    transmute(code_tract = as.character(code_tract)) |>
    left_join(population, by = "code_tract", relationship = "one-to-one") |>
    sf::st_transform(crs_metro)
  region <- sf::st_as_sfc(sf::st_bbox(zones[["2017"]]))
  tracts <- tracts[lengths(sf::st_intersects(tracts, region)) > 0, ]
  center <- suppressWarnings(
    sf::st_point_on_surface(sf::st_geometry(tracts))
  )

  res <- data.frame(residents = coalesce(as.numeric(tracts$residents), 0))
  for (k in waves) {
    res[[paste0("in_", k)]] <- locate(center, zones[[k]])
  }
  return(res)
}

tracts <- lapply(c("2000" = 2000, "2010" = 2010), read_tract_points)

# Outputs -------------------------------------------------------------------

saveRDS(zones, out_path("zones.rds"))
saveRDS(pairs, out_path("pairs.rds"))
saveRDS(points, out_path("points.rds"))
saveRDS(tracts, out_path("tracts.rds"))
