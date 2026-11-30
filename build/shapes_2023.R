# Build the OD2023 spatial boundaries
#
# Cleans the raw OD2023 shapefiles (zones, districts, municipalities), reprojects
# to EPSG:4326, flags the expanded city centre ("centro expandido" / mini-anel),
# and joins the São Paulo district->region lookup. Adapted from the 2017 builder;
# the 2023 source shapefiles carry the same attribute names (NumeroZona,
# Area_ha_2, ...) but live under data-raw/2023/Shape and use EPSG:22523.
#
# Source this file, then call `build_shapes_2023()`.

library(sf)
library(dplyr)
sf::sf_use_s2(FALSE)

#' Remove Z dimension, reproject to 4326, repair geometries
#' @keywords internal
#' @noRd
clean_geometry <- function(shp) {
  shp <- sf::st_zm(shp)
  shp <- sf::st_transform(shp, crs = 4326)
  sf::st_make_valid(shp)
}

#' Build the OD2023 boundary layers
#'
#' @param dir_2023 Directory holding the 2023 source files.
#' @param dir_cbd Directory holding the expanded-centre shapefile.
#' @param path_regions CSV mapping district names to São Paulo regions.
#' @return A named list of `sf` objects: `zones`, `districts`, `municipalities`.
#' @keywords internal
#' @noRd
build_shapes_2023 <- function(dir_2023 = here::here("data-raw", "2023"),
                              dir_cbd = here::here("data-raw", "shapesMiniAnel"),
                              path_regions = here::here("data-raw", "district_regions.csv")) {

  shape_dir <- file.path(dir_2023, "Shape")

  # The 2023 shapefiles ship without a .cpg; the .dbf names are Latin-1. Tell
  # GDAL so it transcodes zone/municipality names to UTF-8 (else "Sé" etc. come
  # back as invalid UTF-8).
  st_read_latin1 <- function(x) {
    sf::st_read(file.path(shape_dir, x), quiet = TRUE, options = "ENCODING=LATIN1")
  }
  muni <- st_read_latin1("Municipios_2023.shp")
  dstr <- st_read_latin1("Distritos_2023_region.shp")
  zone <- st_read_latin1("Zonas_2023.shp")

  ## Municipalities ----
  muni <- clean_geometry(muni)
  muni <- muni |>
    dplyr::rename(
      code_muni = NumeroMuni,
      name_muni = NomeMunici,
      code_muni_ibge = CD_IBGE,
      area_ha = Area_ha
    )

  ## Districts ----
  dstr <- clean_geometry(dstr)
  dstr <- dstr |>
    dplyr::rename(
      code_district = NumeroDist,
      name_district = NomeDistri,
      area_ha = Area_ha
    )

  ## Zones ----
  zone <- clean_geometry(zone)
  zone <- zone |>
    dplyr::rename(
      code_zone = NumeroZona,
      name_zone = NomeZona,
      code_muni = NumeroMuni,
      name_muni = NomeMunici,
      code_district = NumDistrit,
      name_district = NomeDistri,
      area_ha = Area_ha_2
    )

  # Take code_muni from the municipality layer: the zone shapefile codes zone
  # 485 (Tres Nascentes, Juquitiba) as municipality 80, which does not exist.
  muni_codes <- sf::st_drop_geometry(muni)[c("name_muni", "code_muni")]
  zone <- zone |>
    dplyr::select(-code_muni) |>
    dplyr::left_join(muni_codes, by = "name_muni") |>
    dplyr::relocate(code_muni, .before = name_muni)
  if (anyNA(zone$code_muni)) {
    cli::cli_abort("Some zones did not match a municipality by name.")
  }

  # Districts carry their municipality, as in the 2017 boundaries.
  district_muni <- sf::st_drop_geometry(zone) |>
    dplyr::distinct(code_district, code_muni, name_muni)
  if (anyDuplicated(district_muni$code_district)) {
    cli::cli_abort("Some districts span more than one municipality.")
  }
  dstr <- dstr |>
    dplyr::left_join(district_muni, by = "code_district") |>
    dplyr::relocate(code_muni, name_muni, .after = area_ha)

  ## Expanded city centre (CBD) flag ----
  centro_expandido <- sf::st_read(
    file.path(dir_cbd, "shapesMiniAnel.shp"), quiet = TRUE
  )
  centro_expandido <- centro_expandido |>
    dplyr::select(-dplyr::everything()) |>
    dplyr::mutate(is_cbd = 1) |>
    sf::st_make_valid()

  # Shrink the CBD slightly so partially-overlapping border zones are not flagged
  shrink_cbd <- centro_expandido |>
    sf::st_transform(crs = 32722) |>
    sf::st_buffer(dist = -500) |>
    sf::st_transform(crs = 4326) |>
    sf::st_make_valid()

  zone <- sf::st_join(zone, shrink_cbd) |> sf::st_make_valid()
  zone <- dplyr::mutate(zone, is_cbd = ifelse(is.na(is_cbd), 0L, 1L))

  dstr <- sf::st_join(dstr, shrink_cbd) |> sf::st_make_valid()
  dstr <- dplyr::mutate(dstr, is_cbd = ifelse(is.na(is_cbd), 0L, 1L))

  ## District -> region lookup (São Paulo only) ----
  district_regions <- readr::read_csv(path_regions, show_col_types = FALSE)

  id_regions <- tibble::tribble(
    ~code_region, ~name_region,
    1, "Centro",
    2, "Leste I",
    3, "Centro-Sul",
    4, "Centro-Oeste",
    5, "Norte II",
    6, "Norte I",
    7, "Leste II",
    8, "Sul",
    9, "Oeste"
  )

  district_regions <- district_regions |>
    dplyr::mutate(
      region_simplified = stringr::str_replace(name_region, "( )|(-)", "_"),
      region_simplified = stringr::str_to_lower(region_simplified)
    ) |>
    dplyr::left_join(id_regions, by = "name_region")

  zone <- dplyr::left_join(zone, district_regions, by = "name_district")
  dstr <- dplyr::left_join(dstr, district_regions, by = "name_district")

  # Name the geometry column `geom`, as in the 2017 boundaries and artifacts.
  layers <- list(zones = zone, districts = dstr, municipalities = muni)
  lapply(layers, \(x) sf::st_set_geometry(x, "geom"))
}
