# Build the OD2023 spatial boundaries
#
# Cleans the raw OD2023 shapefiles (zones, districts, municipalities),
# reprojects to EPSG:4326, repairs the geometry on the sphere (s2), flags the
# expanded city centre ("centro expandido" / mini-anel), and joins the São
# Paulo district->region lookup. Adapted from the 2017 builder; the 2023 source
# shapefiles carry the same attribute names (NumeroZona, Area_ha_2, ...) and
# use EPSG:22523. The output matches the 2017 boundaries: MULTIPOLYGON
# geometry in a `geom` column and numeric code columns.
#
# Source this file, then call `build_shapes_2023()`. Sourcing has no side
# effects.

#' Remove Z dimension, reproject to 4326, repair on the sphere, cast to
#' MULTIPOLYGON
#'
#' Many source polygons have duplicate vertices or crossing edges that s2
#' rejects. `st_make_valid()` with s2 inverts several zones into near-global
#' polygons, so the repair uses `s2_rebuild()` with coordinates snapped to
#' 1e-7 degrees (about 1 cm), which survive the round trip back to WKB. A
#' second pass clears the few duplicates the first one leaves.
#' @keywords internal
#' @noRd
clean_geometry <- function(shp) {
  shp <- sf::st_zm(shp)
  shp <- sf::st_transform(shp, crs = 4326)

  as_geog <- function(x) {
    s2::s2_geog_from_wkb(sf::st_as_binary(x), check = FALSE)
  }
  snap <- s2::s2_options(
    snap = s2::s2_snap_precision(1e7),
    split_crossing_edges = TRUE
  )

  geom <- sf::st_geometry(shp)
  for (pass in 1:3) {
    rebuilt <- s2::s2_rebuild(as_geog(geom), options = snap)
    geom <- sf::st_cast(sf::st_as_sfc(rebuilt), "MULTIPOLYGON")
    sf::st_crs(geom) <- 4326
    if (all(s2::s2_is_valid(as_geog(geom)))) {
      break
    }
  }
  if (!all(s2::s2_is_valid(as_geog(geom)))) {
    cli::cli_abort("Some geometries are still invalid after repair.")
  }

  sf::st_set_geometry(shp, geom)
}

#' Build the OD2023 boundary layers
#'
#' @param sources Source paths from `od2023_sources()`.
#' @return A named list of `sf` objects: `zones`, `districts`, `municipalities`.
#' @keywords internal
#' @noRd
build_shapes_2023 <- function(sources = od2023_sources()) {
  # Repair and intersect on the sphere, whatever the caller's setting.
  s2_was <- suppressMessages(sf::sf_use_s2(TRUE))
  on.exit(suppressMessages(sf::sf_use_s2(s2_was)), add = TRUE)

  # The 2023 .dbf names are Latin-1, and the district layer ships without a
  # .cpg. Tell GDAL so it transcodes names to UTF-8 (else "Sé" etc. come back
  # as invalid UTF-8).
  st_read_latin1 <- function(x) {
    sf::st_read(
      file.path(sources$shapes, x),
      quiet = TRUE,
      options = "ENCODING=LATIN1"
    )
  }
  muni <- st_read_latin1("Municipios_2023.shp")
  dstr <- st_read_latin1("Distritos_2023_region.shp")
  zone <- st_read_latin1("Zonas_2023.shp")

  ## Municipalities ----
  muni <- clean_geometry(muni) |>
    dplyr::select(
      code_muni = NumeroMuni,
      name_muni = NomeMunici,
      code_muni_ibge = CD_IBGE,
      area_ha = Area_ha
    ) |>
    dplyr::mutate(dplyr::across(c(code_muni, code_muni_ibge), as.numeric))

  ## Districts ----
  dstr <- clean_geometry(dstr) |>
    dplyr::select(
      code_district = NumeroDist,
      name_district = NomeDistri,
      area_ha = Area_ha
    ) |>
    dplyr::mutate(code_district = as.numeric(code_district))

  ## Zones ----
  zone <- clean_geometry(zone) |>
    dplyr::select(
      code_zone = NumeroZona,
      name_zone = NomeZona,
      name_muni = NomeMunici,
      code_district = NumDistrit,
      name_district = NomeDistri,
      area_ha = Area_ha_2
    ) |>
    dplyr::mutate(dplyr::across(c(code_zone, code_district), as.numeric))

  # Take code_muni from the municipality layer: the zone shapefile codes zone
  # 485 (Tres Nascentes, Juquitiba) as municipality 80, which does not exist.
  muni_codes <- sf::st_drop_geometry(muni)[c("name_muni", "code_muni")]
  zone <- zone |>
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
    file.path(sources$cbd, "shapesMiniAnel.shp"),
    quiet = TRUE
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

  flag_cbd <- function(x) {
    hit <- lengths(sf::st_intersects(x, shrink_cbd)) > 0
    dplyr::mutate(x, is_cbd = as.integer(hit))
  }
  zone <- flag_cbd(zone)
  dstr <- flag_cbd(dstr)

  ## District -> region lookup (São Paulo only) ----
  district_regions <- readr::read_csv(sources$regions, show_col_types = FALSE)

  id_regions <- tibble::tribble(
    ~code_region , ~name_region   ,
               1 , "Centro"       ,
               2 , "Leste I"      ,
               3 , "Centro-Sul"   ,
               4 , "Centro-Oeste" ,
               5 , "Norte II"     ,
               6 , "Norte I"      ,
               7 , "Leste II"     ,
               8 , "Sul"          ,
               9 , "Oeste"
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
