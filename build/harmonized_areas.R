# Build the areas that make the 1997 and 2007 zones comparable
# Run from the odsp-data repo root:
#   Rscript build/harmonized_areas.R [out_dir]
#
# Writes data/harmonized_areas_1997_2007.csv.gz, tab-delimited like the other
# .csv.gz artifacts: one row per zone and year (389 zones of 1997 and 460 of
# 2007), with the area of each zone.
#
# Boundaries moved between 1997 and 2007 in ways that Metrô's correspondence
# does not list. The areas join the 1997 zones that exchanged at least 5% of
# the residents, jobs or trips of either zone. 165 zones join 63 areas and the
# other 224 stay alone. Every zone lies in one area, so totals only need a sum.
#
# analysis/crosswalk-1997-2017/ chooses the groups and measures the error that
# remains. This script reads two committed files, merged_areas_1997_2007.csv from
# that analysis and correspondence_1997_2007.csv from
# analysis/crosswalk-2017-2023/. To check the groups against the raw data, run
# analysis/crosswalk-1997-2017/run.R, which computes them again and compares.
#
# Requires: sf, dplyr, vroom, here, cli, and the raw maps of 1997 and 2007.

#' Build the zone to area table
#'
#' @param merged Area of each 1997 zone (`code_zone`, `code_area`).
#' @param pairs Metrô's 1997-2007 correspondence (`old`, `new`).
#' @param zones_1997,zones_2007 Zones of each map (`code_zone`, `name_zone`).
#' @return A tibble with `year`, `code_zone`, `name_zone`, `code_area` and
#'   `is_merged`, `TRUE` when the area has more than one 1997 zone.
#' @keywords internal
#' @noRd
build_harmonized_areas <- function(merged, pairs, zones_1997, zones_2007) {
  stopifnot(
    "every 1997 zone has an area" = setequal(
      merged$code_zone,
      zones_1997$code_zone
    ),
    "every 2007 zone has one 1997 zone" = setequal(
      pairs$new,
      zones_2007$code_zone
    ) &&
      !anyDuplicated(pairs$new),
    "every 1997 zone has a 2007 zone" = setequal(
      pairs$old,
      zones_1997$code_zone
    )
  )
  area_of <- \(zone) merged$code_area[match(zone, merged$code_zone)]
  merged_areas <- unique(merged$code_area[duplicated(merged$code_area)])

  dplyr::bind_rows(
    dplyr::mutate(
      zones_1997,
      year = 1997L,
      code_area = area_of(code_zone)
    ),
    dplyr::mutate(
      zones_2007,
      year = 2007L,
      code_area = area_of(pairs$old[match(code_zone, pairs$new)])
    )
  ) |>
    tibble::as_tibble() |>
    dplyr::mutate(is_merged = code_area %in% merged_areas) |>
    dplyr::select(year, code_zone, name_zone, code_area, is_merged) |>
    dplyr::arrange(year, code_zone)
}

# Codes and names of the zones on one of Metrô's maps.
read_zone_names <- function(...) {
  zones <- sf::st_read(odsp_raw_dir("metro", ...), quiet = TRUE) |>
    sf::st_drop_geometry()
  names(zones)[1:2] <- c("code_zone", "name_zone")
  # A zone can have more than one polygon.
  zones |>
    dplyr::transmute(code_zone = as.numeric(code_zone), name_zone) |>
    dplyr::distinct(code_zone, .keep_all = TRUE)
}

# Build ------------------------------------------------------------------

if (sys.nframe() == 0L) {
  source(here::here("build", "raw_dir.R"))

  args <- commandArgs(trailingOnly = TRUE)
  out_dir <- if (length(args) >= 1) args[[1]] else here::here("data")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  merged <- utils::read.csv(here::here(
    "analysis",
    "crosswalk-1997-2017",
    "output",
    "merged_areas_1997_2007.csv"
  ))
  pairs <- utils::read.csv(here::here(
    "analysis",
    "crosswalk-2017-2023",
    "output",
    "correspondence_1997_2007.csv"
  ))

  areas <- build_harmonized_areas(
    merged = dplyr::select(
      merged,
      code_zone = code_zone_1997,
      code_area = area_5pct
    ),
    pairs = dplyr::select(pairs, old = z1997, new = z2007),
    zones_1997 = read_zone_names(
      "od_1997",
      "Mapas",
      "Shape",
      "Zonas1997_region.shp"
    ),
    zones_2007 = read_zone_names(
      "od_2007",
      "Mapas-OD2007",
      "Shape-OD2007",
      "Zonas2007_region.shp"
    )
  )

  path <- file.path(out_dir, "harmonized_areas_1997_2007.csv.gz")
  vroom::vroom_write(areas, path)
  cli::cli_alert_success("Wrote {.file {path}} ({nrow(areas)} rows).")
}
