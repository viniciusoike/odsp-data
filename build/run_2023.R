# Build the OD2023 curated artifacts
# Run from the odsp-data repo root:
#   Rscript build/run_2023.R [workbook] [out_dir]
#
# Produces the 2023 counterparts of the 2017 zone-table artifacts, in the same
# schema, so `read_od_table(year = 2023)` matches 2017 column-for-column:
#   data/tbl_pod_2023.csv.gz  — curated zone table
#   data/geo_pod_2023.rds     — same, joined to the 2023 zone geometry (sf)
#   data/zones_2023.rds, data/districts_2023.rds, data/cities_2023.rds
#                             — the 2023 boundaries served by odsp's
#                               read_od_zones/districts/municipalities()
#   data/tbl_pod_travel_2023.rds — travel tables (motive, mode, od, time)
#   data/geo_pod_travel_2023.rds — same, travel_time joined to zone geometry
#
# Reads Metrô's revised package of 19/02/2025 (see build/sources_2023.R and
# build/README.md). The optional `workbook` argument swaps in another
# site-table workbook, e.g. the superseded 070225 file, and `out_dir` writes
# elsewhere than data/, so a build can be compared without overwriting the artifacts.
#
# Requires the build packages: readxl, officer, janitor, dplyr, tidyr, purrr,
# stringr, stringi, tibble, here, cli, sf, readr, vroom, rlang, haven.
#
# The travel tables come from Tab21 (mode), Tab23 (motive), Tab30 (OD matrix)
# and the trip microdata (travel time); see build_pod_travel_tables_2023.R.
# Requires haven to read the microdata.

`%||%` <- rlang::`%||%`

source(here::here("build", "build_pod_tables_2023.R"))
source(here::here("build", "shapes_2023.R"))
source(here::here("build", "aggregate_2023.R"))
source(here::here("build", "build_pod_travel_tables_2023.R"))

args <- commandArgs(trailingOnly = TRUE)
workbook <- if (length(args) >= 1 && nzchar(args[[1]])) {
  normalizePath(args[[1]], mustWork = TRUE)
}
out_dir <- if (length(args) >= 2) args[[2]] else here::here("data")
sources <- od2023_sources(workbook = workbook)

# Build --------------------------------------------------------------------

cli::cli_h1("OD2023 curated build")
cli::cli_alert_info("Workbook: {.file {basename(sources$workbook)}}")

tables <- build_pod_tables_2023(sources)
shapes <- build_shapes_2023(sources)
zones <- shapes$zones

curated <- aggregate_pod_tables_2023(tables, zones)
travel <- build_pod_travel_tables_2023(tables, read_trips(sources$microdata))
geo_travel <- geo_pod_travel_2023(travel, zones)

# Join to zone identity/geometry -------------------------------------------
# Identity columns (code_zone .. code_region) come from the zones layer, so the
# column order matches the 2017 artifact: zone attributes first, then topics.

tbl_pod_2023 <- sf::st_drop_geometry(zones) |>
  dplyr::left_join(curated, by = "code_zone")

geo_pod_2023 <- zones |>
  dplyr::left_join(curated, by = "code_zone")

# Write --------------------------------------------------------------------

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
vroom::vroom_write(tbl_pod_2023, file.path(out_dir, "tbl_pod_2023.csv.gz"))
write_rds <- function(x, file, compress = "xz") {
  readr::write_rds(x, file.path(out_dir, file), compress = compress)
}
write_rds(geo_pod_2023, "geo_pod_2023.rds", compress = "gz")
write_rds(shapes$zones, "zones_2023.rds")
write_rds(shapes$districts, "districts_2023.rds")
write_rds(shapes$municipalities, "cities_2023.rds")
write_rds(travel, "tbl_pod_travel_2023.rds", compress = "gz")
write_rds(geo_travel, "geo_pod_travel_2023.rds", compress = "gz")

cli::cli_alert_success(
  "Wrote the 2023 artifacts to {.file {out_dir}} \\
   ({nrow(tbl_pod_2023)} zones x {ncol(tbl_pod_2023)} cols)."
)

# Next:
#  - `Rscript build/validate_2023.R` to check the artifacts,
#  - `Rscript build/crosswalk.R` to rebuild the 2017 <-> 2023 zone crosswalk,
#  - `Rscript build/manifest.R` and paste into od_data_manifest() in odsp's
#    R/cache.R,
#  - upload the data/*_2023.* files to the `data-2023` Release.
