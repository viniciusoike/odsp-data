# Build the OD2023 curated artifacts
# Run from the odsp-data repo root:  Rscript build/run_2023.R
#
# Produces the 2023 counterparts of the 2017 zone-table artifacts, in the same
# schema, so `read_od_table(year = 2023)` matches 2017 column-for-column:
#   data/tbl_pod_2023.csv.gz  — curated zone table
#   data/geo_pod_2023.rds     — same, joined to the 2023 zone geometry (sf)
#
# Requires the 2023 source files under data-raw/2023 (see README) plus the build
# packages: readxl, officer, janitor, dplyr, tidyr, purrr, stringr, stringi,
# tibble, here, cli, sf, readr, vroom, rlang.
#
# NOT YET DONE: travel tables. The 2023 travel site tables (Tab16-23 + the
# origin x destination matrices Tab24-30) do not map 1:1 onto the 2017
# microdata-derived travel list (motive/mode/od/time); that mapping is a
# separate editorial pass. This script emits the zone table only.

`%||%` <- rlang::`%||%`

source(here::here("build", "build_pod_tables_2023.R"))
source(here::here("build", "shapes_2023.R"))
source(here::here("build", "aggregate_2023.R"))

# Build --------------------------------------------------------------------

cli::cli_h1("OD2023 curated build")

tables <- build_pod_tables_2023()
shapes <- build_shapes_2023()
zones  <- shapes$zones

curated <- aggregate_pod_tables_2023(tables, zones)

# Join to zone identity/geometry -------------------------------------------
# Identity columns (code_zone .. code_region) come from the zones layer, so the
# column order matches the 2017 artifact: zone attributes first, then topics.

tbl_pod_2023 <- sf::st_drop_geometry(zones) |>
  dplyr::left_join(curated, by = "code_zone")

geo_pod_2023 <- zones |>
  dplyr::left_join(curated, by = "code_zone")

# Write --------------------------------------------------------------------

dir.create(here::here("data"), showWarnings = FALSE)
vroom::vroom_write(tbl_pod_2023, here::here("data", "tbl_pod_2023.csv.gz"))
readr::write_rds(geo_pod_2023, here::here("data", "geo_pod_2023.rds"), compress = "gz")

cli::cli_alert_success(
  "Wrote {.file data/tbl_pod_2023.csv.gz} and {.file data/geo_pod_2023.rds} \\
   ({nrow(tbl_pod_2023)} zones x {ncol(tbl_pod_2023)} cols)."
)

# Next:
#  - build the 2023 travel tables (see note above),
#  - `Rscript build/manifest.R` (extend it for the 2023 assets) and paste into
#    od_data_manifest() in odsp's R/cache.R,
#  - upload data/*_2023.* to a `data-2023` Release,
#  - teach odsp's od_available_years() / cache manifest about 2023.
