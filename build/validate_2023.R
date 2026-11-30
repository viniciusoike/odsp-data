# Validate the OD2023 curated artifacts
# Run from the odsp-data repo root, after build/run_2023.R:
#   Rscript build/validate_2023.R [data_dir] [workbook]
#
# `data_dir` defaults to data/ and `workbook` to the REV workbook in
# build/sources_2023.R. Pass both to check a build made from another
# workbook, e.g. the superseded 070225 file.
#
# Checks the zone table against the "Total RMSP" rows of the workbook, the
# per-zone plausibility of households, families and income, the agreement
# with 2017 for zones of the same name, the zone -> district -> municipality
# structure, the share units, the boundary geometry, and the schema against
# the 2017 artifact. Reports every failed check, then aborts if any failed.

# Setup ------------------------------------------------------------------------

`%||%` <- rlang::`%||%`
source(here::here("build", "sources_2023.R"))

args <- commandArgs(trailingOnly = TRUE)
data_dir <- if (length(args) >= 1 && nzchar(args[[1]])) {
  args[[1]]
} else {
  here::here("data")
}
workbook <- if (length(args) >= 2 && nzchar(args[[2]])) args[[2]]
sources <- od2023_sources(workbook = workbook)

cli::cli_h1("OD2023 validation")
cli::cli_alert_info("Artifacts: {.file {data_dir}}")
cli::cli_alert_info("Workbook: {.file {basename(sources$workbook)}}")

read_tbl <- function(path) vroom::vroom(path, show_col_types = FALSE)

tbl <- read_tbl(file.path(data_dir, "tbl_pod_2023.csv.gz"))
geo <- readr::read_rds(file.path(data_dir, "geo_pod_2023.rds"))
boundaries <- list(
  zones = readr::read_rds(file.path(data_dir, "zones_2023.rds")),
  districts = readr::read_rds(file.path(data_dir, "districts_2023.rds")),
  municipalities = readr::read_rds(file.path(data_dir, "cities_2023.rds"))
)
tbl_2017 <- read_tbl(here::here("data", "tbl_pod.csv.gz"))
geo_2017 <- readr::read_rds(here::here("data", "geo_pod.rds"))

failures <- character()

check <- function(ok, label) {
  if (isTRUE(ok)) {
    cli::cli_alert_success(label)
  } else {
    cli::cli_alert_danger(label)
    failures <<- c(failures, label)
  }
}

# Read the "Total RMSP" row of a site table, by column position.
read_total_rmsp <- function(sheet) {
  x <- suppressMessages(readxl::read_excel(
    sources$workbook,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  ))
  row <- which(toupper(x[[1]]) == "TOTAL RMSP")
  suppressWarnings(as.numeric(unlist(x[row, ])))
}

spearman <- function(x, y) stats::cor(x, y, method = "spearman")

# Zones Metrô surveyed; the others have no household data.
surveyed <- tbl[!is.na(tbl$hh), ]

# Schema -----------------------------------------------------------------------

cli::cli_h2("Schema")

col_classes <- function(x) {
  vapply(sf::st_drop_geometry(x), \(col) class(col)[1], "")
}

check(nrow(tbl) == 527L, "527 zones")
check(!anyDuplicated(tbl$code_zone), "code_zone is unique")
check(identical(names(tbl), names(tbl_2017)), "column names match 2017")
check(
  identical(col_classes(tbl), col_classes(tbl_2017)),
  "column types match 2017"
)
check(inherits(geo, "sf"), "geo artifact is sf")
check(identical(names(geo), names(geo_2017)), "geo column names match 2017")
check(
  identical(col_classes(geo), col_classes(geo_2017)),
  "geo column types match 2017"
)
check(sf::st_crs(geo) == sf::st_crs(4326), "geo CRS is EPSG:4326")

# Published totals -------------------------------------------------------------

cli::cli_h2("Totals against the published Total RMSP rows")

tab1 <- read_total_rmsp("Tab1")
published <- c(
  hh = tab1[3],
  fami = tab1[4],
  pop = tab1[5],
  jobs = tab1[7],
  cars = tab1[8]
)
table_total <- vapply(names(published), \(v) sum(tbl[[v]], na.rm = TRUE), 0)
sp_total <- vapply(
  names(published),
  \(v) sum(tbl[[v]][tbl$code_muni == 36], na.rm = TRUE),
  0
)

totals <- data.frame(
  variable = names(published),
  published_rmsp = round(published),
  table_rmsp = round(table_total),
  table_sao_paulo = round(sp_total),
  row.names = NULL
)
print(totals)

for (v in names(published)) {
  check(
    abs(table_total[[v]] / published[[v]] - 1) < 1e-9,
    paste(v, "sums to the published RMSP total")
  )
}

check(
  abs(
    sum(tbl$total_young + tbl$total_adult + tbl$total_elder, na.rm = TRUE) -
      published[["pop"]]
  ) <
    1e-3,
  "age groups sum to the population"
)
educ <- c(
  "total_educ_analf",
  "total_educ_fund",
  "total_educ_medio",
  "total_educ_superior"
)
check(
  abs(sum(as.matrix(tbl[educ]), na.rm = TRUE) - published[["pop"]]) < 1e-3,
  "education groups sum to the population (all ages)"
)

# Per-zone plausibility --------------------------------------------------------

cli::cli_h2("Per-zone plausibility (surveyed zones)")

# Surveyed zones allowed outside the people-per-household band, with a reason.
# None so far in the REV workbook.
pop_hh_exceptions <- tibble::tibble(
  code_zone = numeric(),
  reason = character()
)

pop_hh <- surveyed$pop / surveyed$hh
out_of_band <- surveyed$code_zone[
  (pop_hh < 1.5 | pop_hh > 5) &
    !surveyed$code_zone %in% pop_hh_exceptions$code_zone
]
check(
  length(out_of_band) == 0,
  sprintf(
    "people per household is between 1.5 and 5 (%d zones outside)",
    length(out_of_band)
  )
)

fami_hh <- surveyed$fami / surveyed$hh
check(
  all(fami_hh >= 1 & fami_hh <= 1.3),
  sprintf(
    "families per household is between 1 and 1.3 (%d zones outside)",
    sum(fami_hh < 1 | fami_hh > 1.3)
  )
)

check(
  all(surveyed$income_pc <= surveyed$income_avg, na.rm = TRUE),
  sprintf(
    "per-capita income does not exceed mean family income (%d zones exceed)",
    sum(surveyed$income_pc > surveyed$income_avg, na.rm = TRUE)
  )
)

rho <- spearman(surveyed$pop, surveyed$hh)
check(
  rho > 0.9,
  sprintf("Spearman(pop, hh) over all zones is %.3f (> 0.9)", rho)
)

# A misaligned block of rows shows up as a low correlation in that block.
block <- cut(surveyed$code_zone, breaks = seq(0, 600, by = 100))
rho_block <- vapply(
  split(seq_len(nrow(surveyed)), block, drop = TRUE),
  \(i) spearman(surveyed$pop[i], surveyed$hh[i]),
  0
)
check(
  all(rho_block > 0.9),
  sprintf(
    "Spearman(pop, hh) by block of 100 zones is above 0.9 (min %.3f)",
    min(rho_block)
  )
)

# Unsurveyed zones: no household data, so every resident-based column is NA.
# Jobs, school enrollment and trips come from other sources and are kept.
not_surveyed <- is.na(tbl$hh)
check(
  sum(not_surveyed) == 35L,
  sprintf("35 zones were not surveyed (found %d)", sum(not_surveyed))
)
identity_cols <- names(tbl)[1:11]
household_cols <- setdiff(
  names(tbl),
  c(
    identity_cols,
    "jobs",
    "jobs_density",
    grep("_jobs_", names(tbl), value = TRUE)
  )
)
not_na <- household_cols[vapply(
  household_cols,
  \(v) any(!is.na(tbl[[v]][not_surveyed])),
  TRUE
)]
check(
  length(not_na) == 0,
  sprintf(
    "household-based columns are NA in unsurveyed zones (not NA: %s)",
    if (length(not_na) == 0) "none" else paste(not_na, collapse = ", ")
  )
)
check(
  all(!is.na(tbl$jobs[not_surveyed])),
  "jobs are kept in unsurveyed zones"
)

# Agreement with 2017 ----------------------------------------------------------

cli::cli_h2("Agreement with 2017, zones matched by municipality and name")

# Zones were redrawn for 2023, so match by name within a municipality and keep
# only names that are unique in both years.
zone_key <- function(x) paste(x$name_muni, x$name_zone)
unique_keys <- function(x) {
  k <- zone_key(x)
  k[!k %in% k[duplicated(k)]]
}
keys <- intersect(unique_keys(tbl), unique_keys(tbl_2017))
with_key <- function(x) {
  x$key <- zone_key(x)
  x[x$key %in% keys, ]
}
matched <- dplyr::inner_join(
  with_key(tbl_2017),
  with_key(tbl),
  by = "key",
  suffix = c("_2017", "_2023")
)
matched <- matched[matched$pop_2017 > 0 & !is.na(matched$hh_2023), ]
cli::cli_alert_info("{nrow(matched)} surveyed zones matched by name")

# Income ranks move more between waves than population or households.
min_rho <- c(pop = 0.9, hh = 0.9, cars = 0.8, income_avg = 0.75)
for (v in names(min_rho)) {
  r <- spearman(matched[[paste0(v, "_2017")]], matched[[paste0(v, "_2023")]])
  check(
    r > min_rho[[v]],
    sprintf("Spearman(%s 2017, %s 2023) is %.3f (> %s)", v, v, r, min_rho[[v]])
  )
}

# Structure --------------------------------------------------------------------

cli::cli_h2("Zones, districts and municipalities")

zone_district <- unique(tbl[c("code_zone", "code_district")])
check(
  !anyDuplicated(zone_district$code_zone) &&
    !anyNA(zone_district$code_district),
  "every zone belongs to exactly one district"
)
district_muni <- unique(tbl[c("code_district", "code_muni")])
check(
  !anyDuplicated(district_muni$code_district),
  "every district belongs to exactly one municipality"
)
check(all(tbl$code_muni %in% 1:39), "every zone has a valid municipality code")

sp <- tbl[tbl$code_muni == 36, ]
check(length(unique(sp$code_district)) == 96L, "São Paulo has 96 districts")
check(!anyNA(sp$code_region), "every São Paulo zone has a region code")
check(
  all(is.na(tbl$code_region[tbl$code_muni != 36])),
  "regions only in São Paulo"
)

# Units ------------------------------------------------------------------------

cli::cli_h2("Share units")

share_groups <- list(
  age = c("share_young", "share_adult", "share_elder"),
  educ = sub("^total_", "share_", educ),
  income = c(
    "share_low_income",
    "share_medium_low_income",
    "share_medium_income",
    "share_medium_high_income",
    "share_high_income"
  ),
  cars = paste0("share_car_", 0:3),
  jobs = c(
    "share_jobs_agriculture",
    "share_jobs_commerce",
    "share_jobs_industry",
    "share_jobs_other",
    "share_jobs_pub_adm",
    "share_jobs_services"
  ),
  jobs_sector = c(
    "share_jobs_secondary",
    "share_jobs_tertiary",
    "share_jobs_sector_other"
  )
)

for (g in names(share_groups)) {
  s <- rowSums(as.matrix(tbl[share_groups[[g]]]))
  s <- s[!is.na(s)]
  check(
    length(s) > 0 && all(abs(s - 100) < 1e-6),
    paste(g, "shares are percentages summing to 100 per zone")
  )
}

# Geometry ---------------------------------------------------------------------

cli::cli_h2("Boundary geometry")

layers <- c(list(geo_pod = geo), boundaries)
for (layer in names(layers)) {
  x <- layers[[layer]]
  types <- unique(as.character(sf::st_geometry_type(x)))
  geog <- s2::s2_geog_from_wkb(
    sf::st_as_binary(sf::st_geometry(x)),
    check = FALSE
  )
  # An inverted polygon covers the rest of the globe; compare with Metrô's area.
  area_ratio <- s2::s2_area(geog) / 1e4 / x$area_ha
  check(
    identical(types, "MULTIPOLYGON") &&
      all(s2::s2_is_valid(geog)) &&
      all(abs(area_ratio - 1) < 0.02),
    paste(layer, "is valid MULTIPOLYGON (s2) with areas within 2% of area_ha")
  )
}

check(
  identical(
    sf::st_geometry(boundaries$zones),
    sf::st_geometry(geo)
  ),
  "zones_2023 has the geometry of geo_pod_2023"
)
check(
  identical(names(boundaries$zones), names(geo_2017)[c(1:11, 78)]),
  "zones_2023 has the 2017 zone columns"
)
code_cols <- unlist(lapply(boundaries, \(x) {
  vapply(
    sf::st_drop_geometry(x)[grep("^code_", names(x), value = TRUE)],
    is.double,
    TRUE
  )
}))
check(all(code_cols), "boundary code columns are numeric (double)")

# Result -----------------------------------------------------------------------

if (length(failures) > 0) {
  cli::cli_abort("{length(failures)} check{?s} failed.")
}
cli::cli_alert_success("All OD2023 checks passed.")
