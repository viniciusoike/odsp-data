# Validate the OD2023 curated artifacts
# Run from the odsp-data repo root, after build/run_2023.R:
#   Rscript build/validate_2023.R
#
# Checks the zone table against the "Total RMSP" rows published in Metrô's
# site tables, the zone -> district -> municipality structure, the share units
# (percent, as in 2017) and the schema against the 2017 artifact. Aborts on the
# first failed check.

# Setup ------------------------------------------------------------------------

path_xlsx <- here::here("data-raw", "2023", "Tabelas_Site_OD2023_070225.xlsx")
tbl <- vroom::vroom(
  here::here("data", "tbl_pod_2023.csv.gz"),
  show_col_types = FALSE
)
geo <- readr::read_rds(here::here("data", "geo_pod_2023.rds"))
tbl_2017 <- vroom::vroom(
  here::here("data", "tbl_pod.csv.gz"),
  show_col_types = FALSE
)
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
    path_xlsx,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  ))
  row <- which(toupper(x[[1]]) == "TOTAL RMSP")
  suppressWarnings(as.numeric(unlist(x[row, ])))
}

# Schema -----------------------------------------------------------------------

cli::cli_h2("Schema")

check(nrow(tbl) == 527L, "527 zones")
check(!anyDuplicated(tbl$code_zone), "code_zone is unique")
check(identical(names(tbl), names(tbl_2017)), "column names match 2017")
check(
  identical(
    vapply(tbl, \(x) class(x)[1], ""),
    vapply(tbl_2017, \(x) class(x)[1], "")
  ),
  "column types match 2017"
)
check(inherits(geo, "sf"), "geo artifact is sf")
check(identical(names(geo), names(geo_2017)), "geo column names match 2017")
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

# Result -----------------------------------------------------------------------

if (length(failures) > 0) {
  cli::cli_abort("{length(failures)} check{?s} failed.")
}
cli::cli_alert_success("All OD2023 checks passed.")
