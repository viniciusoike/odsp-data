# Shared setup for the 2017-2023 crosswalk analysis ------------------------
# Sourced by every numbered script. Run scripts from the odsp-data root.

suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
  library(cli)
})

source(here::here("build", "raw_dir.R"))

sf::sf_use_s2(FALSE)

## Paths -------------------------------------------------------------------

out_path <- function(...) {
  return(here::here("analysis", "crosswalk-2017-2023", "output", ...))
}

microdata_path <- function(year) {
  path <- switch(
    as.character(year),
    "2017" = odsp_raw_dir(
      "metro",
      "od_2017",
      "Banco de Dados-OD2017",
      "OD_2017_v1.sav"
    ),
    "2023" = odsp_raw_dir(
      "2023",
      "rev_190225",
      "Banco2023_divulgacao_190225.sav"
    )
  )
  return(path)
}

## Constants ---------------------------------------------------------------

# Projected CRS for areas and point-in-polygon (SIRGAS 2000 / UTM 23S)
crs_utm <- 31983
# Microdata coordinates are in Corrego Alegre / UTM 23S (see 02_microdata.R)
crs_microdata <- 22523

# A piece of the 2017 x 2023 overlay is a sliver when it is under 1% of
# both zones it belongs to.
sliver_share <- 0.01

## Helpers -----------------------------------------------------------------

read_zones <- function(year) {
  zones <- odsp::read_od_zones(year) |>
    sf::st_transform(crs_utm) |>
    sf::st_make_valid()
  return(zones)
}

# Zone code containing each point; NA outside the study area.
locate <- function(points, zones) {
  hits <- sf::st_within(points, zones)
  first_hit <- vapply(hits, \(k) if (length(k)) k[1] else NA_integer_, 1L)
  return(zones$code_zone[first_hit])
}

# Headline scalars, one file per script, read by the report and the tests.
save_numbers <- function(values, script) {
  dat <- data.frame(name = names(values), value = unname(unlist(values)))
  utils::write.csv(
    dat,
    out_path(paste0("numbers_", script, ".csv")),
    row.names = FALSE
  )
  cli::cli_alert_success("Saved {nrow(dat)} numbers from {script}.")
  return(invisible(dat))
}

write_out <- function(dat, file) {
  utils::write.csv(dat, out_path(file), row.names = FALSE)
  return(invisible(dat))
}
