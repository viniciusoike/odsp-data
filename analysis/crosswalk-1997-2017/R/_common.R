# Shared setup for the 1997-2007 and 2007-2017 analysis --------------------
# Sourced by every numbered script. Run scripts from the odsp-data root.

suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
})

source(here::here("build", "raw_dir.R"))
source(here::here("build", "crosswalk.R"))

sf::sf_use_s2(FALSE)

## Constants ---------------------------------------------------------------

# Metrô's maps and microdata coordinates share Corrego Alegre / UTM 23S, so
# the analysis stays in that CRS.
crs_metro <- 22523

# A piece of an overlay is a sliver when it is under 1% of both of its zones.
sliver_share <- 0.01

waves <- c("1997", "2007", "2017")

## Helpers -----------------------------------------------------------------

out_path <- function(...) {
  return(here::here("analysis", "crosswalk-1997-2017", "output", ...))
}

write_out <- function(dat, file) {
  utils::write.csv(dat, out_path(file), row.names = FALSE)
  cli::cli_alert_success("Wrote {.file {file}} ({nrow(dat)} rows).")
  return(invisible(dat))
}

# Zone code of the polygon that holds each point; NA outside every zone.
locate <- function(points, zones) {
  hits <- sf::st_within(points, zones)
  first_hit <- vapply(hits, \(k) if (length(k)) k[[1]] else NA_integer_, 1L)
  return(zones$code_zone[first_hit])
}

# Sum `w` by `code`, with zero for the codes that are missing.
total_by <- function(w, code, codes) {
  return(as.vector(tapply(w, factor(code, codes), sum, default = 0)))
}

# How far zone totals are from a reference. `moved_pct` is the share of the
# regional total that sits in the wrong zone.
compare_totals <- function(estimate, reference) {
  gap <- ifelse(
    estimate == 0 & reference == 0,
    0,
    100 * abs(estimate / reference - 1)
  )
  res <- data.frame(
    zones = length(reference),
    moved_pct = 50 * sum(abs(estimate - reference)) / sum(reference),
    zones_gt_5pct = sum(gap > 5),
    zones_gt_10pct = sum(gap > 10),
    zones_gt_25pct = sum(gap > 25)
  )
  return(res)
}
