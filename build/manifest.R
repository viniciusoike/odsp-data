# Regenerate the integrity manifest -------------------------------------------
# Prints the md5 + byte size of each built artifact in data/, grouped by survey
# year (one GitHub Release per year: data-2017, data-2023). Run after
# build/run.R, build/run_2023.R, build/crosswalk.R or build/harmonized_areas.R,
# then paste the result into od_data_manifest() in odsp's R/cache.R. Keep data/, this manifest, and the
# matching Release assets in sync: the md5s must match or odsp's downloads fail
# their integrity check.

files <- list(
  `2017` = c(
    "geo_pod.rds",
    "tbl_pod.csv.gz",
    "geo_pod_travel.rds",
    "tbl_pod_travel.rds",
    "crosswalk_2007_2017.csv.gz",
    "harmonized_areas_1997_2007.csv.gz"
  ),
  `2023` = c(
    "geo_pod_2023.rds",
    "tbl_pod_2023.csv.gz",
    "zones_2023.rds",
    "districts_2023.rds",
    "cities_2023.rds",
    "geo_pod_travel_2023.rds",
    "tbl_pod_travel_2023.rds",
    "crosswalk_2017_2023.csv.gz"
  )
)

paths <- file.path("data", unlist(files))
stopifnot(all(file.exists(paths)))

manifest_entry <- function(file) {
  path <- file.path("data", file)
  sprintf(
    '      "%s" = list(md5 = "%s", bytes = %dL)',
    file,
    unname(tools::md5sum(path)),
    as.integer(file.info(path)$size)
  )
}

years <- vapply(
  names(files),
  function(year) {
    entries <- vapply(files[[year]], manifest_entry, character(1))
    sprintf(
      "    `%s` = list(\n%s\n    )",
      year,
      paste(entries, collapse = ",\n")
    )
  },
  character(1)
)

cat(
  "od_data_manifest() body:\n\n  list(\n",
  paste(years, collapse = ",\n"),
  "\n  )\n",
  sep = ""
)
