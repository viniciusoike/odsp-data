# 08. Official correspondences for earlier waves ---------------------------
# Parses Metrô's 1997-2007 and 2007-2017 zone correspondences, summarizes
# their structure and checks them against an overlay of the raw zone
# shapefiles, as 01_zones.R does for 2017-2023.
# Writes correspondence_1997_2007.csv, correspondence_2007_2017.csv and
# older_correspondence_summary.csv.

source(here::here("analysis", "crosswalk-2017-2023", "R", "_common.R"))

# File names carry non-ASCII characters whose encoding varies by system, so
# the workbooks are found by pattern.
find_corresp <- function(...) {
  path <- list.files(
    odsp_raw_dir(...),
    pattern = "^CORRESP.*\\.xlsx$",
    full.names = TRUE
  )
  stopifnot(length(path) == 1)
  return(path)
}

path_97_07 <- find_corresp("metro", "od_2007", "Banco de Dados-OD2007")
path_07_17 <- find_corresp("metro", "od_2017", "Banco de Dados-OD2017")

shapes <- list(
  "1997" = odsp_raw_dir(
    "metro",
    "od_1997",
    "Mapas",
    "Shape",
    "Zonas1997_region.shp"
  ),
  "2007" = odsp_raw_dir(
    "metro",
    "od_2007",
    "Mapas-OD2007",
    "Shape-OD2007",
    "Zonas2007_region.shp"
  ),
  "2017" = odsp_raw_dir(
    "metro",
    "od_2017",
    "Mapas-OD2017",
    "Shape-OD2017",
    "Zonas_2017_region.shp"
  )
)

# Import --------------------------------------------------------------------

# The 1997-2007 sheet is laid out in blocks of 50 rows, three columns each:
# new zone, old zone, blank.
read_wide_corresp <- function(path, sheet) {
  raw <- readxl::read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  )
  raw <- as.data.frame(raw)[7:56, ]
  blocks <- lapply(seq(1, ncol(raw) - 1, by = 3), \(k) {
    data.frame(new = raw[[k]], old = raw[[k + 1]])
  })
  res <- bind_rows(blocks) |>
    filter(!is.na(new)) |>
    mutate(new = as.numeric(new), old = as.numeric(old))
  return(res)
}

# The 2007-2017 workbook also has a long sheet: 2007 code, 2017 code, name.
read_long_corresp <- function(path) {
  raw <- readxl::read_excel(
    path,
    sheet = "Correspondência",
    skip = 6,
    col_names = FALSE,
    .name_repair = "minimal"
  )
  res <- raw[, 1:2] |>
    setNames(c("old", "new")) |>
    filter(!is.na(new)) |>
    mutate(old = as.numeric(old), new = as.numeric(new))
  return(res)
}

corresp_97_07 <- read_wide_corresp(path_97_07, "Correspondencia 1997 2007")
corresp_07_17 <- read_long_corresp(path_07_17)

# The wide sheet of the 2007-2017 workbook must agree with the long one.
wide_07_17 <- read_wide_corresp(path_07_17, "Correspondencia 2007 2017")
stopifnot(setequal(
  paste(wide_07_17$old, wide_07_17$new),
  paste(corresp_07_17$old, corresp_07_17$new)
))

# Overlay check -------------------------------------------------------------
# A piece counts when it covers at least 1% of either zone. `share` is the
# larger of the two coverages.

read_raw_zones <- function(year) {
  zones <- sf::st_read(shapes[[year]], quiet = TRUE) |>
    sf::st_zm() |>
    sf::st_make_valid() |>
    sf::st_transform(crs_utm)
  names(zones)[1] <- "code_zone"
  zones <- zones |>
    mutate(code_zone = as.numeric(code_zone)) |>
    group_by(code_zone) |>
    summarise(.groups = "drop")
  return(zones)
}

overlay_pairs <- function(old_year, new_year) {
  old <- read_raw_zones(old_year) |>
    mutate(area_old = as.numeric(sf::st_area(geometry)))
  new <- read_raw_zones(new_year) |>
    mutate(area_new = as.numeric(sf::st_area(geometry)))
  pieces <- sf::st_intersection(
    select(old, old = code_zone, area_old),
    select(new, new = code_zone, area_new)
  )
  pieces$a <- as.numeric(sf::st_area(pieces))
  links <- pieces |>
    sf::st_drop_geometry() |>
    summarise(a = sum(a), .by = c(old, new, area_old, area_new)) |>
    mutate(share = pmax(a / area_old, a / area_new)) |>
    filter(share >= sliver_share)
  return(links)
}

# Summary -------------------------------------------------------------------

summarise_corresp <- function(corresp, pair, n_old, n_new, links) {
  children <- count(corresp, old, name = "n_children")
  one_to_one <- corresp |>
    left_join(children, by = "old") |>
    filter(n_children == 1)
  official <- paste(corresp$old, corresp$new)
  overlay <- paste(links$old, links$new)
  # Overlay pieces the official table does not list, by size
  extra_share <- links$share[!overlay %in% official]
  res <- data.frame(
    pair = pair,
    n_pairs = nrow(corresp),
    zones_old = n_old,
    zones_new = n_new,
    old_listed = n_distinct(corresp$old),
    new_listed = n_distinct(corresp$new),
    one_to_one = nrow(one_to_one),
    one_to_one_same_code = sum(one_to_one$old == one_to_one$new),
    old_split = sum(children$n_children > 1),
    split_children = sum(children$n_children[children$n_children > 1]),
    max_children = max(children$n_children),
    new_with_several_old = sum(table(corresp$new) > 1),
    overlay_pairs = length(overlay),
    overlay_matching_official = length(intersect(official, overlay)),
    overlay_new_with_several_old = sum(table(links$new) > 1),
    overlay_extra_ge_5pct = sum(extra_share >= 0.05),
    overlay_extra_ge_10pct = sum(extra_share >= 0.10),
    overlay_extra_ge_25pct = sum(extra_share >= 0.25)
  )
  return(res)
}

links_97_07 <- overlay_pairs("1997", "2007")
links_07_17 <- overlay_pairs("2007", "2017")

summary_older <- bind_rows(
  summarise_corresp(corresp_97_07, "1997-2007", 389, 460, links_97_07),
  summarise_corresp(corresp_07_17, "2007-2017", 460, 517, links_07_17)
)
print(t(summary_older))

# Outputs -------------------------------------------------------------------

write_out(
  rename(corresp_97_07, z1997 = old, z2007 = new),
  "correspondence_1997_2007.csv"
)
write_out(
  rename(corresp_07_17, z2007 = old, z2017 = new),
  "correspondence_2007_2017.csv"
)
write_out(summary_older, "older_correspondence_summary.csv")
