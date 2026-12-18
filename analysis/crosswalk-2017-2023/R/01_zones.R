# 01. Official correspondence and polygon overlay --------------------------
# Reads Metrô's 2017-2023 correspondence, overlays the two zone layers and
# checks that both give the same (2017, 2023) pairs.
# Writes correspondence_2017_2023.csv, pieces.csv and numbers_01.csv.

source(here::here("analysis", "crosswalk-2017-2023", "R", "_common.R"))

# Official correspondence --------------------------------------------------

path_corresp <- odsp_raw_dir(
  "2023",
  "rev_190225",
  "Corresp2017_2023_190225.xlsx"
)

# Data starts on row 7: 2017 code, 2023 code, 2023 name.
corresp_raw <- readxl::read_excel(
  path_corresp,
  sheet = "Correspondência",
  skip = 6,
  col_names = FALSE,
  .name_repair = "minimal"
)

corresp <- corresp_raw[, 1:3] |>
  setNames(c("z17", "z23", "name_23")) |>
  filter(!is.na(z17), !is.na(z23)) |>
  mutate(z17 = as.numeric(z17), z23 = as.numeric(z23))

# Zone layers ---------------------------------------------------------------

z17 <- read_zones(2017) |> mutate(area_17 = as.numeric(sf::st_area(geom)))
z23 <- read_zones(2023) |> mutate(area_23 = as.numeric(sf::st_area(geom)))

# Overlay -------------------------------------------------------------------

pieces_sf <- sf::st_intersection(
  select(z17, z17 = code_zone, area_17),
  select(z23, z23 = code_zone, area_23)
) |>
  sf::st_collection_extract("POLYGON") |>
  group_by(z17, z23, area_17, area_23) |>
  summarise(.groups = "drop")

pieces <- pieces_sf |>
  mutate(area_m2 = as.numeric(sf::st_area(geom))) |>
  sf::st_drop_geometry() |>
  filter(area_m2 > 0) |>
  mutate(
    share_2017 = area_m2 / area_17,
    share_2023 = area_m2 / area_23,
    is_sliver = pmax(share_2017, share_2023) < sliver_share
  ) |>
  select(z17, z23, area_m2, share_2017, share_2023, is_sliver) |>
  arrange(z17, z23)

links <- filter(pieces, !is_sliver)

# Classification ------------------------------------------------------------

names_17 <- sf::st_drop_geometry(z17) |>
  select(z17 = code_zone, name_17 = name_zone)

correspondence <- corresp |>
  left_join(names_17, by = "z17") |>
  left_join(select(links, z17, z23, area_m2), by = c("z17", "z23")) |>
  left_join(
    sf::st_drop_geometry(select(z17, z17 = code_zone, area_17)),
    by = "z17"
  ) |>
  left_join(
    sf::st_drop_geometry(select(z23, z23 = code_zone, area_23)),
    by = "z23"
  ) |>
  mutate(
    n_children = n(),
    .by = z17
  ) |>
  mutate(
    relation = case_when(
      n_children > 1 ~ "split",
      z17 == z23 ~ "unchanged",
      .default = "renumbered"
    ),
    # Symmetric difference relative to the smaller zone, for 1:1 pairs only
    symdiff_share = if_else(
      n_children == 1,
      (area_17 + area_23 - 2 * area_m2) / pmin(area_17, area_23),
      NA_real_
    )
  ) |>
  select(z17, name_17, z23, name_23, relation, symdiff_share)

# Checks --------------------------------------------------------------------

pairs_official <- paste(corresp$z17, corresp$z23)
pairs_overlay <- paste(links$z17, links$z23)
n_match <- length(intersect(pairs_official, pairs_overlay))

stopifnot(
  !anyDuplicated(corresp$z23),
  setequal(corresp$z17, z17$code_zone),
  setequal(corresp$z23, z23$code_zone)
)

relation_counts <- count(correspondence, relation)
cli::cli_inform(
  "Official pairs matching the overlay: {n_match} of {nrow(corresp)}."
)
print(relation_counts)

split_parents <- correspondence |>
  filter(relation == "split") |>
  summarise(children = paste(z23, collapse = ", "), .by = z17)
print(split_parents)

# Outputs -------------------------------------------------------------------

write_out(correspondence, "correspondence_2017_2023.csv")
write_out(pieces, "pieces.csv")

count_relation <- function(rel) sum(correspondence$relation == rel)

save_numbers(
  list(
    zones_2017 = nrow(z17),
    zones_2023 = nrow(z23),
    pairs_official = nrow(corresp),
    pieces_all = nrow(pieces),
    pieces_non_sliver = nrow(links),
    pairs_matching_overlay = n_match,
    n_unchanged = count_relation("unchanged"),
    n_renumbered = count_relation("renumbered"),
    n_split_children = count_relation("split"),
    n_split_parents = nrow(split_parents),
    symdiff_share_max = max(correspondence$symdiff_share, na.rm = TRUE),
    sliver_area_max_ha = max(pieces$area_m2[pieces$is_sliver]) / 1e4
  ),
  "01"
)
