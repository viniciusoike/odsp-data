# 03. Census 2022 population by 2023 zone ----------------------------------
# Assigns IBGE 2022 census tracts (geobr, simplified) to 2023 zones by point
# on surface and sums resident population (V0001) and households (V0002).
# Writes output/census_tracts.rds (not committed), census_by_z23.csv and
# numbers_03.csv.

source(here::here("analysis", "crosswalk-2017-2023", "R", "_common.R"))

z23 <- read_zones(2023)

# Import --------------------------------------------------------------------

tracts_raw <- geobr::read_census_tract(
  year = 2022,
  code_tract = "SP",
  simplified = TRUE,
  showProgress = FALSE
)

basico <- censobr::read_tracts(2022, "Basico", showProgress = FALSE) |>
  select(code_tract, V0001, V0002) |>
  collect()

# Clean ---------------------------------------------------------------------

tracts <- tracts_raw |>
  filter(substr(as.character(code_muni), 1, 2) == "35") |>
  sf::st_transform(crs_utm)
tracts <- tracts[lengths(sf::st_intersects(tracts, sf::st_union(z23))) > 0, ]

tracts <- tracts |>
  mutate(code_tract = as.character(code_tract)) |>
  left_join(
    mutate(basico, code_tract = as.character(code_tract)),
    by = "code_tract"
  ) |>
  mutate(
    pop = as.numeric(V0001),
    dom = as.numeric(V0002)
  ) |>
  select(code_tract, code_muni, pop, dom)

tracts$area_m2 <- as.numeric(sf::st_area(tracts))

tracts$z23 <- locate(sf::st_point_on_surface(sf::st_geometry(tracts)), z23)

# Aggregate -----------------------------------------------------------------

census_by_z23 <- tracts |>
  sf::st_drop_geometry() |>
  filter(!is.na(z23)) |>
  summarise(
    c_dom = sum(dom, na.rm = TRUE),
    c_pop = sum(pop, na.rm = TRUE),
    n_tracts = n(),
    .by = z23
  ) |>
  arrange(z23)

# Boundary straddling -------------------------------------------------------
# A tract straddles when more than 5% of its area lies outside the zone that
# holds most of it. Point on surface sends all its people to one zone.

tracts_in <- filter(tracts, !is.na(z23))
overlap <- sf::st_intersection(
  select(tracts_in, code_tract, area_m2, pop),
  select(z23, code_zone)
)
overlap$a <- as.numeric(sf::st_area(overlap))

straddle <- overlap |>
  sf::st_drop_geometry() |>
  summarise(
    share_max = max(a) / first(area_m2),
    pop = first(pop),
    .by = code_tract
  )
is_straddling <- straddle$share_max < 0.95

# Outputs -------------------------------------------------------------------

saveRDS(tracts, out_path("census_tracts.rds"))
write_out(census_by_z23, "census_by_z23.csv")

save_numbers(
  list(
    tracts_in_study_area = nrow(tracts),
    tracts_in_a_zone = nrow(tracts_in),
    tracts_na_pop = sum(is.na(tracts_in$pop)),
    census_pop_study_area = sum(tracts_in$pop, na.rm = TRUE),
    tracts_straddling = sum(is_straddling),
    census_pop_share_straddling = sum(
      straddle$pop[is_straddling],
      na.rm = TRUE
    ) /
      sum(straddle$pop, na.rm = TRUE)
  ),
  "03"
)
