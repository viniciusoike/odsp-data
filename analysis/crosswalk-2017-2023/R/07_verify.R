# 07. Adversarial verification ---------------------------------------------
# Rechecks the claims behind the first recommendation (M3, all to the main
# child) with plain sums, independent of methods.R:
# (a) where the 2017 sample sits inside the split parents;
# (b) M3's point-truth WAPE, recomputed;
# (c) POD 2023 coverage of the split parents and the like-for-like growth
#     check: 2023 main-child population over the
#     2017 parent population carried into the main child by M3 and by M4;
# (d) how M3, M4 and M5b allocate 2017 jobs to the children.
# Writes like_for_like.csv, jobs_split_alloc.csv and numbers_07.csv.

source(here::here("analysis", "crosswalk-2017-2023", "R", "_common.R"))

items <- readRDS(out_path("items.rds"))
shares <- read.csv(out_path("split_shares.csv"))
tab17 <- odsp::read_od_table(2017) |> select(code_zone, pop, hh, jobs)
tab23 <- odsp::read_od_table(2023) |> select(code_zone, pop, hh, jobs)
z23 <- read_zones(2023)

parents <- unique(shares$z17)
main_children <- shares$z23[shares$main]
nonmain_children <- shares$z23[!shares$main]

# (a) Sample placement ------------------------------------------------------

hh_split <- items |> filter(wave == 2017, var == "hh", src %in% parents)
hh_points <- sf::st_as_sf(
  hh_split,
  coords = c("x", "y"),
  crs = crs_microdata
) |>
  sf::st_transform(crs_utm)
dist_nonmain <- sf::st_distance(
  hh_points,
  filter(z23, code_zone %in% nonmain_children)
)
dist_nonmain <- apply(dist_nonmain, 1, min)

# (b) M3 point-truth WAPE, recomputed ---------------------------------------

m3_wape <- function(v) {
  it <- filter(items, wave == 2017, var == v)
  truth <- vapply(shares$z23, \(k) sum(it$value[which(it$z23 == k)]), 1)
  source_total <- vapply(shares$z17, \(p) sum(it$value[it$src == p]), 1)
  pred <- shares$main * source_total
  return(sum(abs(pred - truth)) / sum(truth))
}

# (c) Like-for-like growth --------------------------------------------------

# If POD 2023 counts the whole parent's residents in the main child, its
# main-child population should be close to the census population of the whole
# parent (ratio near 1). If it omits the other children, the ratio should be
# close to the census share of the main child.
census_parent <- shares |> summarise(census_parent = sum(c_pop), .by = z17)

like_for_like <- shares |>
  filter(main) |>
  select(z17, z23, census_share = census_pop, census_main = c_pop) |>
  left_join(census_parent, by = "z17") |>
  left_join(select(tab17, z17 = code_zone, pop17 = pop), by = "z17") |>
  left_join(select(tab23, z23 = code_zone, pop23_main = pop), by = "z23") |>
  mutate(
    ratio_to_census_parent = pop23_main / census_parent,
    pop_ratio = pop23_main / pop17,
    growth_m3 = pop23_main / pop17 - 1,
    growth_m4 = pop23_main / (pop17 * census_share) - 1
  )

pop_growth_total <- sum(tab23$pop, na.rm = TRUE) / sum(tab17$pop) - 1

# (d) Jobs allocation -------------------------------------------------------

jobs_alloc <- shares |>
  select(z17, z23, main, census_pop, tab23_jobs) |>
  left_join(select(tab17, z17 = code_zone, jobs17_parent = jobs), by = "z17") |>
  left_join(select(tab23, z23 = code_zone, jobs23 = jobs), by = "z23") |>
  mutate(
    m3 = jobs17_parent * main,
    m4 = jobs17_parent * census_pop,
    m5b = jobs17_parent * tab23_jobs
  )

# Outputs -------------------------------------------------------------------

write_out(like_for_like, "like_for_like.csv")
write_out(jobs_alloc, "jobs_split_alloc.csv")
print(as.data.frame(like_for_like))
print(as.data.frame(mutate(jobs_alloc, across(jobs17_parent:m5b, round))))

save_numbers(
  list(
    hh17_split_within_200m_of_nonmain = sum(dist_nonmain < 200),
    hh17_split_min_dist_to_nonmain_m = min(dist_nonmain),
    m3_wape_hh_recomputed = m3_wape("hh"),
    m3_wape_jobs_recomputed = m3_wape("jobs"),
    pop_growth_total = pop_growth_total,
    nonmain_jobs23_total = sum(
      jobs_alloc$jobs23[!jobs_alloc$main],
      na.rm = TRUE
    )
  ),
  "07"
)
