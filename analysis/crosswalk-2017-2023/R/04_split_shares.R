# 04. Child shares inside the 8 split parents ------------------------------
# For each split 2017 parent, the share each 2023 child gets under every
# candidate source: area, census 2022, the 2023 tables and 2017 sample points.
# Writes split_shares.csv and numbers_04.csv.

source(here::here("analysis", "crosswalk-2017-2023", "R", "_common.R"))

correspondence <- read.csv(out_path("correspondence_2017_2023.csv"))
pieces <- read.csv(out_path("pieces.csv"))
census <- read.csv(out_path("census_by_z23.csv"))
items <- readRDS(out_path("items.rds"))
tab23 <- odsp::read_od_table(2023) |>
  select(z23 = code_zone, t_hh = hh, t_pop = pop, t_jobs = jobs)

# Children ------------------------------------------------------------------

kids <- correspondence |>
  filter(relation == "split") |>
  left_join(
    filter(pieces, !is_sliver) |> select(z17, z23, area = share_2017),
    by = c("z17", "z23")
  ) |>
  mutate(main = z23 == min(z23), .by = z17) |>
  select(z17, z23, main, area)

# 2017 sample points ---------------------------------------------------------
# Items declared in the parent and located inside it, by the child they fall in.

points17 <- items |>
  filter(wave == 2017, src %in% kids$z17, z17 == src) |>
  summarise(v = sum(value), n = n(), .by = c(var, z23))

points_wide <- points17 |>
  filter(var %in% c("hh", "jobs", "trips")) |>
  tidyr::pivot_wider(
    names_from = var,
    values_from = c(v, n),
    names_glue = "{ifelse(.value == 'v', 'p17', 'n17')}_{var}"
  )

# Shares --------------------------------------------------------------------

shares <- kids |>
  left_join(census, by = "z23") |>
  left_join(tab23, by = "z23") |>
  left_join(points_wide, by = "z23") |>
  mutate(across(c(c_dom:last_col()), \(x) coalesce(x, 0))) |>
  mutate(
    census_dom = c_dom / sum(c_dom),
    census_pop = c_pop / sum(c_pop),
    tab23_hh = t_hh / sum(t_hh),
    tab23_jobs = t_jobs / sum(t_jobs),
    pt17_hh = p17_hh / sum(p17_hh),
    pt17_jobs = p17_jobs / sum(p17_jobs),
    n17_hh_parent = sum(n17_hh),
    n17_jobs_parent = sum(n17_jobs),
    .by = z17
  ) |>
  arrange(z17, z23)

# The lowest-numbered child is also the one with most census residents.
stopifnot(all(shares$census_pop[shares$main] > 0.5))

# Probability of sampling no household in a child if the parent's sample
# were spread like its census residents. Census households (V0002) include
# vacant dwellings, so the resident share is used.
shares <- shares |>
  mutate(p_zero_hh = (1 - census_pop)^n17_hh_parent)

print(as.data.frame(select(
  shares,
  z17,
  z23,
  main,
  area,
  census_pop,
  tab23_hh,
  tab23_jobs,
  n17_hh,
  n17_jobs,
  p_zero_hh
)))

# Outputs -------------------------------------------------------------------

write_out(shares, "split_shares.csv")

nonmain <- filter(shares, !main)
main <- filter(shares, main)

save_numbers(
  list(
    hh17_split_parents = sum(shares$n17_hh),
    hh17_split_main_child = sum(main$n17_hh),
    nonmain_children = nrow(nonmain),
    nonmain_children_without_hh17 = sum(nonmain$n17_hh == 0),
    nonmain_children_with_jobs23 = sum(nonmain$t_jobs > 0),
    census_nonmain_share_min = 1 - max(main$census_pop),
    census_nonmain_share_max = 1 - min(main$census_pop),
    census_nonmain_child_share_max = max(nonmain$census_pop),
    jobs17_points_split_min = min(main$n17_jobs_parent),
    jobs17_points_split_max = max(main$n17_jobs_parent),
    hh17_points_split_min = min(main$n17_hh_parent),
    hh17_points_split_max = max(main$n17_hh_parent),
    zones23_na_hh = sum(is.na(odsp::read_od_table(2023)$hh))
  ),
  "04"
)
