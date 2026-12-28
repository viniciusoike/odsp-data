# 03. Weights for the 2007 zones that split in 2017 ------------------------
# Compares ways to share a 2007 zone among its 2017 zones. The reference is
# where the 2007 records are: each record goes to the 2017 zone that holds its
# coordinates. The score is the weighted absolute percentage error (WAPE) over
# the 105 split children, with a household bootstrap.
# A sample of 50 households per zone cannot reproduce even the true shares, so
# `noise_wape` gives the WAPE expected when the census shares are right.
# Writes split_weights.csv and split_children.csv.

source(here::here("analysis", "crosswalk-1997-2017", "R", "_common.R"))

n_boot <- as.integer(Sys.getenv("B", "200"))

zones <- readRDS(out_path("zones.rds"))
pairs <- readRDS(out_path("pairs.rds"))
points <- readRDS(out_path("points.rds"))
tracts <- readRDS(out_path("tracts.rds"))

split <- pairs[["2007-2017"]]$official |>
  filter(n() > 1, .by = old)

# Candidate shares ----------------------------------------------------------

crosswalk <- vroom::vroom(
  here::here("data", "crosswalk_2007_2017.csv.gz"),
  show_col_types = FALSE
) |>
  filter(year_from == 2007) |>
  select(old = code_zone_from, new = code_zone_to, weight_pop, weight_jobs)

table_2017 <- odsp::read_od_table(2017) |>
  sf::st_drop_geometry() |>
  select(new = code_zone, hh, pop)

share <- function(x) {
  return(x / sum(x))
}

shares <- split |>
  left_join(crosswalk, by = c("old", "new")) |>
  left_join(table_2017, by = "new") |>
  mutate(
    area = zones[["2017"]]$area[match(new, zones[["2017"]]$code_zone)]
  ) |>
  mutate(
    old,
    new,
    census_2010 = weight_pop,
    jobs_2017 = weight_jobs,
    households_2017 = share(hh),
    residents_2017 = share(pop),
    area = share(area),
    equal = 1 / n(),
    .by = old,
    .keep = "none"
  )
methods <- setdiff(names(shares), c("old", "new"))

# Reference -----------------------------------------------------------------

# The few records outside every child of their zone (under 2% of each measure)
# go to the nearest child.
assign_child <- function(dat) {
  dat <- filter(dat, zone %in% split$old, !is.na(x), x > 0)
  is_child <- paste(dat$zone, dat$in_2017) %in% paste(split$old, split$new)
  dat$child <- if_else(is_child, dat$in_2017, NA)

  for (code in unique(dat$zone[!is_child])) {
    rows <- which(!is_child & dat$zone == code)
    children <- split$new[split$old == code]
    polygons <- zones[["2017"]][
      match(children, zones[["2017"]]$code_zone),
    ]
    outside <- sf::st_as_sf(dat[rows, ], coords = c("x", "y"), crs = crs_metro)
    dat$child[rows] <- children[sf::st_nearest_feature(outside, polygons)]
  }
  return(dat)
}

reference <- assign_child(points[["2007"]])

# Score ---------------------------------------------------------------------

wape <- function(w, child) {
  actual <- total_by(w, child, shares$new)
  parent_total <- ave(actual, shares$old, FUN = sum)
  res <- vapply(
    methods,
    \(m) 100 * sum(abs(shares[[m]] * parent_total - actual)) / sum(actual),
    numeric(1)
  )
  return(res)
}

# Exponential weights by household: a Bayesian bootstrap of the clusters.
draw_bootstrap <- function(dat) {
  household <- match(dat$id_dom, unique(dat$id_dom))
  return(dat$w * rexp(max(household))[household])
}

# Place every household at random by the census shares, then score them.
draw_noise <- function(dat) {
  households <- distinct(dat, id_dom, zone)
  by_zone <- split(seq_len(nrow(households)), households$zone)
  child <- numeric(nrow(households))
  for (code in names(by_zone)) {
    rows <- by_zone[[code]]
    options <- filter(shares, old == as.numeric(code))
    child[rows] <- options$new[
      sample.int(nrow(options), length(rows), TRUE, options$census_2010)
    ]
  }
  return(child[match(
    paste(dat$id_dom, dat$zone),
    paste(households$id_dom, households$zone)
  )])
}

set.seed(20261225)
score_measure <- function(m) {
  dat <- filter(reference, measure == m)
  boot <- replicate(n_boot, wape(draw_bootstrap(dat), dat$child))
  noise <- replicate(n_boot, wape(dat$w, draw_noise(dat))[["census_2010"]])
  best <- c(
    residents = "census_2010",
    jobs = "jobs_2017",
    trips = "census_2010"
  )
  chosen <- boot[best[[m]], ]
  res <- data.frame(
    measure = m,
    method = methods,
    wape = wape(dat$w, dat$child),
    # Share of draws in which the weight used by the crosswalk does better
    chosen_wins = rowMeans(boot > rep(chosen, each = length(methods))),
    noise_wape = if (m == "residents") mean(noise) else NA,
    row.names = NULL
  )
  return(res)
}
split_weights <- bind_rows(lapply(
  c("residents", "jobs", "trips"),
  score_measure
)) |>
  arrange(measure, wape)
print(split_weights, digits = 3)

# Children ------------------------------------------------------------------

sampled <- reference |>
  filter(measure == "residents") |>
  summarise(
    households_sampled = n_distinct(id_dom),
    residents = sum(w),
    .by = child
  )
split_children <- shares |>
  left_join(sampled, by = c(new = "child")) |>
  mutate(across(c(households_sampled, residents), \(x) coalesce(x, 0))) |>
  mutate(
    residents_2007 = sum(residents),
    sample_share = residents / residents_2007,
    difference = (census_2010 - sample_share) * residents_2007,
    .by = old
  ) |>
  select(
    code_2007 = old,
    code_2017 = new,
    households_sampled,
    residents_2007,
    sample_share,
    census_2010,
    residents_2017,
    area,
    jobs_2017,
    difference
  ) |>
  arrange(desc(abs(difference)))
print(utils::head(split_children, 8), digits = 3)

# Outputs -------------------------------------------------------------------

write_out(split_weights, "split_weights.csv")
write_out(split_children, "split_children.csv")
