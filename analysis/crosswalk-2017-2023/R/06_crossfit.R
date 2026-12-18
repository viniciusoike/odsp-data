# 06. Cross-fit and census-referenced scores -------------------------------
# (a) Cross-fit: sample-based weights are fitted on a random half of the 2017
#     households (within zone) and scored on the other half. External weights
#     are scored on the same held-out half.
# (b) Census-referenced: the target for each split child is its census share
#     of the parent's 2017 total, i.e. where residents live rather than where
#     the sample fell.
# Writes crossfit_split.csv and census_referenced_split.csv.

source(here::here("analysis", "crosswalk-2017-2023", "R", "_common.R"))
source(here::here("analysis", "crosswalk-2017-2023", "R", "methods.R"))

n_splits <- 200

items <- readRDS(out_path("items.rds"))
pieces <- read.csv(out_path("pieces.csv"))
census <- read.csv(out_path("census_by_z23.csv"))
correspondence <- read.csv(out_path("correspondence_2017_2023.csv"))
tab23 <- odsp::read_od_table(2023) |> select(z23 = code_zone, hh, pop, jobs)
point_run <- readRDS(out_path("point_run_2017.rds"))

d <- setup_direction(2017, items, pieces, census, tab23)
children <- target_sets(correspondence, "z23")$split
census_w <- d$weights$M4_census$w

# Cross-fit -----------------------------------------------------------------

score_half <- function(weights, totals) {
  res <- lapply(names(weights), \(m) {
    w <- weights[[m]]
    pred <- apply_crosswalk(w$w, w$from, w$to, totals$S, d$n_to)
    err <- colSums(abs(pred[children, ] - totals$T[children, ]))
    tibble(method = m, var = vars, wape = err / colSums(totals$T[children, ]))
  })
  return(bind_rows(res))
}

set.seed(1)
crossfit <- vector("list", n_splits)
for (r in seq_len(n_splits)) {
  fit <- numeric(d$n_hh)
  for (st in d$strata) {
    fit[st[sample.int(length(st), floor(length(st) / 2))]] <- 1
  }
  held_out <- zone_totals(d, 1 - fit)

  weights <- d$weights[c(
    "M1b_area",
    "M3_hh23tab",
    "M4_census",
    "M5b_jobs23tab"
  )]
  weights$M2_hh_same_xfit <- point_weights(d, fit, "hh")
  weights$M5a_jobs_same_xfit <- point_weights(d, fit, "jobs")
  weights$M6a_hh_shrink_area_xfit <- point_weights(
    d,
    fit,
    "hh",
    "shrink",
    k = 5
  )
  weights$M6c_hh_shrink_census_xfit <- point_weights(
    d,
    fit,
    "hh",
    "shrink",
    k = 5,
    prior = census_w
  )
  weights$M6d_jobs_shrink_census_xfit <- point_weights(
    d,
    fit,
    "jobs",
    "shrink",
    k = 5,
    prior = census_w
  )
  crossfit[[r]] <- score_half(weights, held_out) |> mutate(r = r)
}

crossfit_summary <- bind_rows(crossfit) |>
  summarise(
    lo = round(100 * quantile(wape, 0.05), 1),
    hi = round(100 * quantile(wape, 0.95), 1),
    wape = round(100 * mean(wape), 1),
    .by = c(var, method)
  ) |>
  arrange(var, wape)

# Census-referenced ---------------------------------------------------------

census_links <- d$weights$M4_census |> filter(to %in% children)
census_target <- census_w[d$weights$M4_census$to %in% children] *
  point_run$S[census_links$from, c("hh", "pop")]

methods_census <- c(
  "M1b_area",
  "M2_hh_same",
  "M3_hh23tab",
  "M6a_hh_shrink_area",
  "M6c_hh_shrink_census",
  "M4_census"
)
census_ref <- lapply(methods_census, \(m) {
  pred <- point_run$P[[m]][children, c("hh", "pop")]
  err <- abs(pred - census_target)
  tibble(
    method = m,
    var = c("hh", "pop"),
    wape_vs_census = round(100 * colSums(err) / colSums(census_target), 1),
    n_gt10 = colSums(err / census_target > 0.1)
  )
})
census_ref <- bind_rows(census_ref)

# Outputs -------------------------------------------------------------------

write_out(crossfit_summary, "crossfit_split.csv")
write_out(census_ref, "census_referenced_split.csv")
print(as.data.frame(filter(crossfit_summary, var %in% c("hh", "jobs"))))
print(as.data.frame(census_ref))
