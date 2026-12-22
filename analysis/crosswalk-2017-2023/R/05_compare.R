# 05. Method comparison against point truth --------------------------------
# Scores every method in both directions against the microdata points
# aggregated into target-wave polygons, then runs a stratified household
# bootstrap (2017 -> 2023 only; 2023 -> 2017 has no estimated weights).
# Writes metrics.csv, boot_ci_split.csv, boot_pairs_split.csv and
# output/point_run_2017.rds, output/boot.rds (not committed).

source(here::here("analysis", "crosswalk-2017-2023", "R", "_common.R"))
source(here::here("analysis", "crosswalk-2017-2023", "R", "methods.R"))

n_boot <- as.integer(Sys.getenv("B", "500"))

items <- readRDS(out_path("items.rds"))
pieces <- read.csv(out_path("pieces.csv"))
census <- read.csv(out_path("census_by_z23.csv"))
correspondence <- read.csv(out_path("correspondence_2017_2023.csv"))
tab23 <- odsp::read_od_table(2023) |> select(z23 = code_zone, hh, pop, jobs)

# Point runs ----------------------------------------------------------------

directions <- c("2017" = "2017->2023", "2023" = "2023->2017")
setups <- lapply(
  c("2017" = 2017, "2023" = 2023),
  \(w) setup_direction(w, items, pieces, census, tab23)
)

metrics <- lapply(names(setups), \(w) {
  d <- setups[[w]]
  r <- run_once(d, rep(1, d$n_hh))
  saveRDS(r, out_path(paste0("point_run_", w, ".rds")))
  score_run(r, target_sets(correspondence, d$to_col)) |>
    mutate(direction = directions[[w]])
})
metrics <- bind_rows(metrics)

# Bootstrap -----------------------------------------------------------------

set.seed(20261218)
d <- setups[["2017"]]
split_sets <- target_sets(correspondence, d$to_col)["split"]
boot <- vector("list", n_boot)
for (b in cli::cli_progress_along(boot, "Bootstrap")) {
  r <- run_once(d, draw_bootstrap(d))
  boot[[b]] <- score_run(r, split_sets) |>
    select(method, var, set, wape, n_gt10) |>
    mutate(b = b)
}
boot <- bind_rows(boot)

ci <- boot |>
  summarise(
    lo = quantile(wape, 0.025),
    hi = quantile(wape, 0.975),
    sd = sd(wape),
    .by = c(var, method)
  ) |>
  left_join(
    metrics |>
      filter(set == "split", direction == "2017->2023") |>
      select(method, var, wape_pt = wape),
    by = c("var", "method")
  ) |>
  mutate(across(c(wape_pt, lo, hi, sd), \(x) round(100 * x, 1))) |>
  arrange(var, wape_pt)

## Paired comparisons -------------------------------------------------------
# Share of draws in which method a beats method b, and the 95% interval of
# their WAPE difference (percentage points).

pairs <- list(
  c("M3_hh23tab", "M2_hh_same"),
  c("M3_hh23tab", "M4_census"),
  c("M3_hh23tab", "M6c_hh_shrink_census"),
  c("M3_hh23tab", "M5b_jobs23tab"),
  c("M2_hh_same", "M5b_jobs23tab"),
  c("M4_census", "M1b_area"),
  c("M3_hh23tab", "M6a_hh_shrink_area"),
  c("M5a_jobs_same", "M5b_jobs23tab")
)
boot_wide <- boot |>
  select(b, var, method, wape) |>
  tidyr::pivot_wider(names_from = method, values_from = wape)

paired <- lapply(pairs, \(p) {
  boot_wide |>
    mutate(diff = .data[[p[1]]] - .data[[p[2]]]) |>
    summarise(
      p_a_better = mean(diff < 0),
      diff_lo = 100 * quantile(diff, 0.025),
      diff_hi = 100 * quantile(diff, 0.975),
      .by = var
    ) |>
    mutate(a = p[1], b = p[2], .after = var)
})
paired <- bind_rows(paired)

# Outputs -------------------------------------------------------------------

saveRDS(boot, out_path("boot.rds"))
write_out(metrics, "metrics.csv")
write_out(ci, "boot_ci_split.csv")
write_out(paired, "boot_pairs_split.csv")

print(as.data.frame(filter(ci, var %in% c("hh", "jobs"))))
