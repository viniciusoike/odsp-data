# Crosswalk methods and scoring --------------------------------------------
# Shared by 05_compare.R and 06_crossfit.R.
#
# Method codes:
#   M1a area shares, slivers kept       M1b area shares, slivers dropped
#   M2  2017 household points           M3  2023 table household shares
#   M4  census 2022 population shares   M5a 2017 job points
#   M5b 2023 table job shares           M6a M2 shrunk to area (k = 5)
#   M6b M5a, area fallback when n < 20  M6c M2 shrunk to census (k = 5)
#   M2v oracle: same-variable points of the source wave (in-sample floor)

vars <- c("hh", "pop", "income", "jobs", "trips")

## Weight builders ---------------------------------------------------------

normalize_by <- function(x, key) {
  return(x / ave(x, key, FUN = sum))
}

# Shares of a per-target measure inside each source zone; area shares when
# the source zone sums to 0.
share_weights <- function(links, value) {
  v <- coalesce(value, 0)
  total <- ave(v, links$from, FUN = sum)
  return(ifelse(total > 0, v / total, links$area_w))
}

# Sends a [source zone x variable] matrix through a crosswalk.
apply_crosswalk <- function(w, from, to, src, n_to) {
  pred <- matrix(0, n_to, ncol(src), dimnames = list(NULL, colnames(src)))
  contrib <- src[from, , drop = FALSE] * w
  pred[sort(unique(to)), ] <- rowsum(contrib, to)
  return(pred)
}

tabulate_weighted <- function(idx, w, n) {
  res <- numeric(n)
  agg <- rowsum(w, idx)
  res[as.integer(rownames(agg))] <- agg
  return(res)
}

## Direction setup ---------------------------------------------------------

setup_direction <- function(src_wave, items, pieces, census, tab23) {
  from_col <- if (src_wave == 2017) "z17" else "z23"
  to_col <- if (src_wave == 2017) "z23" else "z17"
  share_col <- if (src_wave == 2017) "share_2017" else "share_2023"

  it <- items |>
    filter(wave == src_wave) |>
    mutate(from_loc = .data[[from_col]], to_loc = .data[[to_col]])
  hh_ids <- unique(it$id_dom)
  it$h <- match(it$id_dom, hh_ids)
  hh_zone <- it |> filter(var == "hh") |> distinct(h, src)

  raw <- tibble(
    from = pieces[[from_col]],
    to = pieces[[to_col]],
    w = pieces[[share_col]]
  )
  links <- pieces |>
    filter(!is_sliver) |>
    select(
      from = all_of(from_col),
      to = all_of(to_col),
      a = all_of(share_col)
    ) |>
    mutate(area_w = normalize_by(a, from)) |>
    arrange(from, to)

  weights <- list(
    M1a_area_raw = raw,
    M1b_area = select(links, from, to, w = area_w)
  )
  if (src_wave == 2017) {
    with_share <- function(value) {
      links |> mutate(w = share_weights(links, value)) |> select(from, to, w)
    }
    weights$M3_hh23tab <- with_share(tab23$hh[match(links$to, tab23$z23)])
    weights$M4_census <- with_share(census$c_pop[match(links$to, census$z23)])
    weights$M5b_jobs23tab <- with_share(tab23$jobs[match(links$to, tab23$z23)])
  }

  res <- list(
    it = it,
    links = links,
    weights = weights,
    strata = split(hh_zone$h, hh_zone$src),
    n_hh = length(hh_ids),
    n_from = if (src_wave == 2017) 517 else 527,
    n_to = if (src_wave == 2017) 527 else 517,
    to_col = to_col,
    src_wave = src_wave
  )
  return(res)
}

## Sample-based weights ----------------------------------------------------
# Points declared in the parent and located in it, by child. `m` is the
# number of times each household enters the (re)sample.

point_weights <- function(
  d,
  m,
  v,
  mode = "plain",
  k = 5,
  n_min = 20,
  prior = NULL
) {
  links <- d$links
  it <- d$it
  sel <- it$var == v & it$from_loc == it$src & !is.na(it$to_loc)
  key <- paste(it$src[sel], it$to_loc[sel])
  val <- tapply(it$value[sel] * m[it$h[sel]], key, sum)
  cnt <- tapply(m[it$h[sel]], key, sum)

  link_key <- paste(links$from, links$to)
  pv <- coalesce(as.numeric(val[link_key]), 0)
  pn <- coalesce(as.numeric(cnt[link_key]), 0)
  n_parent <- ave(pn, links$from, FUN = sum)
  total <- ave(pv, links$from, FUN = sum)
  p <- ifelse(total > 0, pv / total, links$area_w)
  pri <- if (is.null(prior)) links$area_w else prior

  w <- switch(
    mode,
    plain = p,
    shrink = (n_parent * p + k * pri) / (n_parent + k),
    fallback = ifelse(n_parent >= n_min, p, links$area_w)
  )
  return(tibble(from = links$from, to = links$to, w = w))
}

## One run -----------------------------------------------------------------
# Source totals (S), point truth in the target zones (T) and every method's
# prediction (P).

zone_totals <- function(d, m) {
  it <- d$it
  wv <- it$value * m[it$h]
  src <- matrix(0, d$n_from, length(vars), dimnames = list(NULL, vars))
  truth <- matrix(0, d$n_to, length(vars), dimnames = list(NULL, vars))
  for (v in vars) {
    s <- it$var == v
    src[, v] <- tabulate_weighted(it$src[s], wv[s], d$n_from)
    t <- s & !is.na(it$to_loc)
    truth[, v] <- tabulate_weighted(it$to_loc[t], wv[t], d$n_to)
  }
  return(list(S = src, T = truth))
}

run_once <- function(d, m) {
  totals <- zone_totals(d, m)
  weights <- d$weights
  weights$M2_hh_same <- point_weights(d, m, "hh")
  weights$M5a_jobs_same <- point_weights(d, m, "jobs")
  weights$M6a_hh_shrink_area <- point_weights(d, m, "hh", "shrink", k = 5)
  weights$M6b_jobs_fallback_area <- point_weights(
    d,
    m,
    "jobs",
    "fallback",
    n_min = 20
  )
  if (d$src_wave == 2017) {
    weights$M6c_hh_shrink_census <- point_weights(
      d,
      m,
      "hh",
      "shrink",
      k = 5,
      prior = weights$M4_census$w
    )
  }

  pred <- lapply(weights, \(w) {
    apply_crosswalk(w$w, w$from, w$to, totals$S, d$n_to)
  })
  pred$M2v_oracle <- sapply(vars, \(v) {
    w <- point_weights(d, m, v)
    apply_crosswalk(w$w, w$from, w$to, totals$S[, v, drop = FALSE], d$n_to)
  })
  return(list(S = totals$S, T = totals$T, P = pred))
}

## Scoring -----------------------------------------------------------------

# WAPE: sum of absolute errors over the sum of truth. n_gt10 counts zones
# off by more than 10%, plus zones with truth 0 that receive at least 1.
error_metrics <- function(pred, truth) {
  e <- pred - truth
  pos <- truth > 0
  ape <- abs(e[pos]) / truth[pos]
  res <- c(
    med_ape = median(ape),
    p90_ape = unname(quantile(ape, 0.9)),
    wape = sum(abs(e)) / sum(truth),
    mae = mean(abs(e)),
    n_gt10 = sum(ape > 0.1) + sum(!pos & pred >= 1),
    n = length(truth)
  )
  return(res)
}

# Zone sets in the target wave: every zone not unchanged, and the split zones
# (the 18 children, or the 8 parents for 2023 -> 2017).
target_sets <- function(correspondence, to_col) {
  sets <- list(
    nonunchanged = unique(correspondence[[to_col]][
      correspondence$relation != "unchanged"
    ]),
    split = unique(correspondence[[to_col]][correspondence$relation == "split"])
  )
  return(sets)
}

score_run <- function(r, sets) {
  grid <- expand.grid(
    method = names(r$P),
    var = vars,
    set = names(sets),
    stringsAsFactors = FALSE
  )
  rows <- lapply(seq_len(nrow(grid)), \(i) {
    g <- grid[i, ]
    z <- sets[[g$set]]
    p <- r$P[[g$method]][, g$var]
    c(
      as.list(error_metrics(p[z], r$T[z, g$var])),
      g,
      tot_vs_source = sum(p) / sum(r$S[, g$var]),
      tot_vs_truth = sum(p) / sum(r$T[, g$var])
    )
  })
  return(bind_rows(rows))
}

# Stratified household bootstrap: resample households within declared zone.
draw_bootstrap <- function(d) {
  m <- numeric(d$n_hh)
  for (st in d$strata) {
    s <- st[sample.int(length(st), length(st), replace = TRUE)]
    m <- m + tabulate(s, d$n_hh)
  }
  return(m)
}
