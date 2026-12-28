# 04. Options for the 1997-2007 crosswalk -----------------------------------
# The 1997-2007 table leaves out moves that matter for single zones (see 02).
# This script applies each option to the 2007 records and compares the result
# with the 1997 polygon that holds them:
#   official    Metrô's table, one parent per 2007 zone
#   census      split every 2007 zone among the 1997 zones it overlaps, by its
#               residents in the 2010 census
#   merge       join 1997 zones that exchange at least t% of their residents,
#               jobs or trips, and use the official table on the joined areas
#   municipality  sum to the 39 municipalities
# No option uses the 1997 records, because they have no coordinates.
# build/harmonized_areas.R serves the 5% merge. The census tracts, which play no
# part in choosing the merges, test it again.
# Writes options_1997_2007.csv, merged_areas_1997_2007.csv,
# census_test_1997_2007.csv and area_differences_1997_2007.csv.

source(here::here("analysis", "crosswalk-1997-2017", "R", "_common.R"))

n_splits <- as.integer(Sys.getenv("SPLITS", "30"))

zones <- readRDS(out_path("zones.rds"))[["1997"]]
pairs <- readRDS(out_path("pairs.rds"))[["1997-2007"]]
points <- readRDS(out_path("points.rds"))[["2007"]]
census <- readRDS(out_path("tracts.rds"))
tracts <- census[["2010"]]

codes <- zones$code_zone
parent_of <- \(zone) pairs$official$old[match(zone, pairs$official$new)]
real_pieces <- filter(pairs$pieces, share >= sliver_share)
is_real <- \(old, new) {
  paste(old, new) %in% paste(real_pieces$old, real_pieces$new)
}

# Records whose 2007 polygon confirms their zone code, with the 1997 zone they
# are in. Slivers stay with the official parent.
records <- points |>
  filter(!is.na(in_1997), in_2007 %in% zone, in_2007 == zone) |>
  mutate(
    parent = parent_of(zone),
    actual = if_else(is_real(in_1997, zone), in_1997, parent)
  )
measures <- unique(records$measure)

muni_of <- \(zone) zones$code_muni[match(zone, codes)]

# Census shares -------------------------------------------------------------

census_shares <- tracts |>
  filter(!is.na(in_1997), !is.na(in_2007), residents > 0) |>
  mutate(
    target = if_else(
      is_real(in_1997, in_2007),
      in_1997,
      parent_of(in_2007)
    )
  ) |>
  summarise(residents = sum(residents), .by = c(in_2007, target)) |>
  mutate(share = residents / sum(residents), .by = in_2007)

# Merged areas --------------------------------------------------------------

# Area code of each 1997 zone after joining zones linked by a move of at least
# `threshold` of either zone, in any measure. The code is the smallest member.
merge_zones <- function(threshold, dat) {
  size_actual <- count(dat, measure, actual, wt = w, name = "size_actual")
  size_parent <- count(dat, measure, parent, wt = w, name = "size_parent")
  links <- dat |>
    filter(actual != parent) |>
    count(measure, parent, actual, wt = w, name = "w") |>
    left_join(size_actual, by = c("measure", "actual")) |>
    left_join(size_parent, by = c("measure", "parent")) |>
    filter(w / size_actual >= threshold | w / size_parent >= threshold) |>
    distinct(parent, actual)

  area <- codes
  repeat {
    before <- area
    for (i in seq_len(nrow(links))) {
      ends <- area[match(c(links$parent[i], links$actual[i]), codes)]
      area[area %in% ends] <- min(ends)
    }
    if (identical(before, area)) {
      break
    }
  }
  return(area)
}

thresholds <- c(0.02, 0.05, 0.10)
find_areas <- function(dat) {
  areas <- lapply(thresholds, merge_zones, dat = dat)
  names(areas) <- sprintf("merge moves >= %d%%", 100 * thresholds)
  return(areas)
}

# Score ---------------------------------------------------------------------

score_code <- function(dat, recode) {
  targets <- unique(recode(codes))
  res <- compare_totals(
    total_by(dat$w, recode(dat$parent), targets),
    total_by(dat$w, recode(dat$actual), targets)
  )
  return(res)
}

score_census <- function(dat) {
  moved <- dat |>
    summarise(w = sum(w), .by = zone) |>
    left_join(census_shares, by = c(zone = "in_2007")) |>
    # Zones without residents in the census keep the official parent.
    mutate(
      share = coalesce(share, 1),
      target = coalesce(target, parent_of(zone))
    )
  res <- compare_totals(
    total_by(moved$w * moved$share, moved$target, codes),
    total_by(dat$w, dat$actual, codes)
  )
  return(res)
}

score_options <- function(dat, areas) {
  res <- lapply(measures, \(m) {
    d <- filter(dat, measure == m)
    scores <- c(
      list(official = score_code(d, identity), census = score_census(d)),
      lapply(areas, \(area) score_code(d, \(zone) area[match(zone, codes)])),
      list(municipality = score_code(d, muni_of))
    )
    bind_rows(scores, .id = "option") |>
      mutate(measure = m, .after = option)
  })
  return(bind_rows(res))
}

areas <- find_areas(records)
in_sample <- score_options(records, areas)

# The merges above are chosen and scored with the same records. Here half of
# the households choose the merges and the other half score every option.
set.seed(20261225)
households <- unique(records$id_dom)
held_out <- lapply(seq_len(n_splits), \(i) {
  chosen <- sample(households, length(households) %/% 2)
  is_train <- records$id_dom %in% chosen
  score_options(records[!is_train, ], find_areas(records[is_train, ]))
}) |>
  bind_rows() |>
  summarise(
    across(c(zones, moved_pct, zones_gt_5pct, zones_gt_10pct), mean),
    .by = c(option, measure)
  ) |>
  rename_with(\(x) paste0("heldout_", x), -c(option, measure))

options_1997 <- left_join(in_sample, held_out, by = c("option", "measure"))
print(options_1997, digits = 3)

for (option in names(areas)) {
  size <- table(areas[[option]])
  cli::cli_inform(
    "{option}: {length(size)} areas, {sum(size[size > 1])} zones merged, \\
     largest has {max(size)}."
  )
}

# Test of the 5% merge with the census --------------------------------------

test_sets <- c(
  list("OD 2007" = filter(records, measure == "residents")),
  lapply(setNames(census, paste("Census", names(census))), \(dat) {
    dat |>
      filter(!is.na(in_1997), !is.na(in_2007), residents > 0) |>
      mutate(
        w = residents,
        parent = parent_of(in_2007),
        actual = if_else(is_real(in_1997, in_2007), in_1997, parent)
      )
  })
)
final <- areas[["merge moves >= 5%"]]
to_area <- \(zone) final[match(zone, codes)]

# `moved_pct` is the net error of the totals. `gross_pct` is the share of
# residents in another area, before opposite moves cancel. `every_overlap` also
# counts the overlaps under 1% of both zones.
score_test <- function(dat, recode) {
  is_off <- recode(dat$parent) != recode(dat$actual)
  res <- score_code(dat, recode) |>
    mutate(
      gross_pct = 100 * sum(dat$w[is_off]) / sum(dat$w),
      .after = moved_pct
    )
  return(res)
}

census_test <- lapply(test_sets, \(dat) {
  every_overlap <- mutate(dat, actual = in_1997)
  bind_rows(
    official = score_test(dat, identity),
    merged = score_test(dat, to_area),
    official_every_overlap = score_test(every_overlap, identity),
    merged_every_overlap = score_test(every_overlap, to_area),
    .id = "option"
  )
}) |>
  bind_rows(.id = "source")
print(census_test, digits = 3)

area_differences <- lapply(test_sets, \(dat) {
  area_codes <- unique(final)
  data.frame(
    code_area = area_codes,
    zones_1997 = as.vector(table(final)[as.character(area_codes)]),
    name_zone = zones$name_zone[match(area_codes, codes)],
    official = total_by(dat$w, to_area(dat$parent), area_codes),
    actual = total_by(dat$w, to_area(dat$actual), area_codes)
  )
}) |>
  bind_rows(.id = "source") |>
  mutate(
    difference = official - actual,
    difference_pct = if_else(actual > 0, 100 * difference / actual, NA)
  ) |>
  filter(difference != 0) |>
  arrange(source, desc(abs(difference)))

# Outputs -------------------------------------------------------------------

merged_areas <- data.frame(code_zone_1997 = codes, name_zone = zones$name_zone)
merged_areas[c("area_2pct", "area_5pct", "area_10pct")] <- areas

write_out(options_1997, "options_1997_2007.csv")
write_out(merged_areas, "merged_areas_1997_2007.csv")
write_out(census_test, "census_test_1997_2007.csv")
write_out(area_differences, "area_differences_1997_2007.csv")
