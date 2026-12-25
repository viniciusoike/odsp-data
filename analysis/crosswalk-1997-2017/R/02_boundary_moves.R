# 02. Boundary moves that the official correspondences do not list ---------
# Metrô's tables give each newer zone one older parent. The maps show pieces of
# newer zones inside other older zones. This script counts the residents, jobs
# and trips in those pieces, by comparing the older polygon of each point with
# the official parent of its zone.
# Writes correspondence_check.csv, unlisted_pieces.csv, boundary_moves.csv,
# zone_differences.csv and move_sensitivity.csv.

source(here::here("analysis", "crosswalk-1997-2017", "R", "_common.R"))

zones <- readRDS(out_path("zones.rds"))
pairs <- readRDS(out_path("pairs.rds"))
points <- readRDS(out_path("points.rds"))
tracts <- readRDS(out_path("tracts.rds"))

# Structure of the official tables ------------------------------------------

check_pairs <- function(name) {
  wave <- strsplit(name, "-")[[1]]
  official <- pairs[[name]]$official
  pieces <- pairs[[name]]$pieces
  unlisted <- filter(pieces, !is_listed)
  children <- count(official, old)
  res <- data.frame(
    pair = name,
    pairs = nrow(official),
    old_zones = nrow(zones[[wave[1]]]),
    new_zones = nrow(zones[[wave[2]]]),
    covers_all_zones = setequal(official$old, zones[[wave[1]]]$code_zone) &&
      setequal(official$new, zones[[wave[2]]]$code_zone),
    new_zones_with_two_parents = sum(duplicated(official$new)),
    old_zones_split = sum(children$n > 1),
    unlisted_ge_1pct = sum(unlisted$share >= 0.01),
    unlisted_ge_5pct = sum(unlisted$share >= 0.05),
    unlisted_ge_10pct = sum(unlisted$share >= 0.10),
    unlisted_ge_25pct = sum(unlisted$share >= 0.25),
    area_in_official_parent = with(pieces, sum(area[is_listed]) / sum(area))
  )
  return(res)
}

correspondence_check <- bind_rows(lapply(names(pairs), check_pairs))

unlisted_pieces <- lapply(names(pairs), \(name) {
  wave <- strsplit(name, "-")[[1]]
  names_old <- sf::st_drop_geometry(zones[[wave[1]]])
  names_new <- sf::st_drop_geometry(zones[[wave[2]]])
  pairs[[name]]$pieces |>
    filter(!is_listed, share >= 0.05) |>
    transmute(
      pair = name,
      old,
      name_old = names_old$name_zone[match(old, names_old$code_zone)],
      new,
      name_new = names_new$name_zone[match(new, names_new$code_zone)],
      area_ha = area / 1e4,
      share_old,
      share_new
    ) |>
    arrange(desc(pmax(share_old, share_new)))
})

# Moves ---------------------------------------------------------------------

# Adds the official parent and the older zone the point is really in. A point
# counts as moved when its newer polygon agrees with its zone code, so that a
# geocoding error is not a move, and when the piece is not a sliver. Points
# outside either map have no polygon to compare, so they never count as moved.
find_moves <- function(
  dat,
  name,
  official = pairs[[name]]$official,
  min_share = sliver_share
) {
  wave <- strsplit(name, "-")[[1]]
  real_pieces <- filter(pairs[[name]]$pieces, share >= min_share)
  in_old <- dat[[paste0("in_", wave[1])]]
  in_new <- dat[[paste0("in_", wave[2])]]

  res <- dat |>
    mutate(
      parent = official$old[match(zone, official$new)],
      off_parent = !is.na(in_old) & in_old != parent,
      is_moved = off_parent &
        in_new %in% zone &
        in_new == zone &
        paste(in_old, zone) %in% paste(real_pieces$old, real_pieces$new),
      actual = if_else(is_moved, in_old, parent)
    )
  return(res)
}

census_measure <- function(year, wave) {
  res <- tracts[[year]] |>
    mutate(
      measure = "residents",
      zone = .data[[paste0("in_", wave)]],
      w = residents
    ) |>
    filter(!is.na(zone), w > 0)
  return(res)
}

sources <- list(
  list(pair = "1997-2007", source = "OD 2007", data = points[["2007"]]),
  list(
    pair = "1997-2007",
    source = "Census 2000",
    data = census_measure("2000", "2007")
  ),
  list(
    pair = "1997-2007",
    source = "Census 2010",
    data = census_measure("2010", "2007")
  ),
  list(pair = "2007-2017", source = "OD 2017", data = points[["2017"]]),
  list(
    pair = "2007-2017",
    source = "Census 2010",
    data = census_measure("2010", "2017")
  )
)

summaries <- list()
differences <- list()
for (s in sources) {
  old_wave <- strsplit(s$pair, "-")[[1]][1]
  old_zones <- zones[[old_wave]]
  located <- find_moves(s$data, s$pair)

  for (m in unique(located$measure)) {
    dat <- filter(located, measure == m)
    official <- total_by(dat$w, dat$parent, old_zones$code_zone)
    actual <- total_by(dat$w, dat$actual, old_zones$code_zone)
    summaries[[length(summaries) + 1]] <- data.frame(
      pair = s$pair,
      source = s$source,
      measure = m,
      total = sum(dat$w),
      moved_records = sum(dat$is_moved),
      moved_gross_pct = 100 * sum(dat$w[dat$is_moved]) / sum(dat$w),
      off_parent_pct = 100 * sum(dat$w[dat$off_parent]) / sum(dat$w),
      compare_totals(official, actual)
    )
    differences[[length(differences) + 1]] <- data.frame(
      pair = s$pair,
      source = s$source,
      measure = m,
      code_zone = old_zones$code_zone,
      name_zone = old_zones$name_zone,
      official,
      actual
    ) |>
      mutate(
        difference = official - actual,
        difference_pct = if_else(actual > 0, 100 * difference / actual, NA)
      ) |>
      filter(difference != 0) |>
      arrange(desc(abs(difference)))
  }
}
boundary_moves <- bind_rows(summaries)
zone_differences <- bind_rows(differences)

# Sensitivity ---------------------------------------------------------------

# The size of the moves depends on which overlaps count as drawing noise and,
# for 1997-2007, on which of Metrô's two sheets gives the parent of zone 368.
rescore <- function(s, min_share, sheet = "official") {
  old_zones <- zones[[strsplit(s$pair, "-")[[1]][1]]]$code_zone
  located <- find_moves(s$data, s$pair, pairs[[s$pair]][[sheet]], min_share)
  res <- lapply(unique(located$measure), \(m) {
    dat <- filter(located, measure == m)
    data.frame(
      pair = s$pair,
      measure = m,
      sheet = sheet,
      min_share,
      moved_gross_pct = 100 * sum(dat$w[dat$is_moved]) / sum(dat$w),
      compare_totals(
        total_by(dat$w, dat$parent, old_zones),
        total_by(dat$w, dat$actual, old_zones)
      )
    )
  })
  return(bind_rows(res))
}

surveys <- Filter(\(s) startsWith(s$source, "OD"), sources)
move_sensitivity <- bind_rows(
  lapply(surveys, \(s) {
    bind_rows(lapply(c(0, 0.005, 0.01, 0.02, 0.05), \(x) rescore(s, x)))
  }),
  rescore(surveys[[1]], sliver_share, sheet = "official_long")
)
print(move_sensitivity, digits = 3)

print(correspondence_check)
print(boundary_moves, digits = 3)

# Outputs -------------------------------------------------------------------

write_out(correspondence_check, "correspondence_check.csv")
write_out(bind_rows(unlisted_pieces), "unlisted_pieces.csv")
write_out(boundary_moves, "boundary_moves.csv")
write_out(zone_differences, "zone_differences.csv")
write_out(move_sensitivity, "move_sensitivity.csv")
