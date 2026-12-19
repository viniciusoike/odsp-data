suppressPackageStartupMessages({
  library(dplyr)
  library(sf)
})

audit_dir <- here::here("analysis", "stress-test-2017-2023")
source(file.path(audit_dir, "checks.R"))
source(here::here("build", "raw_dir.R"))

# Inputs -------------------------------------------------------------------

data_path <- function(...) {
  return(here::here("data", ...))
}

raw_2017 <- function(...) {
  return(odsp_raw_dir("metro", "od_2017", "Tabelas-OD2017", ...))
}

raw_2023 <- function(...) {
  return(odsp_raw_dir("2023", "rev_190225", ...))
}

files <- c(
  crosswalk = data_path("crosswalk_2017_2023.csv.gz"),
  zone_2017 = data_path("geo_pod.rds"),
  zone_2023 = data_path("geo_pod_2023.rds"),
  csv_2017 = data_path("tbl_pod.csv.gz"),
  csv_2023 = data_path("tbl_pod_2023.csv.gz"),
  od_2017 = data_path("tbl_pod_travel.rds"),
  od_2023 = data_path("tbl_pod_travel_2023.rds"),
  correspondence = raw_2023("Corresp2017_2023_190225.xlsx"),
  tab1_2017 = raw_2017("Tab01_OD2017.xlsx"),
  tab30_2017 = raw_2017("Tab30_OD2017.xlsx"),
  workbook_2023 = raw_2023("Tabelas_Site_OD2023_REV_190225.xlsx"),
  microdata_2017 = odsp_raw_dir(
    "metro",
    "od_2017",
    "Banco de Dados-OD2017",
    "OD_2017_v1.sav"
  ),
  microdata_2023 = raw_2023("Banco2023_divulgacao_190225.sav"),
  layout_2017 = odsp_raw_dir(
    "metro",
    "od_2017",
    "Banco de Dados-OD2017",
    "LAYOUT OD2017_v1.xlsx"
  ),
  layout_2023 = raw_2023("Layout_BD_OD2023_190225.xlsx"),
  income_2017 = raw_2017("Tab05_OD2017.xlsx"),
  mode_2017 = raw_2017("Tab21_OD2017.xlsx"),
  tract_extract = here::here(
    "analysis",
    "crosswalk-2017-2023",
    "output",
    "census_tracts.rds"
  )
)

absent <- files[!file.exists(files)]
if (length(absent)) {
  cli::cli_abort("Audit inputs missing: {.file {absent}}.")
}

read_sheet <- function(path, sheet) {
  return(readxl::read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  ))
}

read_tab1 <- function(path, sheet) {
  x <- read_sheet(path, sheet)
  ids <- suppressWarnings(as.integer(x[[1]]))
  zones <- which(!is.na(ids))
  total <- which(toupper(x[[1]]) == "TOTAL RMSP")
  out <- tibble::tibble(
    zone = ids[c(zones, total)],
    hh = suppressWarnings(as.numeric(x[[3]][c(zones, total)])),
    pop = suppressWarnings(as.numeric(x[[5]][c(zones, total)])),
    jobs = suppressWarnings(as.numeric(x[[7]][c(zones, total)])),
    trips = suppressWarnings(as.numeric(x[[9]][c(zones, total)]))
  )
  if (length(total) != 1L || anyDuplicated(out$zone)) {
    cli::cli_abort("Unexpected zone or Total RMSP rows in {.file {path}}.")
  }
  return(out)
}

read_tab30 <- function(path, sheet) {
  x <- read_sheet(path, sheet)
  total_column <- ncol(x)
  head <- which(tolower(x[[total_column]]) == "total")
  total <- which(tolower(x[[1]]) == "total")
  ids <- suppressWarnings(as.integer(x[[1]]))
  origins <- which(!is.na(ids))
  destinations <- 2:(total_column - 1L)
  if (length(head) != 1L || length(total) != 1L) {
    cli::cli_abort("Unexpected OD headers in {.file {path}}.")
  }
  return(list(
    origin = ids[origins],
    destination = as.integer(unlist(x[head, destinations])),
    matrix = matrix(
      as.numeric(as.matrix(x[origins, destinations])),
      nrow = length(origins)
    ),
    produced = as.numeric(x[[total_column]][origins]),
    attracted = as.numeric(unlist(x[total, destinations])),
    total = as.numeric(x[[total_column]][total])
  ))
}

read_trip_artifact <- function(path) {
  x <- readRDS(path)$travel_od$origin_destination
  return(select(
    x,
    origin = code_zone_origin,
    destination = code_zone_destination,
    trips = ntravel
  ))
}

crosswalk <- utils::read.delim(files[["crosswalk"]])
forward <- filter(crosswalk, year_from == 2017L, year_to == 2023L) |>
  rename(parent = code_zone_from, child = code_zone_to)
reverse <- filter(crosswalk, year_from == 2023L, year_to == 2017L) |>
  rename(child = code_zone_from, parent = code_zone_to)
raw_pairs <- readxl::read_excel(
  files[["correspondence"]],
  sheet = "Correspondência",
  skip = 6,
  col_names = FALSE,
  .name_repair = "minimal"
)
official <- tibble::tibble(
  parent = suppressWarnings(as.integer(raw_pairs[[1]])),
  child = suppressWarnings(as.integer(raw_pairs[[2]]))
)
official <- filter(official, !is.na(parent) | !is.na(child))

zones_2017 <- readRDS(files[["zone_2017"]])
zones_2023 <- readRDS(files[["zone_2023"]])
tab1 <- list(
  `2017` = read_tab1(files[["tab1_2017"]], "Tabela 1"),
  `2023` = read_tab1(files[["workbook_2023"]], "Tab1")
)
tab30 <- list(
  `2017` = read_tab30(files[["tab30_2017"]], "tabela 30"),
  `2023` = read_tab30(files[["workbook_2023"]], "Tab30")
)
od_2017 <- read_trip_artifact(files[["od_2017"]])
od_2023 <- read_trip_artifact(files[["od_2023"]])

# Documented trip definitions checked in the released records --------------

audit_trip_definitions <- function(path, year, zone_count) {
  records <- haven::read_sav(
    path,
    col_select = tidyselect::matches(
      "^(modo[1-4]|modoprin|motivo(_[od])?|mot_sres|fe_via|data|zona_[od])$",
      ignore.case = TRUE
    )
  )
  names(records) <- tolower(names(records))
  trips <- filter(
    records,
    is.finite(fe_via),
    fe_via > 0,
    zona_o %in% seq_len(zone_count),
    zona_d %in% seq_len(zone_count)
  )
  modes <- as.matrix(trips[paste0("modo", 1:4)])
  has_mode <- function(codes) {
    return(rowSums(matrix(modes %in% codes, nrow = nrow(modes))) > 0L)
  }
  mixed <- has_mode(9:10) & has_mode(11:12) & !has_mode(1:8)
  motive <- if (year == 2017L) trips$mot_sres else trips$motivo
  expected_motive <- if_else(
    trips$motivo_d == 8,
    trips$motivo_o,
    trips$motivo_d
  )
  date_format <- if (year == 2017L) "%d%m%Y" else "%Y-%m-%d"
  dates <- as.Date(trimws(trips$data), format = date_format)
  return(tibble::tibble(
    year,
    records = nrow(trips),
    weighted_trips = sum(trips$fe_via),
    mixed_car_taxi = sum(mixed),
    mixed_weighted = sum(trips$fe_via[mixed]),
    mixed_main_car = sum(trips$modoprin[mixed] %in% 9:10),
    mixed_main_taxi = sum(trips$modoprin[mixed] %in% 11:12),
    residence_as_purpose = sum(motive == 8, na.rm = TRUE),
    purpose_disagrees = sum(
      is.na(motive) | is.na(expected_motive) | motive != expected_motive
    ),
    main_motorcycle_taxi = if (year == 2023L) {
      sum(trips$modoprin == 15, na.rm = TRUE)
    } else {
      NA_integer_
    },
    earliest_record_date = min(dates, na.rm = TRUE),
    latest_record_date = max(dates, na.rm = TRUE)
  ))
}

trip_definitions <- bind_rows(
  audit_trip_definitions(files[["microdata_2017"]], 2017L, nrow(zones_2017)),
  audit_trip_definitions(files[["microdata_2023"]], 2023L, nrow(zones_2023))
)

# Geometry and independent census reconstruction ----------------------------

project_zones <- function(x, id) {
  x <- select(x, code_zone) |>
    rename(!!id := code_zone)
  return(sf::st_make_valid(sf::st_transform(x, 31983)))
}

cli::cli_inform("Checking geographic nesting and recomputing census shares.")
polygons_2017 <- project_zones(zones_2017, "parent")
polygons_2023 <- project_zones(zones_2023, "child")
overlay <- sf::st_intersection(polygons_2017, polygons_2023)
overlay$area <- as.numeric(sf::st_area(overlay))
area_2017 <- as.numeric(sf::st_area(polygons_2017))
area_2023 <- as.numeric(sf::st_area(polygons_2023))
overlay <- sf::st_drop_geometry(overlay) |>
  summarise(area = sum(area), .by = c(parent, child)) |>
  mutate(
    parent_share = area / area_2017[match(parent, polygons_2017$parent)],
    child_share = area / area_2023[match(child, polygons_2023$child)]
  )

tracts <- readRDS(files[["tract_extract"]])
points <- sf::st_point_on_surface(sf::st_geometry(tracts))
hits <- sf::st_within(points, polygons_2023)
hits_n <- lengths(hits)
first_hit <- vapply(
  hits,
  function(idx) {
    return(if (length(idx)) idx[[1]] else NA_integer_)
  },
  integer(1)
)
census <- tibble::tibble(
  child = polygons_2023$child[first_hit],
  residents = tracts$pop
)
census_total <- filter(census, !is.na(child)) |>
  summarise(residents = sum_observed(residents), .by = child)

official_2023 <- filter(tab1[["2023"]], !is.na(zone))
expected <- official |>
  left_join(census_total, by = "child", relationship = "many-to-one") |>
  left_join(
    select(official_2023, zone, jobs),
    by = c("child" = "zone"),
    relationship = "many-to-one"
  ) |>
  mutate(
    weight_pop = if (n() == 1L) {
      1
    } else {
      coalesce(residents, 0) / sum(residents, na.rm = TRUE)
    },
    weight_jobs = if (n() == 1L) {
      1
    } else {
      coalesce(jobs, 0) / sum(jobs, na.rm = TRUE)
    },
    .by = parent
  )

split <- filter(forward, relation == "split") |>
  select(parent, child, name_zone_to, weight_pop, weight_jobs)
split_geometry <- filter(polygons_2023, child %in% split$child)
split_tracts <- lengths(sf::st_intersects(tracts, split_geometry)) > 0
tract_parts <- sf::st_intersection(
  sf::st_make_valid(select(tracts[split_tracts, ], code_tract, pop, area_m2)),
  split_geometry
)
tract_parts$part_area <- as.numeric(sf::st_area(tract_parts))
area_census <- sf::st_drop_geometry(tract_parts) |>
  summarise(
    residents_area = sum(pop * part_area / area_m2, na.rm = TRUE),
    .by = child
  )
census_coverage <- tibble::tibble(
  status = c(
    "No containing zone",
    "Multiple containing zones",
    "Missing census population"
  ),
  tracts = c(sum(hits_n == 0), sum(hits_n > 1), sum(is.na(census$residents))),
  residents = c(
    sum(census$residents[hits_n == 0], na.rm = TRUE),
    sum(census$residents[hits_n > 1], na.rm = TRUE),
    NA_real_
  )
)

# Reconciliation and checks --------------------------------------------------

pop_columns <- c("hh", "pop", "jobs")
compare_wave <- function(zones, od, table1, table30, year) {
  survey <- sf::st_drop_geometry(zones) |>
    select(zone = code_zone, all_of(pop_columns))
  reference <- filter(table1, !is.na(zone))
  reference <- reference[match(survey$zone, reference$zone), ]
  official_total <- filter(table1, is.na(zone))
  numeric_cols <- c(pop_columns, "trips")
  actual <- c(
    vapply(survey[pop_columns], sum, 0, na.rm = TRUE),
    trips = sum(od$trips)
  )
  published <- unlist(official_total[numeric_cols], use.names = FALSE)
  cells <- table30$matrix[cbind(
    match(od$origin, table30$origin),
    match(od$destination, table30$destination)
  )]
  zone_delta <- vapply(
    pop_columns,
    function(m) {
      if (!same_missing(survey[[m]], reference[[m]])) {
        return(Inf)
      }
      return(max(abs(survey[[m]] - reference[[m]]), na.rm = TRUE))
    },
    0
  )
  return(list(
    total = tibble::tibble(year, metric = numeric_cols, published, actual),
    errors = c(
      zone_delta,
      od_cell = max(abs(od$trips - cells)),
      od_origin = max(abs(
        rowSums(table30$matrix) - table30$produced
      )),
      od_destination = max(abs(colSums(table30$matrix) - table30$attracted)),
      od_grand = abs(sum(od$trips) - table30$total)
    ),
    coverage = tibble::tibble(
      year,
      zone_keys = !anyDuplicated(survey$zone) &&
        setequal(survey$zone, reference$zone),
      od_keys = !anyDuplicated(od[c("origin", "destination")]) &&
        nrow(od) == nrow(survey)^2 &&
        setequal(od$origin, survey$zone) &&
        setequal(od$destination, survey$zone),
      legal_values = all(is.finite(od$trips) & od$trips >= 0) &&
        all(
          is.finite(as.matrix(survey[pop_columns])) |
            is.na(as.matrix(survey[pop_columns]))
        ) &&
        all(as.matrix(survey[pop_columns]) >= 0, na.rm = TRUE)
    )
  ))
}

core_csv_matches <- function(path, zones) {
  csv <- utils::read.delim(path)
  fields <- c(
    "code_zone",
    "hh",
    "pop",
    "jobs",
    "total_young",
    "total_adult",
    "total_elder",
    "share_young",
    "share_adult",
    "share_elder"
  )
  original <- sf::st_drop_geometry(zones)
  aligned <- original[match(csv$code_zone, original$code_zone), fields]
  return(
    !anyDuplicated(csv$code_zone) &&
      setequal(csv$code_zone, original$code_zone) &&
      isTRUE(all.equal(
        csv[fields],
        aligned,
        tolerance = 1e-10,
        check.attributes = FALSE
      ))
  )
}

wave_2017 <- compare_wave(
  zones_2017,
  od_2017,
  tab1[["2017"]],
  tab30[["2017"]],
  2017L
)
wave_2023 <- compare_wave(
  zones_2023,
  od_2023,
  tab1[["2023"]],
  tab30[["2023"]],
  2023L
)
totals <- bind_rows(wave_2017$total, wave_2023$total) |>
  mutate(delta = actual - published)
age_share_audit <- function(zones, year) {
  age <- c("young", "adult", "elder")
  x <- sf::st_drop_geometry(zones)
  counts <- as.matrix(x[paste0("total_", age)])
  reported <- as.matrix(x[paste0("share_", age)])
  positive <- rowSums(counts) > 0 & !is.na(rowSums(counts))
  total_share <- rowSums(reported[positive, , drop = FALSE])
  expected <- counts[positive, , drop = FALSE] / rowSums(counts)[positive]
  scale <- if (year == 2017L) 1 else 100
  return(tibble::tibble(
    year,
    eligible = sum(positive),
    median_share_sum = stats::median(total_share),
    wrong_within_zone = sum(
      rowSums(
        abs(reported[positive, , drop = FALSE] / scale - expected) > 1e-8
      ) >
        0
    ),
    expected_scale = scale
  ))
}
age_shares <- bind_rows(
  age_share_audit(zones_2017, 2017L),
  age_share_audit(zones_2023, 2023L)
)
trip_definitions <- trip_definitions |>
  left_join(
    select(filter(totals, metric == "trips"), year, published),
    by = "year",
    relationship = "one-to-one"
  ) |>
  mutate(weighted_delta = weighted_trips - published)
cell_error <- max(wave_2017$errors, wave_2023$errors)
od_common <- recode_od(od_2023, reverse)
origin_error <- max(abs(
  as.numeric(tapply(od_common$trips, od_common$origin, sum)) -
    as.numeric(tapply(
      tab30[["2023"]]$produced,
      reverse$parent[
        match(tab30[["2023"]]$origin, reverse$child)
      ],
      sum
    ))
))
destination_error <- max(abs(
  as.numeric(tapply(od_common$trips, od_common$destination, sum)) -
    as.numeric(tapply(
      tab30[["2023"]]$attracted,
      reverse$parent[
        match(tab30[["2023"]]$destination, reverse$child)
      ],
      sum
    ))
))

reverse_keys <- setequal(reverse$child, zones_2023$code_zone) &&
  setequal(reverse$parent, zones_2017$code_zone) &&
  !anyDuplicated(reverse$child) &&
  nrow(reverse) + nrow(forward) == nrow(crosswalk)
relations <- count(official, parent) |>
  right_join(official, by = "parent", relationship = "one-to-many") |>
  mutate(
    relation = if_else(
      n > 1L,
      "split",
      if_else(parent == child, "unchanged", "renumbered")
    )
  )
matches_labels <- function(x) {
  return(
    identical(
      x$name_zone_from,
      zones_2017$name_zone[match(x$parent, zones_2017$code_zone)]
    ) &&
      identical(
        x$name_zone_to,
        zones_2023$name_zone[match(x$child, zones_2023$code_zone)]
      )
  )
}
structural <- tibble::tibble(
  check = c(
    "Official pairs and complete back mapping",
    "Zone labels and relation types",
    "Polygon pairs after removing slivers under 1% of both zones",
    "Finite allocation weights and conservation by parent",
    "Weights reconstructed from census tracts and published jobs",
    "Published core counts, CSV parity, and OD cells",
    "Published totals and recoded OD margins"
  ),
  observed = c(
    sprintf("%d forward / %d reverse", nrow(forward), nrow(reverse)),
    sprintf("%d split links", nrow(split)),
    sprintf(
      "%d non-sliver pairs",
      sum(overlay$parent_share >= .01 | overlay$child_share >= .01)
    ),
    "Both forward weights sum to 1; reverse weights equal 1",
    sprintf("%d split weights per measure", nrow(split)),
    sprintf("Max cell or margin difference %.2g", cell_error),
    sprintf(
      "Max RMSP difference %.2g; max recoded margin difference %.2g",
      max(abs(totals$delta)),
      max(origin_error, destination_error)
    )
  ),
  passed = c(
    pairs_match(forward, official) &&
      pairs_match(reverse, official) &&
      reverse_keys,
    matches_labels(forward) &&
      matches_labels(rename(
        reverse,
        name_zone_from = name_zone_to,
        name_zone_to = name_zone_from
      )) &&
      identical(
        forward$relation,
        relations$relation[match(forward$child, relations$child)]
      ) &&
      identical(
        reverse$relation,
        relations$relation[match(reverse$child, relations$child)]
      ),
    pairs_match(
      filter(overlay, parent_share >= .01 | child_share >= .01),
      official
    ),
    weights_close(forward, c("weight_pop", "weight_jobs")) &&
      all(reverse$weight_pop == 1 & reverse$weight_jobs == 1),
    weights_match(forward, expected),
    core_csv_matches(files[["csv_2017"]], zones_2017) &&
      core_csv_matches(files[["csv_2023"]], zones_2023) &&
      isTRUE(cell_error <= 1e-6) &&
      all(unlist(wave_2017$coverage[-1])) &&
      all(unlist(wave_2023$coverage[-1])),
    all(abs(totals$delta) <= 1e-6) &&
      max(origin_error, destination_error) <= 1e-6 &&
      abs(sum(od_common$trips) - sum(od_2023$trips)) <= 1e-6
  )
)

# Coverage on 2017 geography -----------------------------------------------

baseline <- sf::st_drop_geometry(zones_2017) |>
  select(parent = code_zone, municipality = name_muni, all_of(pop_columns))
children <- sf::st_drop_geometry(zones_2023) |>
  select(child = code_zone, municipality_2023 = name_muni, all_of(pop_columns))
mapped <- left_join(
  select(reverse, parent, child),
  children,
  by = "child",
  relationship = "one-to-one"
)

local <- mapped |>
  summarise(
    n_children = n(),
    missing_children = sum(is.na(hh)),
    across(all_of(pop_columns), sum_observed),
    pop_zero_fill = sum(pop, na.rm = TRUE),
    .by = parent
  ) |>
  left_join(
    baseline,
    by = "parent",
    suffix = c("_23", "_17"),
    relationship = "one-to-one"
  ) |>
  mutate(
    coverage = case_when(
      missing_children == n_children ~ "All missing",
      missing_children > 0 ~ "Partly observed",
      TRUE ~ "All observed"
    ),
    growth_zero_fill = if_else(
      pop_17 > 0,
      100 * (pop_zero_fill / pop_17 - 1),
      NA_real_
    ),
    hh_size_17 = if_else(hh_17 > 0, pop_17 / hh_17, NA_real_),
    hh_size_23 = if_else(
      missing_children == 0L & hh_23 > 0,
      pop_23 / hh_23,
      NA_real_
    )
  )
coverage <- summarise(
  local,
  zones = n(),
  population_2017 = sum(pop_17),
  share_2017 = sum(pop_17) / sum(local$pop_17),
  census_2022 = sum(
    expected$residents[expected$parent %in% parent],
    na.rm = TRUE
  ),
  observed_population_2023 = sum_observed(pop_23),
  .by = coverage
)
municipal <- local |>
  summarise(
    parents = n(),
    parents_with_missing_children = sum(missing_children > 0),
    population_2017 = sum(pop_17),
    observed_population_2023 = sum_observed(pop_23),
    comparable_population_2017 = sum(pop_17[missing_children == 0]),
    comparable_population_2023 = sum_observed(pop_23[missing_children == 0]),
    jobs_2017 = sum(jobs_17),
    jobs_2023 = sum(jobs_23),
    .by = municipality
  ) |>
  mutate(
    baseline_excluded = 1 - comparable_population_2017 / population_2017,
    published_population_growth = observed_population_2023 /
      population_2017 -
      1,
    comparable_population_growth = comparable_population_2023 /
      comparable_population_2017 -
      1
  ) |>
  arrange(desc(baseline_excluded))

# Allocation scenarios on 2023 geography ------------------------------------

scenarios <- split |>
  left_join(
    select(overlay, parent, child, area),
    by = c("parent", "child"),
    relationship = "one-to-one"
  ) |>
  left_join(area_census, by = "child", relationship = "one-to-one") |>
  mutate(
    area = area / sum(area),
    census_area = coalesce(residents_area, 0) /
      sum(residents_area, na.rm = TRUE),
    main = as.numeric(row_number() == order(-weight_pop, child)[1]),
    .by = parent
  ) |>
  left_join(baseline, by = "parent", relationship = "many-to-one") |>
  left_join(
    children,
    by = "child",
    suffix = c("_17", "_23"),
    relationship = "one-to-one"
  )

sensitivity <- bind_rows(
  lapply(
    c(Population = "pop", Households = "hh", Jobs = "jobs"),
    function(metric) {
      is_jobs <- metric == "jobs"
      weight <- if (is_jobs) {
        scenarios$weight_jobs
      } else {
        scenarios$weight_pop
      }
      baseline <- scenarios[[paste0(metric, "_17")]]
      observed <- scenarios[[paste0(metric, "_23")]]
      return(tibble::tibble(
        parent = scenarios$parent,
        child = scenarios$child,
        zone = scenarios$name_zone_to,
        metric,
        observed,
        shipped = baseline * weight,
        census_area = if (is_jobs) {
          NA_real_
        } else {
          baseline * scenarios$census_area
        },
        zone_area = baseline * scenarios$area,
        main_child = baseline * scenarios$main
      ))
    }
  )
) |>
  mutate(
    ship_growth = if_else(
      shipped > 0,
      100 * (observed / shipped - 1),
      NA_real_
    ),
    area_growth = if_else(
      zone_area > 0,
      100 * (observed / zone_area - 1),
      NA_real_
    ),
    main_growth = if_else(
      main_child > 0,
      100 * (observed / main_child - 1),
      NA_real_
    ),
    tract_growth = if_else(
      census_area > 0,
      100 * (observed / census_area - 1),
      NA_real_
    ),
    reverses_area = (ship_growth < 0 & area_growth > 0) |
      (ship_growth > 0 & area_growth < 0),
    reverses_main = (ship_growth < 0 & main_growth > 0) |
      (ship_growth > 0 & main_growth < 0),
    reverses_tract = (ship_growth < 0 & tract_growth > 0) |
      (ship_growth > 0 & tract_growth < 0)
  )

# Fault injection on copies -------------------------------------------------

swap <- forward
rows <- which(swap$parent == split$parent[1])
swap$weight_pop[rows] <- rev(swap$weight_pop[rows])
filled_pop <- children$pop
filled_pop[is.na(filled_pop)] <- 0
mutations <- tibble::tibble(
  mutation = c(
    "Drop a pair",
    "Repeat a pair",
    "Swap split population weights",
    "Replace missing population with zero"
  ),
  detected = c(
    !pairs_match(forward[-1, ], official),
    !pairs_match(bind_rows(forward, forward[1, ]), official),
    weights_close(swap, c("weight_pop", "weight_jobs")) &&
      !weights_match(swap, expected),
    !same_missing(filled_pop, children$pop)
  )
)

manifest <- tibble::tibble(
  input = names(files),
  file = basename(files),
  bytes = file.info(files)$size,
  md5 = unname(tools::md5sum(files))
)
revision <- system2("git", c("rev-parse", "HEAD"), stdout = TRUE)
package_names <- c("dplyr", "sf", "readxl", "haven", "here", "testthat")
versions <- vapply(
  package_names,
  function(pkg) {
    return(as.character(utils::packageVersion(pkg)))
  },
  ""
)
saveRDS(
  list(
    revision = revision,
    manifest = manifest,
    r_version = R.version.string,
    versions = versions,
    spatial_versions = sf::sf_extSoftVersion(),
    structural = structural,
    totals = totals,
    trip_definitions = trip_definitions,
    age_shares = age_shares,
    mutations = mutations,
    census_coverage = census_coverage,
    census_assigned = sum(census_total$residents, na.rm = TRUE),
    overlap = filter(overlay, parent_share >= .01 | child_share >= .01),
    sensitivity = sensitivity,
    scenarios = scenarios,
    coverage = coverage,
    local = local,
    municipal = municipal,
    no_household = filter(mapped, is.na(hh)),
    municipal_mismatch = filter(
      mapped,
      municipality_2023 !=
        baseline$municipality[
          match(parent, baseline$parent)
        ]
    ),
    od_joint_cells = nrow(od_common),
    od_nonzero_cells = sum(od_common$trips > 0)
  ),
  file.path(audit_dir, "audit-results.rds")
)
cli::cli_alert_success(
  "Wrote audit-results.rds. {sum(structural$passed, na.rm = TRUE)}/{nrow(structural)} reconciliation checks passed."
)
