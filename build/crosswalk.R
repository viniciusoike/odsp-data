# Build the 2017 <-> 2023 zone crosswalk
# Run from the odsp-data repo root:
#   Rscript build/crosswalk.R [out_dir]
#
# Writes data/crosswalk_2017_2023.csv.gz (tab-delimited, like the other
# .csv.gz artifacts): 527 zone pairs per direction, 1,054 rows.
#
# The pairs come from Metrô's official correspondence sheet
# (Corresp2017_2023_190225.xlsx, sheet "Correspondência"). Every 2023 zone
# nests in one 2017 zone, so 2023 -> 2017 is plain aggregation with weight 1.
# In 2017 -> 2023, 509 zones map one-to-one and 8 parents split into 18
# children. The split rows get two weights:
#   weight_pop  — the child's share of the parent's 2022 census population
#                 (IBGE tracts, V0001, assigned to 2023 zones by point on
#                 surface in EPSG:31983). For resident-based variables.
#   weight_jobs — the child's share of the parent's jobs in
#                 odsp::read_od_table(2023), NA as 0. For workplace-based
#                 variables.
# Zone names come from odsp::read_od_zones(); the sheet misspells two 2023 names.
#
# Requires: readxl, dplyr, sf, geobr, censobr, vroom, here, cli, odsp.
# The census tracts (geobr, simplified) are a large first download.

# Official correspondence ------------------------------------------------

#' Read Metrô's official 2017 -> 2023 zone correspondence
#'
#' @param path Path to `Corresp2017_2023_190225.xlsx`.
#' @return A tibble with `code_zone_2017`, `code_zone_2023` and
#'   `name_zone_2023`, one row per pair.
#' @keywords internal
#' @noRd
read_corresp_2023 <- function(path) {
  # Data start on row 7: 2017 code, 2023 code, 2023 name.
  raw <- readxl::read_excel(
    path,
    sheet = "Correspondência",
    range = readxl::cell_limits(c(7, 1), c(NA, 3)),
    col_names = c("code_zone_2017", "code_zone_2023", "name_zone_2023"),
    col_types = "text"
  )
  raw |>
    dplyr::filter(!is.na(code_zone_2017)) |>
    dplyr::mutate(
      code_zone_2017 = as.numeric(code_zone_2017),
      code_zone_2023 = as.numeric(code_zone_2023)
    )
}

# Census population by 2023 zone ----------------------------------------

#' Sum tract population by 2023 zone
#'
#' @param tracts `sf` census tracts with a `V0001` (residents) column.
#' @param zones_2023 `sf` 2023 zones with `code_zone`.
#' @return A tibble with `code_zone` and `pop`. Tracts whose point on
#'   surface falls outside every zone are dropped.
#' @keywords internal
#' @noRd
census_pop_by_zone <- function(tracts, zones_2023) {
  zones <- sf::st_transform(zones_2023, 31983)
  points <- sf::st_point_on_surface(
    sf::st_geometry(sf::st_transform(tracts, 31983))
  )
  hit <- sf::st_within(points, zones)
  zone_index <- vapply(hit, \(k) if (length(k)) k[[1]] else NA_integer_, 1L)

  tibble::tibble(
    code_zone = zones$code_zone[zone_index],
    pop = as.numeric(tracts$V0001)
  ) |>
    dplyr::filter(!is.na(code_zone)) |>
    dplyr::summarise(pop = sum(pop, na.rm = TRUE), .by = code_zone)
}

#' Download the 2022 census tracts of São Paulo state with their population
#'
#' @return An `sf` of tracts with `code_tract` and `V0001`.
#' @keywords internal
#' @noRd
read_census_tracts_2022 <- function() {
  tracts <- geobr::read_census_tract(
    year = 2022,
    code_tract = "SP",
    simplified = TRUE,
    showProgress = FALSE
  )
  pop <- censobr::read_tracts(2022, "Basico", showProgress = FALSE) |>
    dplyr::select(code_tract, V0001) |>
    dplyr::collect()

  tracts$code_tract <- as.character(tracts$code_tract)
  pop$code_tract <- as.character(pop$code_tract)
  # One population row per tract: a duplicate would shift the shares.
  dplyr::left_join(tracts, pop, by = "code_tract", relationship = "one-to-one")
}

# Crosswalk --------------------------------------------------------------

#' Build the 2017 <-> 2023 zone crosswalk
#'
#' @param corresp Output of `read_corresp_2023()`.
#' @param zones_2017 2017 zones with `code_zone` and `name_zone`.
#' @param zones_2023 2023 zones with `code_zone` and `name_zone`.
#' @param census_pop Census population by 2023 zone (`code_zone`, `pop`).
#' @param jobs_2023 Jobs by 2023 zone (`code_zone`, `jobs`).
#' @return A tibble with both directions; see `odsp::read_od_crosswalk()` for
#'   the columns.
#' @keywords internal
#' @noRd
build_crosswalk_2017_2023 <- function(
  corresp,
  zones_2017,
  zones_2023,
  census_pop,
  jobs_2023
) {
  names_2017 <- sf::st_drop_geometry(zones_2017) |>
    dplyr::select(code_zone_2017 = code_zone, name_zone_2017 = name_zone)
  names_2023 <- sf::st_drop_geometry(zones_2023) |>
    dplyr::select(code_zone_2023 = code_zone, name_zone_2023 = name_zone)

  share <- function(x) {
    x <- dplyr::coalesce(x, 0)
    x / sum(x)
  }

  forward <- corresp |>
    dplyr::select(-name_zone_2023) |>
    dplyr::left_join(names_2017, by = "code_zone_2017") |>
    dplyr::left_join(names_2023, by = "code_zone_2023") |>
    dplyr::left_join(
      dplyr::select(census_pop, code_zone_2023 = code_zone, pop),
      by = "code_zone_2023"
    ) |>
    dplyr::left_join(
      dplyr::select(jobs_2023, code_zone_2023 = code_zone, jobs),
      by = "code_zone_2023"
    ) |>
    dplyr::mutate(n_children = dplyr::n(), .by = code_zone_2017) |>
    dplyr::mutate(
      relation = dplyr::case_when(
        n_children > 1 ~ "split",
        code_zone_2017 == code_zone_2023 ~ "unchanged",
        .default = "renumbered"
      ),
      weight_pop = dplyr::if_else(relation == "split", share(pop), 1),
      weight_jobs = dplyr::if_else(relation == "split", share(jobs), 1),
      .by = code_zone_2017
    ) |>
    dplyr::transmute(
      year_from = 2017L,
      year_to = 2023L,
      code_zone_from = code_zone_2017,
      code_zone_to = code_zone_2023,
      name_zone_from = name_zone_2017,
      name_zone_to = name_zone_2023,
      relation,
      weight_pop,
      weight_jobs
    )

  # select() swaps the columns at once; mutate() would chain the renames.
  backward <- forward |>
    dplyr::select(
      year_from = year_to,
      year_to = year_from,
      code_zone_from = code_zone_to,
      code_zone_to = code_zone_from,
      name_zone_from = name_zone_to,
      name_zone_to = name_zone_from,
      relation
    ) |>
    dplyr::mutate(weight_pop = 1, weight_jobs = 1) |>
    dplyr::arrange(code_zone_from)

  crosswalk <- dplyr::bind_rows(forward, backward)
  check_crosswalk(crosswalk, corresp)
  crosswalk
}

#' Assert the crosswalk invariants
#'
#' @param crosswalk Output of `build_crosswalk_2017_2023()`.
#' @param corresp Output of `read_corresp_2023()`, the official pairs.
#' @return `crosswalk`, invisibly. Aborts on the first broken invariant.
#' @keywords internal
#' @noRd
check_crosswalk <- function(crosswalk, corresp) {
  fw <- crosswalk[crosswalk$year_from == 2017L, ]
  bw <- crosswalk[crosswalk$year_from == 2023L, ]
  years <- paste(crosswalk$year_from, crosswalk$year_to)
  # Relation implied by the official pairs.
  expected_relation <- corresp |>
    dplyr::mutate(
      relation = dplyr::case_when(
        dplyr::n() > 1 ~ "split",
        code_zone_2017 == code_zone_2023 ~ "unchanged",
        .default = "renumbered"
      ),
      .by = code_zone_2017
    )
  fw_key <- paste(fw$code_zone_from, fw$code_zone_to, fw$relation)
  # The 2023 -> 2017 rows mirror the 2017 -> 2023 rows exactly.
  mirror <- dplyr::select(
    bw,
    code_zone_from = code_zone_to,
    code_zone_to = code_zone_from,
    name_zone_from = name_zone_to,
    name_zone_to = name_zone_from,
    relation
  )
  fw_cols <- fw[names(mirror)]
  sums <- crosswalk |>
    dplyr::summarise(
      pop = sum(weight_pop),
      jobs = sum(weight_jobs),
      .by = c(year_from, code_zone_from)
    )
  key <- \(from, to) paste(from, to)

  stopifnot(
    "no NA" = !anyNA(crosswalk),
    "year pairs are 2017 -> 2023 or 2023 -> 2017" = all(
      years %in% c("2017 2023", "2023 2017")
    ),
    "2017 -> 2023 rows equal the official pairs" = setequal(
      paste(fw$code_zone_from, fw$code_zone_to),
      paste(corresp$code_zone_2017, corresp$code_zone_2023)
    ),
    "relation follows the official pairs" = setequal(
      fw_key,
      paste(
        expected_relation$code_zone_2017,
        expected_relation$code_zone_2023,
        expected_relation$relation
      )
    ),
    "2023 -> 2017 rows mirror 2017 -> 2023" = nrow(bw) == nrow(fw) &&
      nrow(dplyr::setdiff(fw_cols, mirror)) == 0,
    "unique pairs" = !anyDuplicated(
      crosswalk[c("year_from", "code_zone_from", "code_zone_to")]
    ),
    "weights in [0, 1]" = all(
      dplyr::between(crosswalk$weight_pop, 0, 1),
      dplyr::between(crosswalk$weight_jobs, 0, 1)
    ),
    "weights sum to 1" = all(abs(sums$pop - 1) < 1e-12),
    "weights sum to 1" = all(abs(sums$jobs - 1) < 1e-12),
    "2023 zones once" = !anyDuplicated(bw$code_zone_from),
    "2023 -> 2017 weight 1" = all(bw$weight_pop == 1, bw$weight_jobs == 1),
    "517 sources" = length(unique(fw$code_zone_from)) == 517,
    "527 targets" = length(unique(fw$code_zone_to)) == 527,
    "one source per target" = !anyDuplicated(fw$code_zone_to),
    "weights != 1 only in splits" = all(
      fw$relation == "split" | (fw$weight_pop == 1 & fw$weight_jobs == 1)
    ),
    "directions swap" = setequal(
      key(fw$code_zone_from, fw$code_zone_to),
      key(bw$code_zone_to, bw$code_zone_from)
    ),
    "relation counts" = identical(
      as.vector(table(fw$relation)[c("unchanged", "renumbered", "split")]),
      c(298L, 211L, 18L)
    )
  )
  invisible(crosswalk)
}

# Build ------------------------------------------------------------------

if (sys.nframe() == 0L) {
  source(here::here("build", "raw_dir.R"))

  args <- commandArgs(trailingOnly = TRUE)
  out_dir <- if (length(args) >= 1) args[[1]] else here::here("data")

  cli::cli_h1("2017 <-> 2023 zone crosswalk")

  corresp <- read_corresp_2023(
    odsp_raw_dir("2023", "rev_190225", "Corresp2017_2023_190225.xlsx")
  )
  zones_2023 <- odsp::read_od_zones(2023)
  census_pop <- census_pop_by_zone(read_census_tracts_2022(), zones_2023)
  jobs_2023 <- odsp::read_od_table(2023) |>
    dplyr::select(code_zone, jobs)

  crosswalk <- build_crosswalk_2017_2023(
    corresp,
    zones_2017 = odsp::read_od_zones(2017),
    zones_2023 = zones_2023,
    census_pop = census_pop,
    jobs_2023 = jobs_2023
  )

  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
  path <- file.path(out_dir, "crosswalk_2017_2023.csv.gz")
  vroom::vroom_write(crosswalk, path)
  cli::cli_alert_success("Wrote {.file {path}} ({nrow(crosswalk)} rows).")
}
