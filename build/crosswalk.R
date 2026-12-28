# Build the zone crosswalks between consecutive survey waves
# Run from the odsp-data repo root:
#   Rscript build/crosswalk.R [2007-2017] [2017-2023] [out_dir]
#
# Builds both pairs unless the call names one, which then needs only the raw
# files of that pair. Writes two tab-delimited files, like the other .csv.gz artifacts:
#   data/crosswalk_2007_2017.csv.gz — 517 zone pairs per direction, 1,034 rows
#   data/crosswalk_2017_2023.csv.gz — 527 zone pairs per direction, 1,054 rows
#
# The pairs come from Metrô's official correspondence sheets. Every newer zone
# has one older parent, so newer -> older is plain aggregation with weight 1.
# In older -> newer, most zones map one-to-one and the rest split: 48 zones of
# 2007 into 105 and 8 zones of 2017 into 18. The split rows get two weights:
#   weight_pop  — the child's share of the parent's census residents (IBGE
#                 tracts, assigned to zones by point on surface in EPSG:31983).
#                 For resident-based variables.
#   weight_jobs — the child's share of the parent's jobs in
#                 odsp::read_od_table() for the newer wave, NA as 0. For
#                 workplace-based variables.
# 2007 -> 2017 uses the 2010 census and 2017 -> 2023 the 2022 census.
# analysis/ compares these weights with the alternatives.
# Zone names come from odsp::read_od_zones() and, for 2007, from Metrô's map;
# the 2017-2023 sheet misspells two 2023 names.
#
# Requires: readxl, dplyr, sf, geobr, censobr, vroom, here, cli, odsp.
# The census tracts (geobr, simplified) are a large first download.

# Official correspondence ------------------------------------------------

#' Read one of Metrô's official zone correspondences
#'
#' @param path Path to the 2007-2017 or the 2017-2023 workbook.
#' @return A tibble with `code_zone_from` (older wave), `code_zone_to` (newer
#'   wave) and `name_zone_to`, one row per pair.
#' @keywords internal
#' @noRd
read_corresp <- function(path) {
  # Data start on row 7: older code, newer code, newer name.
  raw <- readxl::read_excel(
    path,
    sheet = "Correspondência",
    range = readxl::cell_limits(c(7, 1), c(NA, 3)),
    col_names = c("code_zone_from", "code_zone_to", "name_zone_to"),
    col_types = "text"
  )
  raw |>
    dplyr::filter(!is.na(code_zone_from)) |>
    dplyr::mutate(
      code_zone_from = as.numeric(code_zone_from),
      code_zone_to = as.numeric(code_zone_to)
    )
}

# The file name has non-ASCII characters whose encoding varies by system, so
# the 2007-2017 workbook is found by pattern.
path_corresp_2007 <- function() {
  list.files(
    odsp_raw_dir("metro", "od_2017", "Banco de Dados-OD2017"),
    pattern = "^CORRESP.*\\.xlsx$",
    full.names = TRUE
  )
}

#' Read the codes and names of the 2007 zones from Metrô's map
#'
#' @return A tibble with `code_zone` and `name_zone`.
#' @keywords internal
#' @noRd
read_zone_names_2007 <- function() {
  path <- odsp_raw_dir(
    "metro",
    "od_2007",
    "Mapas-OD2007",
    "Shape-OD2007",
    "Zonas2007_region.shp"
  )
  sf::st_read(path, quiet = TRUE) |>
    sf::st_drop_geometry() |>
    tibble::as_tibble() |>
    dplyr::transmute(
      code_zone = as.numeric(Zona07),
      name_zone = NomeZona07
    )
}

# Census population by zone ---------------------------------------------

#' Sum tract population by zone
#'
#' @param tracts `sf` census tracts with a `residents` column.
#' @param zones `sf` zones with `code_zone`.
#' @return A tibble with `code_zone` and `pop`. Tracts whose point on
#'   surface falls outside every zone are dropped.
#' @keywords internal
#' @noRd
census_pop_by_zone <- function(tracts, zones) {
  zones <- sf::st_transform(zones, 31983)
  points <- sf::st_point_on_surface(
    sf::st_geometry(sf::st_transform(tracts, 31983))
  )
  hit <- sf::st_within(points, zones)
  zone_index <- vapply(hit, \(k) if (length(k)) k[[1]] else NA_integer_, 1L)

  tibble::tibble(
    code_zone = zones$code_zone[zone_index],
    pop = as.numeric(tracts$residents)
  ) |>
    dplyr::filter(!is.na(code_zone)) |>
    dplyr::summarise(pop = sum(pop, na.rm = TRUE), .by = code_zone)
}

#' Download the census tracts of São Paulo state with their population
#'
#' @param year Census year, 2010 or 2022.
#' @return An `sf` of tracts with `code_tract` and `residents`.
#' @keywords internal
#' @noRd
read_census_tracts <- function(year) {
  # 2010: residents of permanent private households. 2022: all residents.
  variable <- c("2010" = "V002", "2022" = "V0001")[[as.character(year)]]
  tracts <- geobr::read_census_tract(
    year = year,
    code_tract = "SP",
    simplified = TRUE,
    showProgress = FALSE
  )
  pop <- censobr::read_tracts(year, "Basico", showProgress = FALSE) |>
    dplyr::select(code_tract, residents = dplyr::all_of(variable)) |>
    dplyr::collect()

  tracts$code_tract <- as.character(tracts$code_tract)
  pop$code_tract <- as.character(pop$code_tract)
  # One population row per tract: a duplicate would shift the shares.
  dplyr::left_join(tracts, pop, by = "code_tract", relationship = "one-to-one")
}

# Crosswalk --------------------------------------------------------------

#' Build the zone crosswalk between two consecutive waves
#'
#' @param corresp Output of `read_corresp()`.
#' @param years The older and the newer wave, as integers.
#' @param zones_from,zones_to Zones of the older and the newer wave, with
#'   `code_zone` and `name_zone`.
#' @param census_pop Census population by newer zone (`code_zone`, `pop`).
#' @param jobs Jobs by newer zone (`code_zone`, `jobs`).
#' @return A tibble with both directions; see `odsp::read_od_crosswalk()` for
#'   the columns.
#' @keywords internal
#' @noRd
build_crosswalk <- function(
  corresp,
  years,
  zones_from,
  zones_to,
  census_pop,
  jobs
) {
  stopifnot(
    "the sheet lists every source zone" = setequal(
      corresp$code_zone_from,
      zones_from$code_zone
    ),
    "the sheet lists every target zone" = setequal(
      corresp$code_zone_to,
      zones_to$code_zone
    )
  )
  names_from <- sf::st_drop_geometry(zones_from) |>
    dplyr::select(code_zone_from = code_zone, name_zone_from = name_zone)
  names_to <- sf::st_drop_geometry(zones_to) |>
    dplyr::select(code_zone_to = code_zone, name_zone_to = name_zone)

  share <- function(x) {
    x <- dplyr::coalesce(x, 0)
    x / sum(x)
  }

  forward <- corresp |>
    dplyr::select(code_zone_from, code_zone_to) |>
    dplyr::left_join(names_from, by = "code_zone_from") |>
    dplyr::left_join(names_to, by = "code_zone_to") |>
    dplyr::left_join(
      dplyr::select(census_pop, code_zone_to = code_zone, pop),
      by = "code_zone_to"
    ) |>
    dplyr::left_join(
      dplyr::select(jobs, code_zone_to = code_zone, jobs),
      by = "code_zone_to"
    ) |>
    dplyr::mutate(n_children = dplyr::n(), .by = code_zone_from) |>
    dplyr::mutate(
      relation = dplyr::case_when(
        n_children > 1 ~ "split",
        code_zone_from == code_zone_to ~ "unchanged",
        .default = "renumbered"
      ),
      weight_pop = dplyr::if_else(relation == "split", share(pop), 1),
      weight_jobs = dplyr::if_else(relation == "split", share(jobs), 1),
      .by = code_zone_from
    ) |>
    dplyr::transmute(
      year_from = years[[1]],
      year_to = years[[2]],
      code_zone_from,
      code_zone_to,
      name_zone_from,
      name_zone_to,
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
#' @param crosswalk Output of `build_crosswalk()`.
#' @param corresp Output of `read_corresp()`, the official pairs.
#' @return `crosswalk`, invisibly. Aborts on the first broken invariant.
#' @keywords internal
#' @noRd
check_crosswalk <- function(crosswalk, corresp) {
  older <- min(crosswalk$year_from)
  newer <- max(crosswalk$year_from)
  fw <- crosswalk[crosswalk$year_from == older, ]
  bw <- crosswalk[crosswalk$year_from == newer, ]
  years <- paste(crosswalk$year_from, crosswalk$year_to)
  # Relation implied by the official pairs.
  expected_relation <- corresp |>
    dplyr::mutate(
      relation = dplyr::case_when(
        dplyr::n() > 1 ~ "split",
        code_zone_from == code_zone_to ~ "unchanged",
        .default = "renumbered"
      ),
      .by = code_zone_from
    )
  fw_key <- paste(fw$code_zone_from, fw$code_zone_to, fw$relation)
  # The newer -> older rows mirror the older -> newer rows exactly.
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
    "year pairs are the two directions of one pair" = all(
      years %in% c(paste(older, newer), paste(newer, older))
    ),
    "older -> newer rows equal the official pairs" = setequal(
      paste(fw$code_zone_from, fw$code_zone_to),
      paste(corresp$code_zone_from, corresp$code_zone_to)
    ),
    "relation follows the official pairs" = setequal(
      fw_key,
      paste(
        expected_relation$code_zone_from,
        expected_relation$code_zone_to,
        expected_relation$relation
      )
    ),
    "newer -> older rows mirror older -> newer" = nrow(bw) == nrow(fw) &&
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
    "newer zones once" = !anyDuplicated(bw$code_zone_from),
    "newer -> older weight 1" = all(bw$weight_pop == 1, bw$weight_jobs == 1),
    "one source per target" = !anyDuplicated(fw$code_zone_to),
    "weights != 1 only in splits" = all(
      fw$relation == "split" | (fw$weight_pop == 1 & fw$weight_jobs == 1)
    ),
    "directions swap" = setequal(
      key(fw$code_zone_from, fw$code_zone_to),
      key(bw$code_zone_to, bw$code_zone_from)
    )
  )
  invisible(crosswalk)
}

# Build ------------------------------------------------------------------

if (sys.nframe() == 0L) {
  source(here::here("build", "raw_dir.R"))

  args <- commandArgs(trailingOnly = TRUE)
  pairs <- intersect(args, c("2007-2017", "2017-2023"))
  out_dir <- setdiff(args, pairs)
  if (length(pairs) == 0) {
    pairs <- c("2007-2017", "2017-2023")
  }
  if (length(out_dir) == 0) {
    out_dir <- here::here("data")
  }
  stopifnot("one output directory" = length(out_dir) == 1)

  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  write_crosswalk <- function(crosswalk, file) {
    path <- file.path(out_dir, file)
    vroom::vroom_write(crosswalk, path)
    cli::cli_alert_success("Wrote {.file {path}} ({nrow(crosswalk)} rows).")
  }

  zones_2017 <- odsp::read_od_zones(2017)

  if ("2007-2017" %in% pairs) {
    cli::cli_h1("2007 <-> 2017 zone crosswalk")
    build_crosswalk(
      read_corresp(path_corresp_2007()),
      years = c(2007L, 2017L),
      zones_from = read_zone_names_2007(),
      zones_to = zones_2017,
      census_pop = census_pop_by_zone(read_census_tracts(2010), zones_2017),
      jobs = odsp::read_od_table(2017)
    ) |>
      write_crosswalk("crosswalk_2007_2017.csv.gz")
  }

  if ("2017-2023" %in% pairs) {
    cli::cli_h1("2017 <-> 2023 zone crosswalk")
    zones_2023 <- odsp::read_od_zones(2023)
    build_crosswalk(
      read_corresp(
        odsp_raw_dir("2023", "rev_190225", "Corresp2017_2023_190225.xlsx")
      ),
      years = c(2017L, 2023L),
      zones_from = zones_2017,
      zones_to = zones_2023,
      census_pop = census_pop_by_zone(read_census_tracts(2022), zones_2023),
      jobs = odsp::read_od_table(2023)
    ) |>
      write_crosswalk("crosswalk_2017_2023.csv.gz")
  }
}
