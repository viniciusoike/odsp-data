# Build the OD2023 travel tables
#
# Shapes three site tables and the trip microdata into the schema of the 2017
# travel artifact, with the 2017 shapers from `build_pod_travel_table.R`:
#   Tab21     -> travel_mode    trips attracted, by main mode and destination
#   Tab23     -> travel_motive  trips attracted, by motive and destination
#   Tab30     -> travel_od      total origin x destination matrix (527 zones)
#   microdata -> travel_time    mean trip duration, by trip type and origin
#
# Travel time comes from the microdata because Metrô's Tab20 is by zone of
# residence and swaps its "A pé" and "Bicicleta" headers. The 2017 table is the
# trip-weighted mean duration by origin zone, which `travel_time_by_origin()`
# reproduces exactly from the 2017 microdata.
#
# Source this file, then call `build_pod_travel_tables_2023()` on the site
# tables from `build_pod_tables_2023()` or `read_travel_tables_2023()` and the
# trips from `read_trips()`.

source(here::here("build", "build_pod_tables_2023.R"))
source(here::here("build", "build_pod_travel_table.R"))

# Category labels --------------------------------------------------------------
# Site-table column -> category label. The labels are the 2017 ones, so the
# 2017 groupings apply unchanged and the two waves stack. Two 2023 modes keep
# their 2017 label: Metrô's "Táxi não convencional/app" and "Passageiro de moto
# e de mototáxi".

travel_mode_labels_2023 <- c(
  mode_subway = "Metrô",
  mode_train = "Trem",
  mode_bus = "Ônibus",
  mode_charter = "Transporte fretado",
  mode_school_bus = "Transporte escolar",
  mode_car_driver = "Dirigindo automóvel",
  mode_car_passenger = "Passageiro de automóvel",
  mode_taxi = "Táxi convencional",
  mode_ridehail = "Táxi não convencional",
  mode_moto_driver = "Dirigindo moto",
  mode_moto_passenger = "Passageiro de moto",
  mode_bicycle = "Bicicleta",
  mode_walking = "A pé",
  mode_other = "Outros"
)

travel_motive_labels_2023 <- c(
  purpose_work_industry = "Trabalho Indústria",
  purpose_work_commerce = "Trabalho Comércio",
  purpose_work_services = "Trabalho Serviços",
  purpose_education = "Educação",
  purpose_shopping = "Compras",
  purpose_health = "Saúde",
  purpose_leisure = "Lazer",
  purpose_job_search = "Procurar Emprego",
  purpose_personal = "Assuntos Pessoais",
  purpose_meal = "Refeição"
)

# Trip types (`tipvg` codes 1-4), the same in 2017 and 2023.
trip_type_labels <- c("Coletivo", "Individual", "A pé", "Bicicleta")

# Readers ----------------------------------------------------------------------

#' Read the four site tables behind the 2023 travel tables
#'
#' @param sources Source paths from `od2023_sources()`.
#' @return A named list: `table_21`, `table_23`, `table_30`, the same names
#'   `build_pod_tables_2023()` gives them.
#' @keywords internal
#' @noRd
read_travel_tables_2023 <- function(sources = od2023_sources()) {
  dict <- build_dictionary_2023(sources)
  sheets <- c(
    table_21 = "Tab21",
    table_23 = "Tab23",
    table_30 = "Tab30"
  )
  lapply(sheets, \(sheet) pod_read_table(sources$workbook, sheet, dict))
}

#' Read the trip records of a POD microdata file
#'
#' Reads only the columns travel time needs and checks that the trip-type
#' codes carry the expected labels, so a relabelled file fails loudly.
#' @param path Path to the `.sav` file (2017 or 2023).
#' @return A tibble with `zona_o`, `tipvg`, `duracao` and `fe_via`.
#' @keywords internal
#' @noRd
read_trips <- function(path) {
  trips <- haven::read_sav(
    path,
    col_select = dplyr::matches("^(zona_o|tipvg|duracao|fe_via)$")
  )
  names(trips) <- tolower(names(trips))
  labels <- attr(trips$tipvg, "labels")
  if (!identical(unname(labels[trip_type_labels]), as.numeric(1:4))) {
    cli::cli_abort(
      "Unexpected trip-type labels in {.file {path}}: {.val {names(labels)}}."
    )
  }
  haven::zap_labels(trips)
}

#' Mean trip duration by origin zone and trip type
#'
#' The trip-weighted mean of `duracao` per origin zone and trip type. Records
#' without a positive trip weight (people who made no trips) are dropped, and a
#' zone with no trips of a type gets 0, as in the published 2017 table.
#' @param trips Output of `read_trips()`.
#' @param zones Zone codes to keep, in order.
#' @return A tibble with `code_zone`, `transport_mode`, `travel_time`.
#' @keywords internal
#' @noRd
travel_time_by_origin <- function(trips, zones) {
  means <- trips |>
    dplyr::filter(.data$fe_via > 0, !is.na(.data$tipvg)) |>
    dplyr::summarise(
      travel_time = stats::weighted.mean(.data$duracao, .data$fe_via),
      .by = c("zona_o", "tipvg")
    )

  tidyr::expand_grid(code_zone = as.integer(zones), tipvg = 1:4) |>
    dplyr::left_join(means, by = c(code_zone = "zona_o", "tipvg")) |>
    dplyr::transmute(
      code_zone = as.integer(.data$code_zone),
      transport_mode = trip_type_labels[.data$tipvg],
      travel_time = dplyr::coalesce(.data$travel_time, 0)
    )
}

#' Attracted trips by zone and category, long
#'
#' Metrô writes "-" for every cell of a zone that attracts no trips. The reader
#' then drops that zone's row (Tab21) or leaves it NA (Tab23), so those zones
#' come back as zero trips. Aborts when a zone with missing counts attracts
#' trips in the OD matrix.
#' @keywords internal
#' @noRd
attracted_long <- function(tbl, labels, name, attracted) {
  zones <- as.numeric(names(attracted))
  wide <- tibble::tibble(code_zone = zones) |>
    dplyr::left_join(
      dplyr::rename(tbl, code_zone = "zone_id_destination"),
      by = "code_zone"
    )

  blank <- rowSums(is.na(wide[names(labels)])) > 0
  bad <- zones[blank & attracted > 0]
  if (length(bad) > 0) {
    cli::cli_abort(
      "Zones {bad} have missing counts but attract trips in the OD matrix."
    )
  }
  wide[blank, names(labels)] <- 0

  wide |>
    tidyr::pivot_longer(
      dplyr::all_of(names(labels)),
      names_to = "column",
      values_to = "value"
    ) |>
    dplyr::transmute(
      code_zone = as.integer(.data$code_zone),
      !!name := unname(labels[.data$column]),
      value = .data$value
    )
}

# Builders ---------------------------------------------------------------------

#' Build the OD2023 travel tables
#'
#' @param tables Site tables with `table_21`, `table_23` and `table_30`, from
#'   `build_pod_tables_2023()` or `read_travel_tables_2023()`.
#' @param trips Trip records from `read_trips()`.
#' @return A named list with the structure of the 2017 `tbl_pod_travel.rds`:
#'   `travel_motive`, `travel_mode`, `travel_od`, `travel_time`.
#' @keywords internal
#' @noRd
build_pod_travel_tables_2023 <- function(tables, trips) {
  tab30 <- tables$table_30
  zones <- tab30$zone_id_origin
  attracted <- colSums(tab30[paste0("zone_dest_", zones)])
  names(attracted) <- zones

  mode <- attracted_long(
    tables$table_21,
    travel_mode_labels_2023,
    "mode",
    attracted
  )
  motive <- attracted_long(
    tables$table_23,
    travel_motive_labels_2023,
    "motive",
    attracted
  )

  od <- tab30 |>
    dplyr::select(-"total") |>
    tidyr::pivot_longer(
      -"zone_id_origin",
      names_to = "destination",
      names_prefix = "zone_dest_",
      values_to = "value"
    ) |>
    dplyr::transmute(
      origin = as.integer(.data$zone_id_origin),
      destination = as.integer(.data$destination),
      value = .data$value
    ) |>
    dplyr::arrange(.data$destination, .data$origin)

  time <- travel_time_by_origin(trips, zones)

  list(
    travel_motive = travel_motive_tables(motive),
    travel_mode = travel_mode_tables(mode),
    travel_od = travel_od_tables(od),
    travel_time = time
  )
}

#' Join the 2023 zone geometry to the travel tables
#'
#' Matches the 2017 `geo_pod_travel.rds`: `travel_time`, the one zone table at
#' the top of the list, becomes an `sf` with one row per zone and trip type;
#' the nested tables stay plain tibbles.
#' @param travel Output of `build_pod_travel_tables_2023()`.
#' @param zones The 2023 zones `sf` from `build_shapes_2023()`.
#' @keywords internal
#' @noRd
geo_pod_travel_2023 <- function(travel, zones) {
  travel$travel_time <- dplyr::left_join(
    dplyr::select(zones, "code_zone"),
    travel$travel_time,
    by = "code_zone"
  )
  travel
}
