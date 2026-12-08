# Build the OD2023 travel tables
#
# Shapes four site tables into the schema of the 2017 travel artifact, with
# the 2017 shapers from `build_pod_travel_table.R`:
#   Tab20 -> travel_time    mean time of trips produced, by trip type and origin
#   Tab21 -> travel_mode    trips attracted, by main mode and destination
#   Tab23 -> travel_motive  trips attracted, by motive and destination
#   Tab30 -> travel_od      total origin x destination matrix (527 zones)
#
# Source this file, then call `build_pod_travel_tables_2023()` on the site
# tables from `build_pod_tables_2023()` or `read_travel_tables_2023()`.

source(here::here("build", "build_pod_tables_2023.R"))
source(here::here("build", "build_pod_travel_table.R"))

# Category labels --------------------------------------------------------------
# Site-table column -> category label. The labels are the 2017 ones, so the
# 2017 groupings apply unchanged. Two 2023 modes carry Metrô's new wording:
# "Táxi não convencional/app" (2017: "Táxi não convencional") and
# "Passageiro de moto/mototáxi" (2017: "Passageiro de moto").

travel_mode_labels_2023 <- c(
  mode_subway = "Metrô",
  mode_train = "Trem",
  mode_bus = "Ônibus",
  mode_charter = "Transporte fretado",
  mode_school_bus = "Transporte escolar",
  mode_car_driver = "Dirigindo automóvel",
  mode_car_passenger = "Passageiro de automóvel",
  mode_taxi = "Táxi convencional",
  mode_ridehail = "Táxi não convencional/app",
  mode_moto_driver = "Dirigindo moto",
  mode_moto_passenger = "Passageiro de moto/mototáxi",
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

travel_time_labels_2023 <- c(
  avg_time_public = "Coletivo",
  avg_time_private = "Individual",
  avg_time_walking = "A pé",
  avg_time_bicycle = "Bicicleta"
)

# Readers ----------------------------------------------------------------------

#' Read the four site tables behind the 2023 travel tables
#'
#' @param sources Source paths from `od2023_sources()`.
#' @return A named list: `table_20`, `table_21`, `table_23`, `table_30`, the
#'   same names `build_pod_tables_2023()` gives them.
#' @keywords internal
#' @noRd
read_travel_tables_2023 <- function(sources = od2023_sources()) {
  dict <- build_dictionary_2023(sources)
  sheets <- c(
    table_20 = "Tab20",
    table_21 = "Tab21",
    table_23 = "Tab23",
    table_30 = "Tab30"
  )
  lapply(sheets, \(sheet) pod_read_table(sources$workbook, sheet, dict))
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
#' @param tables Site tables with `table_20`, `table_21`, `table_23` and
#'   `table_30`, from `build_pod_tables_2023()` or `read_travel_tables_2023()`.
#' @return A named list with the structure of the 2017 `tbl_pod_travel.rds`:
#'   `travel_motive`, `travel_mode`, `travel_od`, `travel_time`.
#' @keywords internal
#' @noRd
build_pod_travel_tables_2023 <- function(tables) {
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

  # Zones whose residents Metrô did not survey have no travel time (NA).
  time <- tibble::tibble(zone_id_origin = zones) |>
    dplyr::left_join(tables$table_20, by = "zone_id_origin") |>
    tidyr::pivot_longer(
      dplyr::all_of(names(travel_time_labels_2023)),
      names_to = "column",
      values_to = "travel_time"
    ) |>
    dplyr::transmute(
      code_zone = as.integer(.data$zone_id_origin),
      transport_mode = unname(travel_time_labels_2023[.data$column]),
      travel_time = .data$travel_time
    )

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
