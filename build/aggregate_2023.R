# Aggregate the OD2023 site tables into the curated zone-level schema
#
# Produces the same 77-column wide frame as the 2017 `tbl_pod` artifact so
# `read_od_table(year = 2023)` returns a schema identical to 2017. The 2023 site
# tables are already zone-level; the editorial band definitions (age, education,
# income, jobs) line up with the 2017 roll-ups, so the mappings below mirror the
# 2017 `pod_table_*` builders. Age shares are within-zone; the published 2017
# age shares are not (a known 2017 bug).
#
# EDITORIAL NOTE — income is left NOMINAL (R$ of October 2023). The 2017
# builder multiplies income by an IPC-FIPE factor of 1.1609; there is no 2023
# equivalent baked in here. Decide on a deflator before comparing 2017 and 2023
# income in real terms.

#' Add `share_*` columns as each `total_*` over their row sum
#' @keywords internal
#' @noRd
add_shares <- function(df, total_cols) {
  denom <- rowSums(df[total_cols], na.rm = TRUE)
  shares <- setNames(
    as.data.frame(lapply(df[total_cols], function(x) x / denom)),
    sub("^total_", "share_", total_cols)
  )
  dplyr::bind_cols(df, shares)
}

#' Aggregate OD2023 site tables into the curated zone frame
#'
#' @param tables Named list from `build_pod_tables_2023()`.
#' @param zones The 2023 zones `sf` from `build_shapes_2023()` (for identity
#'   columns + `area_ha` used in densities).
#' @return A tibble keyed by `code_zone` with the curated columns (no geometry).
#' @keywords internal
#' @noRd
aggregate_pod_tables_2023 <- function(tables, zones) {
  key <- "code_zone"
  rz <- function(df) dplyr::rename(df, code_zone = zone_id)

  area <- sf::st_drop_geometry(zones)[, c("code_zone", "area_ha")]

  ## Overall (table_01) ----
  overall <- tables$table_01 |>
    rz() |>
    dplyr::select(
      code_zone,
      hh = households,
      fami = families,
      pop = population,
      jobs = jobs,
      cars = private_vehicles
    ) |>
    dplyr::left_join(area, by = key) |>
    # Zones Metrô did not survey have no households; the REV workbook still
    # writes 0 families and 0 cars there. Make every resident-based value NA.
    dplyr::mutate(
      fami = dplyr::if_else(is.na(hh), NA, fami),
      cars = dplyr::if_else(is.na(hh), NA, cars)
    ) |>
    dplyr::mutate(
      pop_household = pop / hh,
      car_rate = cars / fami,
      pop_density = pop / area_ha,
      jobs_density = jobs / area_ha
    ) |>
    dplyr::select(-area_ha)

  ## Demographic / age (table_02) ----
  # young = 0-14 (first 4 bands), adult = 15-59 (next 6), elder = 60+ (last).
  age <- tables$table_02 |>
    rz() |>
    dplyr::mutate(
      code_zone,
      total_young = pop_age_0_3 + pop_age_4_6 + pop_age_7_10 + pop_age_11_14,
      total_adult = pop_age_15_17 +
        pop_age_18_22 +
        pop_age_23_29 +
        pop_age_30_39 +
        pop_age_40_49 +
        pop_age_50_59,
      total_elder = pop_age_60plus,
      .keep = "none"
    )
  age_tot <- age$total_young + age$total_adult + age$total_elder
  age <- age |>
    dplyr::mutate(
      share_young = total_young / age_tot,
      share_adult = total_adult / age_tot,
      share_elder = total_elder / age_tot,
      aging_index = total_elder / total_young,
      dry = total_adult / total_young,
      dre = total_adult / total_elder,
      dependency_ratio = dry + dre
    )

  ## Education (table_03) ----
  educ <- tables$table_03 |>
    rz() |>
    dplyr::mutate(
      code_zone,
      total_educ_analf = educ_illiterate,
      total_educ_fund = educ_primary_incomplete + educ_middle_incomplete,
      total_educ_medio = educ_highschool_incomplete,
      total_educ_superior = educ_college_complete,
      .keep = "none"
    )
  educ <- add_shares(
    educ,
    c(
      "total_educ_analf",
      "total_educ_fund",
      "total_educ_medio",
      "total_educ_superior"
    )
  )

  ## Income levels (table_06) — NOMINAL R$ of October 2023, see note above ----
  income <- tables$table_06 |>
    rz() |>
    dplyr::select(
      code_zone,
      income_avg = income_family_mean,
      income_pc = income_per_capita,
      income_med = income_family_median
    )

  ## Income bands (table_05) ----
  incgrp <- tables$table_05 |>
    rz() |>
    dplyr::select(
      code_zone,
      total_low_income = income_0_2mw,
      total_medium_low_income = income_2_4mw,
      total_medium_income = income_4_8mw,
      total_medium_high_income = income_8_12mw,
      total_high_income = income_12mw_plus
    )
  incgrp <- add_shares(
    incgrp,
    c(
      "total_low_income",
      "total_medium_low_income",
      "total_medium_income",
      "total_medium_high_income",
      "total_high_income"
    )
  )

  ## Cars (table_07) ----
  # Metrô fills "3 ou mais" with 0 in zones it did not survey, where the other
  # car columns are blank; those zones (no households) get NA throughout.
  cars <- tables$table_07 |>
    rz() |>
    dplyr::select(
      code_zone,
      total_car_0 = cars_0,
      total_car_1 = cars_1,
      total_car_2 = cars_2,
      total_car_3 = cars_3plus
    ) |>
    dplyr::left_join(dplyr::select(overall, code_zone, hh), by = key) |>
    dplyr::mutate(total_car_3 = dplyr::if_else(is.na(hh), NA, total_car_3)) |>
    dplyr::select(-hh)
  cars <- add_shares(
    cars,
    c("total_car_0", "total_car_1", "total_car_2", "total_car_3")
  )

  ## Jobs by broad group (table_12) ----
  # 14 classes -> 6 groups, mirroring the 2017 df_label positions:
  # agriculture(1) | industry(2) | commerce(1) | services(8) | pub_adm(1) | other(1)
  jobs <- tables$table_12 |>
    rz() |>
    # Column order matches the 2017 artifact (alphabetical, from its pivot).
    dplyr::mutate(
      code_zone,
      total_jobs_agriculture = jobs_agriculture,
      total_jobs_commerce = jobs_commerce,
      total_jobs_industry = jobs_construction + jobs_industry,
      total_jobs_other = jobs_other,
      total_jobs_pub_adm = jobs_public_admin,
      total_jobs_services = jobs_transport_cargo +
        jobs_transport_passenger +
        jobs_financial +
        jobs_personal_services +
        jobs_food_services +
        jobs_healthcare +
        jobs_education +
        jobs_specialized,
      .keep = "none"
    )
  jobs <- add_shares(
    jobs,
    c(
      "total_jobs_agriculture",
      "total_jobs_commerce",
      "total_jobs_industry",
      "total_jobs_other",
      "total_jobs_pub_adm",
      "total_jobs_services"
    )
  )

  ## Jobs by sector (table_11) ----
  jsec <- tables$table_11 |>
    rz() |>
    dplyr::select(
      code_zone,
      total_jobs_secondary = jobs_sector_secondary,
      total_jobs_tertiary = jobs_sector_tertiary,
      total_jobs_sector_other = jobs_sector_other
    )
  jsec <- add_shares(
    jsec,
    c("total_jobs_secondary", "total_jobs_tertiary", "total_jobs_sector_other")
  )

  ## Join all topics ----
  # Shares are percentages (0-100), as import_pod_tables() makes them for 2017.
  purrr::reduce(
    list(overall, age, educ, income, incgrp, cars, jobs, jsec),
    dplyr::full_join,
    by = key
  ) |>
    dplyr::mutate(dplyr::across(dplyr::starts_with("share_"), \(x) x * 100))
}
