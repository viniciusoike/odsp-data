# Curated English column names for the OD2023 site tables (reference)
#
# Hand-verified English names for the non-matrix tables (table_01 .. table_23a),
# transcribed from the Metro-SP documentation with the original Portuguese
# labels kept inline as comments. These are an alternative to the en/pt names in
# the dictionary's nested `colnames`; preserved here as the higher-quality
# curated set. NOT wired into `build_pod_tables_2023()` by default -- apply
# deliberately, after confirming each vector's length matches its table's
# columns. Travel matrices (table_24 .. table_30) are named positionally by the
# reader and are intentionally absent here.
#
# `pod_read_header()` extracts column headers straight from the workbook (used
# to regenerate / cross-check these vectors).

#' Read and flatten a multi-row Excel header block
#' @keywords internal
#' @noRd
pod_read_header <- function(path, sheet, range, type = c("fixed", "original"), ...) {
  type <- match.arg(type)
  header <- readxl::read_excel(
    path = path, sheet = sheet, range = range,
    col_names = FALSE, .name_repair = "minimal"
  )
  original_names <- purrr::map_chr(header, \(x) paste(stats::na.omit(x), collapse = " "))
  fixed_names <- purrr::map_chr(
    header, \(x) janitor::make_clean_names(paste(stats::na.omit(x), collapse = ""))
  )
  if (type == "original") original_names else fixed_names
}

standard_names_2023 <- list(

  table_01 = c(
    "zone_id", "zone_name", "households", "families", "population",
    "school_enrollment", "jobs", "private_vehicles", "trips_produced",
    "trips_attracted", "area_ha"
  ),

  table_02 = c(
    "zone_id",
    "pop_age_0_3", "pop_age_4_6", "pop_age_7_10", "pop_age_11_14",
    "pop_age_15_17", "pop_age_18_22", "pop_age_23_29", "pop_age_30_39",
    "pop_age_40_49", "pop_age_50_59", "pop_age_60plus", "total"
  ),

  table_03 = c(
    "zone_id",
    "educ_illiterate",            # Nao Alfabetizado / Fund. I Incompleto
    "educ_primary_incomplete",    # Fund. I Completo / Fund. II Incompleto
    "educ_middle_incomplete",     # Fund. II Completo / Medio Incompleto
    "educ_highschool_incomplete", # Medio Completo / Superior Incompleto
    "educ_college_complete",      # Superior Completo
    "total"
  ),

  table_04 = c(
    "zone_id", "pop_male", "pop_female", "pop_not_reported", "total"
  ),

  table_05 = c(
    "zone_id",
    "income_0_2mw", "income_2_4mw", "income_4_8mw", "income_8_12mw",
    "income_12mw_plus", "total"
  ),

  table_06 = c(
    "zone_id", "income_total", "income_family_mean", "income_per_capita",
    "income_family_median"
  ),

  table_07 = c(
    "zone_id", "cars_0", "cars_1", "cars_2", "cars_3plus", "total_families"
  ),

  table_08 = c(
    "code_zone",
    "job_formal_employee", "job_informal_employee", "job_public_servant",
    "job_professional", "job_self_registered", "job_self_informal",
    "job_employer", "job_business_owner", "job_family_worker", "total"
  ),

  table_09 = c(
    "code_zone",
    "status_employed", "status_temporary", "status_medical_leave",
    "status_retired", "status_unemployed", "status_never_worked",
    "status_homemaker", "status_student", "total"
  ),

  table_10 = c(
    "code_zone", "school_public", "school_private", "total"
  ),

  table_11 = c(
    "code_zone", "jobs_sector_secondary", "jobs_sector_tertiary",
    "jobs_sector_other", "total"
  ),

  table_12 = c(
    "code_zone",
    "jobs_agriculture", "jobs_construction", "jobs_industry", "jobs_commerce",
    "jobs_transport_cargo", "jobs_transport_passenger", "jobs_financial",
    "jobs_personal_services", "jobs_food_services", "jobs_healthcare",
    "jobs_education", "jobs_specialized", "jobs_public_admin", "jobs_other",
    "total"
  ),

  table_13 = c(
    "code_zone",
    "jobs_formal_employee", "jobs_informal_employee", "jobs_public_servant",
    "jobs_professional", "jobs_self_employed", "jobs_employer",
    "jobs_business_owner", "jobs_family_worker", "total"
  ),

  table_14 = c(
    "code_zone", "work_fixed_location", "work_from_home",
    "work_no_fixed_location", "total"
  ),

  table_15 = c(
    "code_zone", "work_external", "work_internal", "total"
  ),

  table_16 = c(
    "zone_id_origin",
    "mode_subway", "mode_train", "mode_bus", "mode_charter", "mode_school_bus",
    "mode_car_driver", "mode_car_passenger", "mode_taxi", "mode_ridehail",
    "mode_moto_driver", "mode_moto_passenger", "mode_bicycle", "mode_walking",
    "mode_other", "total"
  ),

  table_17 = c(
    "zone_id_origin",
    "trips_public", "trips_private", "trips_motorized", "trips_nonmotorized",
    "total"
  ),

  table_18 = c(
    "zone_id_origin",
    "purpose_work_industry", "purpose_work_commerce", "purpose_work_services",
    "purpose_education", "purpose_shopping", "purpose_health",
    "purpose_leisure", "purpose_job_search", "purpose_personal",
    "purpose_meal", "total"
  ),

  table_18a = c(
    "zone_id_origin",
    "purpose_work_industry", "purpose_work_commerce", "purpose_work_services",
    "purpose_education", "purpose_shopping", "purpose_health",
    "purpose_leisure", "purpose_home", "purpose_job_search",
    "purpose_personal", "purpose_meal", "total"
  ),

  table_19 = c(
    "zone_id_origin",
    "walking_short_distance", "walking_expensive_transit",
    "walking_distant_station", "walking_long_wait", "walking_long_trip",
    "walking_crowded_transit", "walking_exercise", "walking_covid_fear",
    "walking_other", "total"
  ),

  table_20 = c(
    "zone_id_origin",
    "avg_time_public", "avg_time_private", "avg_time_walking", "avg_time_bicycle"
  ),

  table_21 = c(
    "zone_id_destination",
    "mode_subway", "mode_train", "mode_bus", "mode_charter", "mode_school_bus",
    "mode_car_driver", "mode_car_passenger", "mode_taxi", "mode_ridehail",
    "mode_moto_driver", "mode_moto_passenger", "mode_bicycle", "mode_walking",
    "mode_other", "total"
  ),

  table_22 = c(
    "zone_id_destination",
    "trips_public", "trips_private", "trips_motorized", "trips_nonmotorized",
    "total"
  ),

  table_23 = c(
    "zone_destination",
    "purpose_work_industry", "purpose_work_commerce", "purpose_work_services",
    "purpose_education", "purpose_shopping", "purpose_health",
    "purpose_leisure", "purpose_job_search", "purpose_personal",
    "purpose_meal", "total"
  ),

  table_23a = c(
    "zone_destination",
    "purpose_work_industry", "purpose_work_commerce", "purpose_work_services",
    "purpose_education", "purpose_shopping", "purpose_health",
    "purpose_leisure", "purpose_home", "purpose_job_search",
    "purpose_personal", "purpose_meal", "total"
  )
)
