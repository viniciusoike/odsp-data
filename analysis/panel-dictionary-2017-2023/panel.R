suppressPackageStartupMessages(library(dplyr))
source(here::here("analysis", "panel-dictionary-2017-2023", "dictionary.R"))

map_zones <- function(zone, lookup) {
  id <- unname(lookup[as.character(zone)])
  if (anyNA(id)) {
    cli::cli_abort(
      "Unmapped zone IDs: {toString(sort(unique(zone[is.na(id)])))}."
    )
  }
  return(id)
}

complete_coverage <- function(zones, lookup) {
  zones$code_zone_2017 <- map_zones(zones$zone, lookup)
  return(summarise(
    zones,
    resident_coverage = case_when(
      all(observed) ~ "all_observed",
      any(observed) ~ "partly_observed",
      TRUE ~ "all_missing"
    ),
    .by = code_zone_2017
  ))
}

distribution <- function(records, zones, domain, measure, axis) {
  grid <- tidyr::expand_grid(
    code_zone_2017 = zones$code_zone_2017,
    category = get_domain(domain)$category
  )
  classified <- records[!is.na(records$category), ]
  if (any(!classified$category %in% grid$category)) {
    cli::cli_abort("Unknown category in {.val {measure}}.")
  }
  counts <- summarise(
    classified,
    estimate = sum(weight),
    n = n(),
    .by = c(code_zone_2017, category)
  )
  weights <- summarise(
    records,
    denominator = sum(weight[!is.na(category)]),
    unclassified_weight = sum(weight[is.na(category)]),
    .by = code_zone_2017
  )
  out <- grid |>
    left_join(
      counts,
      by = c("code_zone_2017", "category"),
      relationship = "one-to-one"
    ) |>
    left_join(weights, by = "code_zone_2017", relationship = "many-to-one") |>
    left_join(zones, by = "code_zone_2017", relationship = "many-to-one")
  if (axis != "residence") {
    out$resident_coverage <- NA_character_
  }
  return(mutate(
    out,
    measure = .env$measure,
    axis = .env$axis,
    across(
      c(estimate, denominator, unclassified_weight),
      ~ if_else(resident_coverage %in% "all_missing", NA_real_, coalesce(.x, 0))
    ),
    # Unweighted records behind each cell: people, families or trips.
    n = if_else(
      resident_coverage %in% "all_missing",
      NA_integer_,
      coalesce(n, 0L)
    ),
    share = if_else(denominator > 0, estimate / denominator, NA_real_)
  ))
}

unique_residents <- function(records, key, fields) {
  needed <- c(key, "zona", fields)
  residents <- distinct(records[needed])
  if (
    anyNA(residents[[key]]) ||
      any(!nzchar(residents[[key]])) ||
      anyDuplicated(residents[[key]])
  ) {
    cli::cli_abort("Missing or inconsistent source records for {.field {key}}.")
  }
  return(residents)
}

assemble_wave <- function(records, lookup, coverage, year) {
  person <- unique_residents(
    records,
    "id_pess",
    c("fe_pess", "idade", "renda_fa", "cd_renfa")
  )
  family <- unique_residents(records, "id_fam", c("fe_fam", "renda_fa"))
  for (weights in list(person$fe_pess, family$fe_fam)) {
    if (any(!is.finite(weights) | weights <= 0)) {
      cli::cli_abort(
        "Nonpositive or invalid resident expansion weights in {year}."
      )
    }
  }

  person$code_zone_2017 <- map_zones(person$zona, lookup)
  family$code_zone_2017 <- map_zones(family$zona, lookup)
  observed <- coverage$code_zone_2017[
    coverage$resident_coverage != "all_missing"
  ]
  if (
    !all(person$code_zone_2017 %in% observed) ||
      !all(family$code_zone_2017 %in% observed)
  ) {
    cli::cli_abort(
      "Resident records in zones without published coverage in {year}."
    )
  }
  deflator <- prices$factor[match(year, prices$wave)]
  person <- mutate(
    person,
    age_band = bin_values(idade, "age_band", TRUE),
    age_group = parent_category(age_band, "age_band"),
    income_band = bin_values(renda_fa * deflator, "income_band", FALSE)
  )
  family <- mutate(
    family,
    income_band = bin_values(renda_fa * deflator, "income_band", FALSE)
  )

  internal <- filter(
    records,
    is.finite(fe_via),
    fe_via > 0,
    zona_o %in% as.integer(names(lookup)),
    zona_d %in% as.integer(names(lookup))
  )
  internal <- mutate(
    internal,
    origin = map_zones(zona_o, lookup),
    destination = map_zones(zona_d, lookup),
    mode_detail = recode_category(modoprin, "mode_detail", year),
    mode_group = recode_category(tipvg, "mode_group", year),
    purpose_code = if_else(motivo_d == 8, motivo_o, motivo_d),
    purpose_detail = recode_category(purpose_code, "purpose_detail", year),
    purpose_group = parent_category(purpose_detail, "purpose_detail")
  )

  resident_metrics <- bind_rows(
    distribution(
      select(person, code_zone_2017, weight = fe_pess, category = age_band),
      coverage,
      "age_band",
      "resident_age_band",
      "residence"
    ),
    distribution(
      select(person, code_zone_2017, weight = fe_pess, category = age_group),
      coverage,
      "age_group",
      "resident_age_group",
      "residence"
    ),
    distribution(
      select(person, code_zone_2017, weight = fe_pess, category = income_band),
      coverage,
      "income_band",
      "resident_income_band",
      "residence"
    ),
    distribution(
      select(family, code_zone_2017, weight = fe_fam, category = income_band),
      coverage,
      "income_band",
      "family_income_band",
      "residence"
    )
  )
  trip_domains <- c(
    "mode_detail",
    "mode_group",
    "purpose_detail",
    "purpose_group"
  )
  travel_metrics <- lapply(c("origin", "destination"), function(axis) {
    values <- lapply(trip_domains, function(domain) {
      data <- tibble::tibble(
        code_zone_2017 = internal[[axis]],
        weight = internal$fe_via,
        category = internal[[domain]]
      )
      return(distribution(
        data,
        coverage,
        domain,
        paste0("trip_", domain),
        axis
      ))
    })
    return(bind_rows(values))
  })
  panel <- bind_rows(resident_metrics, bind_rows(travel_metrics))
  panel <- arrange(panel, code_zone_2017, measure, axis, category) |>
    mutate(wave = year, .before = 1)
  return(list(panel = panel, person = person))
}
