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

# Sampling errors of the counts and shares of each zone and category. Strata are
# the survey zones and clusters are the households, as in odsp's
# od_survey_design(). `strata_n` holds the sampled households of each stratum,
# by name, so households without records in a cell count towards its variance.
# The expansion weights are taken as fixed.
sampling_errors <- function(records, strata_n) {
  if (any(strata_n < 2L)) {
    cli::cli_abort("Each stratum needs at least two households.")
  }
  records <- filter(records, !is.na(category))
  zone <- records |>
    summarise(d = sum(weight), .by = c(code_zone_2017, stratum, id_dom))
  cell <- records |>
    summarise(
      y = sum(weight),
      .by = c(code_zone_2017, category, stratum, id_dom)
    ) |>
    left_join(
      zone,
      by = c("code_zone_2017", "stratum", "id_dom"),
      relationship = "many-to-one"
    ) |>
    summarise(
      households = n(),
      y1 = sum(y),
      y2 = sum(y^2),
      yd = sum(y * d),
      .by = c(code_zone_2017, category, stratum)
    )
  zone <- summarise(
    zone,
    d1 = sum(d),
    d2 = sum(d^2),
    .by = c(code_zone_2017, stratum)
  )

  # A stratum with records in the zone but not in the category still adds to the
  # variance of the share, through the denominator.
  terms <- distinct(cell, code_zone_2017, category) |>
    left_join(zone, by = "code_zone_2017", relationship = "many-to-many") |>
    left_join(cell, by = c("code_zone_2017", "category", "stratum")) |>
    mutate(
      across(c(households, y1, y2, yd), ~ coalesce(.x, 0)),
      n = as.numeric(strata_n[as.character(stratum)])
    ) |>
    mutate(
      total = sum(d1),
      share = sum(y1) / total,
      .by = c(code_zone_2017, category)
    ) |>
    mutate(
      u1 = (y1 - share * d1) / total,
      u2 = (y2 - 2 * share * yd + share^2 * d2) / total^2
    )

  return(summarise(
    terms,
    n_households = as.integer(sum(households)),
    estimate_se = sqrt(sum(n / (n - 1) * (y2 - y1^2 / n))),
    share_se = if (first(share) > 1 - 1e-12) {
      NA_real_
    } else {
      sqrt(sum(n / (n - 1) * (u2 - u1^2 / n)))
    },
    .by = c(code_zone_2017, category)
  ))
}

# The distribution of one measure with its precision. Trip records also carry
# `weight_person`, the weight before Metrô's adjustment by mode.
measure_rows <- function(records, strata_n, zones, domain, measure, axis) {
  out <- distribution(records, zones, domain, measure, axis) |>
    left_join(
      sampling_errors(records, strata_n),
      by = c("code_zone_2017", "category"),
      relationship = "one-to-one"
    ) |>
    mutate(
      n_households = if_else(is.na(n), NA_integer_, coalesce(n_households, 0L)),
      estimate_person_weighted = NA_real_
    )
  if ("weight_person" %in% names(records)) {
    person_weighted <- summarise(
      records,
      person_weighted = sum(weight_person),
      .by = c(code_zone_2017, category)
    )
    out <- out |>
      left_join(
        person_weighted,
        by = c("code_zone_2017", "category"),
        relationship = "one-to-one"
      ) |>
      mutate(
        estimate_person_weighted = if_else(
          is.na(estimate),
          NA_real_,
          coalesce(person_weighted, 0)
        ),
        person_weighted = NULL
      )
  }
  return(out)
}

# Metrô expands trips with the person weight times a factor by main mode.
trip_factors <- function(trips, year) {
  labels <- attr(trips$modoprin, "labels")
  out <- trips |>
    mutate(ratio = fe_via / fe_pess) |>
    summarise(
      factor = stats::median(ratio),
      spread = max(abs(ratio / factor - 1)),
      n = n(),
      .by = modoprin
    ) |>
    arrange(modoprin)
  # Two 2017 metro records sit 0.7% below the factor of their mode.
  if (any(out$spread > 0.01)) {
    cli::cli_abort(
      "The trip-weight factor varies within a main mode in {year}."
    )
  }
  return(transmute(
    out,
    wave = year,
    modoprin = as.integer(modoprin),
    label_pt = names(labels)[match(modoprin, labels)],
    category = recode_category(modoprin, "mode_detail", year),
    factor,
    n
  ))
}

# The first record of the 2023 file has a blank household id. Fill it from
# another record of the same family.
fill_id_dom <- function(records) {
  blank <- is.na(records$id_dom) | !nzchar(records$id_dom)
  donors <- records[!blank, ]
  records$id_dom[blank] <- donors$id_dom[
    match(records$id_fam[blank], donors$id_fam)
  ]
  if (anyNA(records$id_dom)) {
    cli::cli_abort("Records without a household id in {.field id_dom}.")
  }
  return(records)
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
  records <- fill_id_dom(records)
  household <- unique_residents(records, "id_dom", NULL)
  strata_n <- table(household$zona)
  person <- unique_residents(
    records,
    "id_pess",
    c("id_dom", "fe_pess", "idade", "renda_fa", "cd_renfa")
  )
  family <- unique_residents(
    records,
    "id_fam",
    c("id_dom", "fe_fam", "renda_fa")
  )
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
    residence = map_zones(zona, lookup),
    origin = map_zones(zona_o, lookup),
    destination = map_zones(zona_d, lookup),
    mode_detail = recode_category(modoprin, "mode_detail", year),
    mode_group = recode_category(tipvg, "mode_group", year),
    purpose_code = if_else(motivo_d == 8, motivo_o, motivo_d),
    purpose_detail = recode_category(purpose_code, "purpose_detail", year),
    purpose_group = parent_category(purpose_detail, "purpose_detail")
  )

  resident_measures <- list(
    list(person, "fe_pess", "age_band", "resident_age_band"),
    list(person, "fe_pess", "age_group", "resident_age_group"),
    list(person, "fe_pess", "income_band", "resident_income_band"),
    list(family, "fe_fam", "income_band", "family_income_band")
  )
  resident_metrics <- lapply(resident_measures, function(x) {
    data <- tibble::tibble(
      code_zone_2017 = x[[1]]$code_zone_2017,
      id_dom = x[[1]]$id_dom,
      stratum = x[[1]]$zona,
      weight = x[[1]][[x[[2]]]],
      category = x[[1]][[x[[3]]]]
    )
    return(measure_rows(
      data,
      strata_n,
      coverage,
      x[[3]],
      x[[4]],
      "residence"
    ))
  })
  trip_domains <- c(
    "mode_detail",
    "mode_group",
    "purpose_detail",
    "purpose_group"
  )
  trip_axes <- c("residence", "origin", "destination")
  travel_metrics <- lapply(trip_axes, function(axis) {
    values <- lapply(trip_domains, function(domain) {
      data <- tibble::tibble(
        code_zone_2017 = internal[[axis]],
        id_dom = internal$id_dom,
        stratum = internal$zona,
        weight = internal$fe_via,
        weight_person = internal$fe_pess,
        category = internal[[domain]]
      )
      return(measure_rows(
        data,
        strata_n,
        coverage,
        domain,
        paste0("trip_", domain),
        axis
      ))
    })
    return(bind_rows(values))
  })
  panel <- bind_rows(resident_metrics, travel_metrics)
  panel <- arrange(panel, code_zone_2017, measure, axis, category) |>
    mutate(wave = year, .before = 1)
  return(list(
    panel = panel,
    person = person,
    factors = trip_factors(internal, year)
  ))
}

# Stop when the panel is incomplete or inconsistent -------------------------

check_panel <- function(panel, waves, zones) {
  key <- c("wave", "code_zone_2017", "measure", "axis", "category")
  measures <- tibble::tribble(
    ~measure               , ~domain          ,
    "resident_age_band"    , "age_band"       ,
    "resident_age_group"   , "age_group"      ,
    "resident_income_band" , "income_band"    ,
    "family_income_band"   , "income_band"    ,
    "trip_mode_detail"     , "mode_detail"    ,
    "trip_mode_group"      , "mode_group"     ,
    "trip_purpose_detail"  , "purpose_detail" ,
    "trip_purpose_group"   , "purpose_group"
  )
  expected <- measures |>
    left_join(
      select(categories, domain, category),
      by = "domain",
      relationship = "many-to-many"
    ) |>
    tidyr::expand_grid(
      wave = waves,
      code_zone_2017 = zones,
      axis = c("residence", "origin", "destination")
    ) |>
    filter(axis == "residence" | startsWith(measure, "trip_"))
  if (
    anyDuplicated(panel[key]) ||
      nrow(panel) != nrow(expected) ||
      nrow(anti_join(expected, panel, by = key)) > 0L
  ) {
    cli::cli_abort("The panel has missing, repeated or unexpected keys.")
  }

  identities <- panel |>
    summarise(
      category_sum = if (all(is.na(estimate))) NA_real_ else sum(estimate),
      denominator = first(denominator),
      share_sum = if (all(is.na(share))) NA_real_ else sum(share),
      .by = c(wave, code_zone_2017, measure, axis)
    )
  if (
    !identical(is.na(identities$category_sum), is.na(identities$denominator)) ||
      any(
        abs(identities$category_sum - identities$denominator) > 1e-6,
        na.rm = TRUE
      ) ||
      !identical(
        is.na(identities$share_sum),
        is.na(identities$denominator) | identities$denominator == 0
      ) ||
      any(abs(identities$share_sum - 1) > 1e-12, na.rm = TRUE)
  ) {
    cli::cli_abort(
      "A category count or share does not reconcile with its denominator."
    )
  }

  # Each value must be a positive number exactly where it is expected.
  positive_where <- function(x, expected) {
    return(all(if_else(expected, is.finite(x) & x > 0, is.na(x))))
  }
  observed <- coalesce(panel$n, 0L) > 0L
  if (
    !positive_where(panel$estimate_se, observed) ||
      !positive_where(panel$share_se, observed & panel$share <= 1 - 1e-12) ||
      !identical(coalesce(panel$n_households, 0L) > 0L, observed) ||
      any(panel$n_households > panel$n, na.rm = TRUE)
  ) {
    cli::cli_abort("A sampling error is missing, misplaced or not positive.")
  }
  trip <- startsWith(panel$measure, "trip_")
  empty <- trip & panel$n %in% 0L
  if (
    !all(panel$estimate_person_weighted[empty] %in% 0) ||
      !positive_where(
        panel$estimate_person_weighted[!empty],
        (trip & observed)[!empty]
      )
  ) {
    cli::cli_abort("A person-weighted trip count is missing or misplaced.")
  }

  # Every internal trip has one resident, one origin and one destination, so the
  # regional counts of a category agree across the three axes.
  counts <- c("estimate", "estimate_person_weighted", "n")
  axis_gaps <- panel[trip, ] |>
    summarise(
      across(all_of(counts), ~ sum(.x, na.rm = TRUE)),
      .by = c(wave, measure, category, axis)
    ) |>
    summarise(
      across(all_of(counts), ~ diff(range(.x))),
      .by = c(wave, measure, category)
    )
  if (any(axis_gaps[counts] > 1e-6)) {
    cli::cli_abort(
      "Trip counts differ between residence, origin and destination."
    )
  }
  return(invisible(panel))
}
