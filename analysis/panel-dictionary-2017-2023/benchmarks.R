# Published workbook benchmarks ---------------------------------------------

read_sheet <- function(path, sheet) {
  return(readxl::read_excel(
    path,
    sheet = sheet,
    col_names = FALSE,
    col_types = "text",
    .name_repair = "minimal"
  ))
}

read_workbook_tables <- function(paths, year) {
  ids <- c(1L, 2L, 5L, 21L, 23L, 30L)
  result <- lapply(seq_along(ids), function(i) {
    id <- ids[[i]]
    sheet <- if (year == 2023L) {
      paste0("Tab", id)
    } else if (id == 30L) {
      "tabela 30"
    } else {
      paste("Tabela", id)
    }
    return(read_sheet(paths[[i]], sheet))
  })
  names(result) <- paste0("tab", ids)
  return(result)
}

table_zone_ids <- function(table) {
  first <- trimws(table[[1]])
  code <- grepl("^[0-9]+$", first)
  return(as.integer(ifelse(code, first, NA_character_)))
}

table_numbers <- function(table, column, rows) {
  cell <- trimws(table[[column]][rows])
  numeric <- suppressWarnings(as.numeric(cell))
  markers <- c("", "-", "–", "—")
  if (any(!is.na(cell) & is.na(numeric) & !cell %in% markers)) {
    cli::cli_abort("Unexpected nonnumeric workbook cells in column {column}.")
  }
  return(numeric)
}

number_at <- function(table, columns, rows) {
  return(do.call(
    cbind,
    lapply(columns, function(column) {
      return(table_numbers(table, column, rows))
    })
  ))
}

read_category_table <- function(
  table,
  lookup,
  columns,
  category,
  zero_destinations = NULL
) {
  ids <- table_zone_ids(table)
  zones <- which(!is.na(ids))
  region <- which(toupper(trimws(table[[1]])) == "TOTAL RMSP")
  if (
    !setequal(ids[zones], as.integer(names(lookup))) ||
      anyDuplicated(ids[zones]) ||
      length(region) != 1L
  ) {
    cli::cli_abort("Workbook zone roster or Total RMSP row is invalid.")
  }
  vals <- number_at(table, columns, c(zones, region))
  inferred_zero <- matrix(FALSE, nrow = nrow(vals), ncol = ncol(vals))
  zero_zone <- c(ids[zones] %in% zero_destinations, FALSE)
  zero_rows <- zero_zone & rowSums(is.na(vals)) == ncol(vals)
  inferred_zero[zero_rows, ] <- TRUE
  vals[inferred_zero] <- 0
  if (!is.null(zero_destinations) && anyNA(vals)) {
    cli::cli_abort(
      "Blank trip category cells without a confirmed zero Tab30 margin."
    )
  }
  long <- tibble::tibble(
    code_zone_2017 = rep(
      c(map_zones(ids[zones], lookup), NA_integer_),
      length(columns)
    ),
    category = rep(category, each = nrow(vals)),
    published = as.numeric(vals),
    published_blank_as_zero = as.logical(inferred_zero)
  )
  return(summarise(
    long,
    published = if (all(is.na(published))) {
      NA_real_
    } else {
      sum(published, na.rm = TRUE)
    },
    published_blank_as_zero = any(published_blank_as_zero),
    .by = c(code_zone_2017, category)
  ))
}

read_od_margins <- function(table, lookup) {
  ids <- table_zone_ids(table)
  rows <- which(!is.na(ids))
  last <- ncol(table)
  header <- which(toupper(trimws(table[[last]])) == "TOTAL")
  total <- which(toupper(trimws(table[[1]])) == "TOTAL")
  destinations <- if (length(header) == 1L) {
    drop(number_at(table, 2:(last - 1L), header))
  }
  if (
    !setequal(ids[rows], as.integer(names(lookup))) ||
      anyDuplicated(ids[rows]) ||
      length(total) != 1L ||
      anyDuplicated(destinations) ||
      !setequal(destinations, ids[rows])
  ) {
    cli::cli_abort("Unexpected axis IDs in published Tab30.")
  }
  origin <- tibble::tibble(
    code_zone_2017 = map_zones(ids[rows], lookup),
    published = table_numbers(table, last, rows)
  )
  destination <- tibble::tibble(
    code_zone_2017 = map_zones(destinations, lookup),
    published = drop(number_at(table, 2:(last - 1L), total))
  )
  region <- tibble::tibble(
    code_zone_2017 = NA_integer_,
    published = table_numbers(table, last, total)
  )
  return(list(
    origin = bind_rows(
      summarise(origin, published = sum(published), .by = code_zone_2017),
      region
    ),
    destination = bind_rows(
      summarise(destination, published = sum(published), .by = code_zone_2017),
      region
    )
  ))
}

# Reconciliation ledger ----------------------------------------------------

cell_check <- function(
  expected,
  results,
  source,
  check,
  axis,
  tolerance = 1e-4,
  known_gap = NULL
) {
  keys <- intersect(names(expected), c("code_zone_2017", "category"))
  ledger <- full_join(expected, results, by = keys, relationship = "one-to-one")
  if (!"published_blank_as_zero" %in% names(ledger)) {
    ledger$published_blank_as_zero <- FALSE
  }
  if (!"category" %in% keys) {
    ledger$category <- "all"
  }
  # A zone cell may differ from the source only by that zone's known gap, and
  # a regional cell only by the sum of its zone differences.
  has_gap <- !is.null(known_gap)
  if (!has_gap) {
    known_gap <- tibble::tibble(code_zone_2017 = integer(), gap = numeric())
  }
  ledger <- ledger |>
    left_join(known_gap, by = "code_zone_2017", relationship = "many-to-one") |>
    mutate(difference = observed - published) |>
    mutate(
      gap = if_else(
        is.na(code_zone_2017),
        abs(sum(difference[!is.na(code_zone_2017)], na.rm = TRUE)),
        gap
      ),
      .by = category
    )
  return(mutate(
    ledger,
    source = .env$source,
    check = .env$check,
    axis = .env$axis,
    scope = if_else(is.na(code_zone_2017), "RMSP", "zone"),
    tolerance = .env$tolerance,
    status = case_when(
      is.na(observed) & (is.na(published) | published == 0) ~ "unobserved",
      is.na(observed) | is.na(published) ~ "fail",
      abs(difference) <= tolerance ~ "pass",
      .env$has_gap & abs(abs(difference) - gap) <= tolerance ~
        "source_difference",
      TRUE ~ "fail"
    )
  ))
}

measure_categories <- function(panel, measure, axis) {
  local <- filter(
    panel,
    .data$measure == .env$measure,
    .data$axis == .env$axis
  ) |>
    select(code_zone_2017, category, observed = estimate)
  region <- summarise(
    local,
    observed = sum(observed, na.rm = TRUE),
    .by = category
  )
  return(bind_rows(local, region))
}

only_region <- function(cells) {
  return(filter(cells, is.na(code_zone_2017)))
}

measure_totals <- function(panel, measure, axis) {
  local <- filter(
    panel,
    .data$measure == .env$measure,
    .data$axis == .env$axis
  ) |>
    summarise(
      observed = first(denominator + unclassified_weight),
      .by = code_zone_2017
    )
  return(bind_rows(
    local,
    summarise(local, observed = sum(observed, na.rm = TRUE))
  ))
}

group_published <- function(expected, domain) {
  expected$category <- parent_category(expected$category, domain)
  return(summarise(
    expected,
    published = if (all(is.na(published))) {
      NA_real_
    } else {
      sum(published, na.rm = TRUE)
    },
    published_blank_as_zero = any(published_blank_as_zero),
    .by = c(code_zone_2017, category)
  ))
}

validate_wave <- function(panel, person, tables, lookup, year) {
  income_categories <- get_domain("income_band")$category
  published_residents <- read_category_table(tables$tab1, lookup, 5L, "all") |>
    select(-category)
  published_families <- read_category_table(tables$tab1, lookup, 4L, "all") |>
    select(-category)
  published_age <- read_category_table(
    tables$tab2,
    lookup,
    2:12,
    get_domain("age_band")$category
  )
  native_lookup <- stats::setNames(as.integer(names(lookup)), names(lookup))
  native_margins <- read_od_margins(tables$tab30, native_lookup)
  zero_destinations <- filter(
    native_margins$destination,
    published == 0
  )$code_zone_2017
  published_mode <- read_category_table(
    tables$tab21,
    lookup,
    2:15,
    c(
      "rail",
      "rail",
      "bus",
      "charter",
      "school_transport",
      "automobile",
      "automobile",
      "taxi_ridehail",
      "taxi_ridehail",
      "motorcycle",
      "motorcycle",
      "bicycle",
      "walk",
      "other"
    ),
    zero_destinations
  )
  published_purpose <- read_category_table(
    tables$tab23,
    lookup,
    2:11,
    get_domain("purpose_detail")$category,
    zero_destinations
  )
  margins <- read_od_margins(tables$tab30, lookup)

  # Table 5 retains each wave's nominal thresholds. Test those separately
  # from the real-income recode, then use the 2023 panel bands directly.
  published_income <- read_category_table(
    tables$tab5,
    lookup,
    2:6,
    income_categories
  )
  if (year == 2017L) {
    person$category <- income_categories[cut(
      person$renda_fa,
      c(0, 1908, 3816, 7632, 11448, Inf),
      labels = FALSE,
      include.lowest = TRUE
    )]
    person$weight <- person$fe_pess
    zone_grid <- distinct(
      filter(panel, axis == "residence"),
      code_zone_2017,
      resident_coverage
    )
    income_native <- distribution(
      person,
      zone_grid,
      "income_band",
      "income_native",
      "residence"
    )
    observed_income <- measure_categories(
      income_native,
      "income_native",
      "residence"
    )
    income_check <- "Native resident income bands"
    income_gap <- NULL
  } else {
    # The 2023 Table 5 counts families whose income was imputed as the zone
    # mean (cd_renfa 4) in another band than renda_fa implies.
    income_gap <- person |>
      filter(cd_renfa == 4) |>
      summarise(gap = sum(fe_pess), .by = code_zone_2017)
    observed_income <- measure_categories(
      panel,
      "resident_income_band",
      "residence"
    )
    income_check <- "Harmonized resident income bands"
  }

  ledger <- bind_rows(
    cell_check(
      published_residents,
      measure_totals(panel, "resident_age_band", "residence"),
      "Tab1",
      "Resident population",
      "residence"
    ),
    cell_check(
      published_residents,
      measure_totals(panel, "resident_income_band", "residence"),
      "Tab1",
      "Resident income universe",
      "residence"
    ),
    cell_check(
      published_families,
      measure_totals(panel, "family_income_band", "residence"),
      "Tab1",
      "Family income universe",
      "residence"
    ),
    cell_check(
      published_age,
      measure_categories(panel, "resident_age_band", "residence"),
      "Tab2",
      "Resident age bands",
      "residence"
    ),
    cell_check(
      group_published(published_age, "age_band"),
      measure_categories(panel, "resident_age_group", "residence"),
      "Tab2",
      "Resident age groups",
      "residence"
    ),
    cell_check(
      published_income,
      observed_income,
      "Tab5",
      income_check,
      "residence",
      known_gap = income_gap
    ),
    cell_check(
      published_mode,
      measure_categories(panel, "trip_mode_detail", "destination"),
      "Tab21",
      "Detailed trip modes",
      "destination"
    ),
    cell_check(
      group_published(published_mode, "mode_detail"),
      measure_categories(panel, "trip_mode_group", "destination"),
      "Tab21",
      "Broad trip modes",
      "destination"
    ),
    cell_check(
      published_purpose,
      measure_categories(panel, "trip_purpose_detail", "destination"),
      "Tab23",
      "Detailed trip purposes",
      "destination"
    ),
    cell_check(
      group_published(published_purpose, "purpose_detail"),
      measure_categories(panel, "trip_purpose_group", "destination"),
      "Tab23",
      "Broad trip purposes",
      "destination"
    ),
    # Metrô publishes no trips by zone of residence, only their regional totals.
    cell_check(
      only_region(published_mode),
      only_region(measure_categories(panel, "trip_mode_detail", "residence")),
      "Tab21",
      "Detailed trip modes",
      "residence"
    ),
    cell_check(
      only_region(published_purpose),
      only_region(measure_categories(
        panel,
        "trip_purpose_detail",
        "residence"
      )),
      "Tab23",
      "Detailed trip purposes",
      "residence"
    ),
    cell_check(
      margins$origin,
      measure_totals(panel, "trip_mode_group", "origin"),
      "Tab30",
      "Internal trips",
      "origin"
    ),
    cell_check(
      margins$destination,
      measure_totals(panel, "trip_mode_group", "destination"),
      "Tab30",
      "Internal trips",
      "destination"
    )
  )
  return(mutate(ledger, wave = year, .before = 1))
}

summarize_checks <- function(ledger) {
  return(summarise(
    ledger,
    cells = n(),
    published_blanks_confirmed_zero = sum(
      published_blank_as_zero,
      na.rm = TRUE
    ),
    passed = sum(status == "pass"),
    unobserved = sum(status == "unobserved"),
    source_differences = sum(status == "source_difference"),
    failed = sum(status == "fail"),
    max_abs_difference = if (all(is.na(difference))) {
      NA_real_
    } else {
      max(abs(difference), na.rm = TRUE)
    },
    .by = c(wave, source, check, axis, scope)
  ))
}
