# Run from the odsp-data root.
panel_path <- here::here("analysis", "panel-dictionary-2017-2023")
source(file.path(panel_path, "panel.R"))
source(file.path(panel_path, "benchmarks.R"))
source(here::here("build", "raw_dir.R"))

crosswalk_path <- here::here("data", "crosswalk_2017_2023.csv.gz")
crosswalk <- utils::read.delim(crosswalk_path)
backward <- filter(crosswalk, year_from == 2023, year_to == 2017)
if (
  !setequal(backward$code_zone_from, 1:527) ||
    anyDuplicated(backward$code_zone_from) ||
    !setequal(backward$code_zone_to, 1:517) ||
    !all(backward$weight_pop == 1 & backward$weight_jobs == 1)
) {
  cli::cli_abort(
    "Expected one 2017 parent per 2023 zone with unit reverse weights."
  )
}

lookups <- list(
  `2017` = stats::setNames(1:517, 1:517),
  `2023` = stats::setNames(backward$code_zone_to, backward$code_zone_from)
)
microdata <- c(
  `2017` = odsp_raw_dir(
    "metro",
    "od_2017",
    "Banco de Dados-OD2017",
    "OD_2017_v1.sav"
  ),
  `2023` = odsp_raw_dir("2023", "rev_190225", "Banco2023_divulgacao_190225.sav")
)
workbooks <- list(
  `2017` = odsp_raw_dir(
    "metro",
    "od_2017",
    "Tabelas-OD2017",
    sprintf("Tab%02d_OD2017.xlsx", c(1, 2, 5, 21, 23, 30))
  ),
  `2023` = rep(
    odsp_raw_dir("2023", "rev_190225", "Tabelas_Site_OD2023_REV_190225.xlsx"),
    6
  )
)
input_files <- c(
  dictionary = file.path(
    panel_path,
    c("variables.csv", "categories.csv", "income-prices.csv")
  ),
  crosswalk = crosswalk_path,
  microdata = microdata,
  workbooks = unique(unlist(workbooks)),
  code = file.path(
    panel_path,
    c("build-panel.R", "panel.R", "benchmarks.R", "dictionary.R")
  )
)
if (!all(file.exists(input_files))) {
  cli::cli_abort(
    "Panel inputs missing: {.file {input_files[!file.exists(input_files)]}}."
  )
}
manifest <- tibble::tibble(
  input = basename(input_files),
  md5 = unname(tools::md5sum(input_files))
)

build_wave <- function(wave) {
  year <- as.integer(wave)
  lookup <- lookups[[wave]]
  tables <- read_workbook_tables(workbooks[[wave]], year)
  raw_zones <- table_zone_ids(tables$tab1)
  idx <- which(!is.na(raw_zones))
  if (
    anyDuplicated(raw_zones[idx]) ||
      !setequal(raw_zones[idx], as.integer(names(lookup)))
  ) {
    cli::cli_abort("Missing or repeated zone IDs in the {wave} Tab1.")
  }
  households <- table_numbers(tables$tab1, 3, idx)
  coverage <- complete_coverage(
    tibble::tibble(
      zone = raw_zones[idx],
      observed = !is.na(households) & households > 0
    ),
    lookup
  )
  records <- haven::read_sav(
    microdata[[wave]],
    col_select = tidyselect::matches(
      "^(id_dom|id_pess|id_fam|zona(_[od])?|fe_pess|fe_fam|fe_via|idade|renda_fa|cd_renfa|modoprin|tipvg|motivo_[od])$",
      ignore.case = TRUE
    )
  )
  names(records) <- tolower(names(records))
  result <- assemble_wave(records, lookup, coverage, year)
  ledger <- validate_wave(result$panel, result$person, tables, lookup, year)
  cli::cli_inform(
    "{wave}: {nrow(result$panel)} panel rows and {nrow(ledger)} workbook comparisons."
  )
  return(list(
    panel = result$panel,
    ledger = ledger,
    factors = result$factors,
    zones = tibble::tibble(
      code_zone_2017 = raw_zones[idx],
      name_zone_2017 = tables$tab1[[2]][idx]
    )
  ))
}

wave_2017 <- build_wave("2017")
wave_2023 <- build_wave("2023")
panel <- bind_rows(wave_2017$panel, wave_2023$panel) |>
  left_join(
    wave_2017$zones,
    by = "code_zone_2017",
    relationship = "many-to-one"
  ) |>
  select(
    wave,
    code_zone_2017,
    name_zone_2017,
    measure,
    axis,
    category,
    estimate,
    estimate_se,
    share,
    share_se,
    n,
    n_households,
    estimate_person_weighted,
    denominator,
    unclassified_weight,
    resident_coverage
  ) |>
  mutate(across(c(estimate_se, share_se), ~ signif(.x, 6)))
ledger <- bind_rows(wave_2017$ledger, wave_2023$ledger) |>
  select(
    wave,
    source,
    check,
    axis,
    scope,
    code_zone_2017,
    category,
    published,
    observed,
    difference,
    tolerance,
    published_blank_as_zero,
    status
  )
summary <- summarize_checks(ledger)

# Check internal identities before writing ----------------------------------

key <- c("wave", "code_zone_2017", "measure", "axis", "category")
if (
  anyNA(panel[key]) ||
    anyDuplicated(panel[key]) ||
    n_distinct(panel$code_zone_2017) != 517L ||
    anyNA(panel$name_zone_2017)
) {
  cli::cli_abort("The output panel has invalid or repeated keys.")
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

# Every internal trip has one resident, one origin and one destination, so the
# regional counts of a category agree across the three axes.
axis_totals <- panel |>
  filter(startsWith(measure, "trip_")) |>
  summarise(
    across(
      c(estimate, estimate_person_weighted, n),
      ~ sum(.x, na.rm = TRUE)
    ),
    .by = c(wave, measure, category, axis)
  ) |>
  summarise(
    across(c(estimate, estimate_person_weighted, n), ~ diff(range(.x))),
    .by = c(wave, measure, category)
  )
if (any(axis_totals[c("estimate", "estimate_person_weighted", "n")] > 1e-6)) {
  cli::cli_abort(
    "Trip counts differ between residence, origin and destination."
  )
}
if (
  !identical(
    is.na(panel$estimate_se),
    coalesce(panel$n_households, 0L) == 0L
  ) ||
    any(panel$estimate_se <= 0 | panel$n_households > panel$n, na.rm = TRUE) ||
    !identical(
      is.na(panel$share_se),
      is.na(panel$estimate_se) | panel$share > 1 - 1e-12
    )
) {
  cli::cli_abort("A sampling error is missing, misplaced or not positive.")
}

print(
  filter(summary, failed > 0 | source_differences > 0),
  n = Inf,
  width = Inf
)
failed <- filter(ledger, status == "fail")
if (nrow(failed) > 0L) {
  print(arrange(failed, desc(abs(difference))), n = 30, width = Inf)
  cli::cli_abort("{nrow(failed)} published comparisons failed.")
}

# Write and read back each artifact before replacing the previous copy ------

output_dir <- file.path(panel_path, "output")
dir.create(output_dir, showWarnings = FALSE)
files <- list(
  "panel.csv.gz" = panel,
  "trip-weight-factors.csv" = bind_rows(wave_2017$factors, wave_2023$factors),
  "validation-summary.csv" = summary,
  "validation-details.csv.gz" = ledger,
  "inputs-md5.csv" = manifest
)

staged <- vapply(
  names(files),
  function(name) {
    path <- tempfile(
      pattern = ".panel-",
      tmpdir = output_dir,
      fileext = paste0("-", name)
    )
    readr::write_csv(files[[name]], path, na = "")
    check <- readr::read_csv(path, show_col_types = FALSE)
    if (
      !isTRUE(all.equal(
        as.data.frame(check),
        as.data.frame(files[[name]]),
        check.attributes = FALSE
      ))
    ) {
      cli::cli_abort("Read-back failed for {.file {name}}.")
    }
    return(path)
  },
  ""
)
if (!all(file.rename(staged, file.path(output_dir, names(files))))) {
  cli::cli_abort("Could not replace one or more panel output files.")
}
cli::cli_alert_success(
  "Wrote {nrow(panel)} panel rows and {nrow(ledger)} reconciliation rows to {.path {output_dir}}."
)
