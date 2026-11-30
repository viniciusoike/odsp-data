# Build the OD2023 site tables
#
# Reads the 32 published Excel "site tables" for the 2023 wave, driven by the
# dictionary from `dictionary_2023.R`, and shapes them into tidy tibbles. This
# is the 2023 counterpart to the SQLite-based `build_pod_tables.R` (2017).
#
# Source this file, then call `build_pod_tables_2023()`.

source(here::here("build", "sources_2023.R"))
source(here::here("build", "dictionary_2023.R"))

# Cleaners ---------------------------------------------------------------------

#' Parse a site-table value column as numeric
#'
#' Metrô marks cells it did not survey with "-". Those become `NA`; any other
#' non-numeric cell aborts, so a shifted range or a changed layout cannot turn
#' text into silent `NA`s.
#' @keywords internal
#' @noRd
parse_pod_number <- function(x, column, sheet) {
  if (is.numeric(x)) {
    return(x)
  }
  x <- trimws(as.character(x))
  x[x == "-"] <- NA
  out <- suppressWarnings(as.numeric(x))
  bad <- unique(x[!is.na(x) & is.na(out)])
  if (length(bad) > 0) {
    cli::cli_abort(
      "Sheet {.val {sheet}}, column {.field {column}} has non-numeric cells: {.val {bad}}."
    )
  }
  out
}

#' Basic cleaning of a POD table: coerce zone IDs and value columns to numeric,
#' drop fully-empty rows.
#' @keywords internal
#' @noRd
pod_clean_table_basic <- function(tbl, sheet = "") {

  # All possible zone-ID column names across the OD2023 tables. Trip tables and
  # matrices key on origin/destination variants; missing any here would filter
  # every row out (if_any over zero matched columns is FALSE).
  zone_id_cols <- c(
    "zone_id", "zone_origin", "zone_destination",
    "zone_id_origin", "zone_id_destination"
  )
  id_variables <- c("zone_name", zone_id_cols)

  tbl |>
    dplyr::mutate(
      dplyr::across(dplyr::any_of(zone_id_cols), as.numeric)
    ) |>
    # Keep rows with at least one non-missing zone ID
    dplyr::filter(
      dplyr::if_any(dplyr::any_of(zone_id_cols), ~ !is.na(.))
    ) |>
    # Drop rows where every non-ID column is missing
    dplyr::filter(
      !dplyr::if_all(!dplyr::any_of(id_variables), is.na)
    ) |>
    dplyr::mutate(
      dplyr::across(
        !dplyr::any_of(id_variables),
        \(x) parse_pod_number(x, dplyr::cur_column(), sheet)
      )
    )
}

# Reader -----------------------------------------------------------------------

#' Read one OD2023 site table with standardized column names
#'
#' @param path Path to the OD2023 Excel workbook.
#' @param sheet Excel sheet name (e.g. `"Tab1"`); must exist in `dict`.
#' @param dict The dictionary from `build_dictionary_2023()`.
#' @param range_data Optional Excel range override; defaults to the dictionary.
#' @param colnames Column-name language: `"en"`, `"pt"`, or `"original"`.
#' @keywords internal
#' @noRd
pod_read_table <- function(path, sheet, dict, range_data = NULL,
                           colnames = "en", ...) {

  if (!file.exists(path)) {
    cli::cli_abort("File not found: {.file {path}}")
  }
  if (!sheet %in% dict$name_excel_file) {
    cli::cli_abort(c(
      "Invalid sheet name: {.val {sheet}}",
      "i" = "Available sheets: {toString(dict$name_excel_file)}"
    ))
  }
  valid_colnames <- c("original", "en", "pt")
  if (!colnames %in% valid_colnames) {
    cli::cli_abort(c(
      "Invalid colnames option: {.val {colnames}}",
      "i" = "Must be one of: {toString(valid_colnames)}"
    ))
  }

  table_info <- dict |> dplyr::filter(name_excel_file == sheet)

  # Travel matrices are wide origin x destination grids; name them positionally.
  # Tab29 is missing destination zone 347 in the source file. The 070225
  # workbook names Tab25-Tab30 in lower case; the REV workbook does not.
  travel_sheets <- paste0("tab", 24:30)

  if (tolower(sheet) %in% travel_sheets) {
    if (tolower(sheet) == "tab29") {
      col_names <- c("zone_id_origin", paste0("zone_dest_", c(1:346, 348:527)), "total")
    } else {
      col_names <- c("zone_id_origin", paste0("zone_dest_", 1:527), "total")
    }
  } else {
    col_names <- switch(colnames,
      "en"       = table_info$colnames[[1]]$colname_en,
      "pt"       = table_info$colnames[[1]]$colname_pt,
      "original" = table_info$colnames[[1]]$colname_original
    )
  }

  range_data <- range_data %||% table_info$range_data

  cli::cli_alert_info("Reading sheet {.val {sheet}}")

  pod <- tryCatch(
    readxl::read_excel(
      path = path, sheet = sheet, range = range_data,
      col_names = col_names, ...
    ),
    error = function(e) {
      cli::cli_abort(c("Error reading Excel file:", "x" = e$message))
    }
  )

  # Zone-ID coercion warns on the trailing note rows, which are then dropped.
  pod <- suppressWarnings(pod_clean_table_basic(pod, sheet))

  attr(pod, "sheet_name") <- sheet
  attr(pod, "language") <- colnames

  cli::cli_alert_success("Read {.val {sheet}} ({colnames}): {table_info$full_name}")
  return(pod)
}

# Inspection helpers -----------------------------------------------------------

#' List available OD2023 tables
#' @keywords internal
#' @noRd
list_pod_tables <- function(dict) {
  cli::cli_h2("Available OD2023 tables:")
  for (i in seq_len(nrow(dict))) {
    cli::cli_bullets(c(
      "*" = "{dict$name_excel_file[i]}: {dict$name_short[i]}"
    ))
  }
  invisible(dict)
}

#' Show column names for one OD2023 table
#' @keywords internal
#' @noRd
show_pod_columns <- function(sheet, dict, language = c("en", "pt", "original")) {
  language <- match.arg(language)
  if (!sheet %in% dict$name_excel_file) {
    cli::cli_abort(c(
      "Invalid sheet name: {.val {sheet}}",
      "i" = "Use list_pod_tables() to see available tables"
    ))
  }
  cols <- dict |>
    dplyr::filter(name_excel_file == sheet) |>
    dplyr::pull(colnames) |>
    _[[1]]
  col_names <- switch(language,
    "en"       = cols$colname_en,
    "pt"       = cols$colname_pt,
    "original" = cols$colname_original
  )
  cli::cli_h3("Column names for {.val {sheet}} ({language}):")
  cli::cli_bullets(paste0("* ", col_names))
  invisible(col_names)
}

# Builder ----------------------------------------------------------------------

#' Build all OD2023 site tables
#'
#' @param sources Source paths from `od2023_sources()`.
#' @param colnames Column-name language passed to `pod_read_table()`.
#' @return A named list of tibbles (`table_01`, `table_02`, ... `table_23a`).
#' @keywords internal
#' @noRd
build_pod_tables_2023 <- function(sources = od2023_sources(),
                                  colnames = "en") {

  dict <- build_dictionary_2023(sources)
  path_xlsx <- sources$workbook

  tables <- purrr::map2(
    dict$name_excel_file,
    dict$range_data,
    \(sheet, rng) pod_read_table(path_xlsx, sheet, dict, rng, colnames = colnames),
    .progress = TRUE
  )

  names(tables) <- stringr::str_replace(dict$tbl_name, "Tabela ", "table_")
  tables
}
