# Build the OD2023 table dictionary
#
# The 2023 wave is published as Excel "site tables" plus a Word table-list doc,
# not as the SQLite database used for 2017. `build_dictionary_2023()` parses the
# sheet list, the Word table names, the per-table Excel ranges, and the column
# dictionary into a single tibble (`dictionary_pod23`) that drives
# `build_pod_tables_2023.R`. Returns the dictionary; sourced, not run for side
# effects.

# Helpers ----------------------------------------------------------------------

#' Standardize a string: strip accents, lowercase, drop punctuation, snake_case
#' @keywords internal
#' @noRd
simplify_string <- function(x) {
  y <- stringi::stri_trans_general(x, id = "latin-ascii")
  y <- stringr::str_to_lower(y)
  y <- stringr::str_remove_all(y, "[[:punct:]]")
  y <- stringr::str_squish(y)
  y <- stringr::str_replace_all(y, " ", "_")
  return(y)
}

#' Normalize a table id to "<2-digit><optional a>" (e.g. "Tabela 1" -> "01",
#' "Tabela 18a" -> "18a"). Used to join the dictionary skeleton (docx-derived,
#' unpadded) to the column dictionary (workbook, zero-padded).
#' @keywords internal
#' @noRd
norm_tbl_id <- function(x) {
  num <- stringr::str_extract(x, "[0-9]{1,2}")
  suffix <- stringr::str_extract(x, "(?<=[0-9])a")
  suffix <- ifelse(is.na(suffix), "", suffix)
  paste0(stringr::str_pad(num, 2, pad = "0"), suffix)
}

# Builder ----------------------------------------------------------------------

#' Build the OD2023 table dictionary
#'
#' @param dir_2023 Directory holding the 2023 source files (defaults to
#'   `data-raw/2023`).
#' @return A tibble with one row per table: Excel sheet name, full/short names,
#'   header and data ranges, and a nested `colnames` column (original/en/pt).
#' @keywords internal
#' @noRd
build_dictionary_2023 <- function(dir_2023 = here::here("data-raw", "2023")) {

  path_xlsx <- file.path(dir_2023, "Tabelas_Site_OD2023_070225.xlsx")
  path_doc  <- file.path(dir_2023, "Lista de tabelas OD2023.docx")
  path_vars <- file.path(dir_2023, "pod_variable_name.xlsx")

  ## Table names from the Word doc ----

  sheets <- readxl::excel_sheets(path_xlsx)

  doc <- officer::read_docx(path_doc)
  doc_content <- officer::docx_summary(doc)
  tbl_names <- doc_content$text
  # Keep only lines like "Tabela 1 ...", "Tabela 12 ..."
  tbl_names <- tbl_names[stringr::str_detect(tbl_names, "^Tabela [0-9]{1,2}")]

  dictionary <- tibble::tibble(
    file_name_original = tbl_names,
    name_excel_file = sheets
  )

  dictionary <- dictionary |>
    dplyr::mutate(
      # Add a space between numbers and hyphens
      full_name = stringr::str_replace(file_name_original, "(\\d)([-])", "\\1 \\2"),
      tbl_code = stringr::str_extract(full_name, "(?<=^Tabela )[0-9]{1,2}a?"),
      tbl_name = stringr::str_extract(full_name, "Tabela [0-9]{1,2}a?"),
      name_short = ifelse(
        !stringr::str_detect(full_name, "Matriz de"),
        stringr::str_extract(full_name, "(?<=(- | - )).+(?= (e|por) Zona )"),
        stringr::str_extract(full_name, "(?<=Tabela [0-9]{1,2} - ).+")
      ),
      # Small exception for the general/overview table
      name_short = ifelse(name_excel_file == "Tab1", "Dados Gerais", name_short),
      name_simplified = simplify_string(name_short)
    )

  ## Per-table Excel ranges ----
  # Hand-verified header/data ranges, in sheet order. Travel matrices
  # (Tab24-30) span columns out to TI/TH; tab29 is missing destination zone 347.

  range_header <- c(
    "A7:K9", "A7:M9", "A7:G8", "A7:E8", "A7:G9", "A7:E9", "A7:F8",
    "A7:K10", "A7:J10", "A7:D8", "A7:E9", "A7:P10", "A7:J9", "A7:E9",
    "A7:D9", "A7:P9", "A7:F10", "A7:L10", "A7:M9", "A7:K8", "A7:E9",
    "A7:P9", "A7:F9", "A7:L10", "A7:M9", "A7:TI9", "A7:TI9", "A7:TI9",
    "A8:TI10", "A7:TI9", "A7:TH9", "A7:TI9"
  )

  range_data <- c(
    "A8:K537", "A8:M537", "A8:G536", "A8:E536", "A8:G537", "A8:E537",
    "A8:F536", "A8:K538", "A8:J538", "A8:D536", "A8:E537", "A8:P538",
    "A8:J537", "A8:E537", "A8:D537", "A10:P537", "A8:F538", "A8:L538",
    "A8:M537", "A8:K536", "A8:E537", "A8:P537", "A8:F537", "A8:L538",
    "A8:M537", "A10:TI536", "A10:TI536", "A10:TI536", "A11:TI537", "A10:TI536",
    "A10:TH536", "A10:TI536"
  )

  dictionary_pod23 <- dictionary |>
    dplyr::mutate(
      range_header = range_header,
      range_data = range_data,
      .before = tbl_code
    )

  ## Column-name dictionary ----
  # The workbook's "OD 2023" sheet holds one row per column with the original
  # Portuguese label, a curated English name, and a snake_case Portuguese name.
  # It covers the 25 non-matrix tables (Tabela 01 .. 23a); the travel matrices
  # (Tab24-30) are named positionally by the reader and have no entry here.

  tab_variables <- readxl::read_excel(path_vars, sheet = "OD 2023", skip = 1)
  tab_variables <- tab_variables |>
    dplyr::transmute(
      tbl_join = norm_tbl_id(.data[["Table"]]),
      colname_original = .data[["Original Column Name"]],
      colname_en = .data[["new_names"]],
      colname_pt = .data[["Simplified Column Name"]]
    ) |>
    tidyr::nest(colnames = c(colname_original, colname_en, colname_pt))

  dictionary_pod23 <- dictionary_pod23 |>
    dplyr::mutate(tbl_join = norm_tbl_id(tbl_code)) |>
    dplyr::left_join(tab_variables, by = "tbl_join") |>
    dplyr::select(-tbl_join)

  return(dictionary_pod23)
}
