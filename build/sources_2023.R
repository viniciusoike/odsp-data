# OD2023 source files
#
# The 2023 build reads Metrô's revised site package of 19/02/2025
# (Site_190225_PesquisaOD2023.zip), extracted to 2023/rev_190225/ under the raw-input folder.
# It replaces the 07/02/2025 workbook, whose Tab1, Tab6 and Tab7 assigned
# household, family, car and income values to the wrong zones. See
# build/README.md.
# Inputs are read from odsp_raw_dir() (DATA_ROOT/odsp/raw, or data-raw/).

source(here::here("build", "raw_dir.R"))

#' Paths of the OD2023 source files
#'
#' @param root Directory holding the 2023 sources (defaults to
#'   `odsp_raw_dir("2023")`).
#' @param workbook Optional path to a different site-table workbook, e.g. the
#'   superseded 070225 file, to rebuild and compare.
#' @return A named list of file and directory paths.
#' @keywords internal
#' @noRd
od2023_sources <- function(
  root = odsp_raw_dir("2023"),
  workbook = NULL
) {
  rev <- file.path(root, "rev_190225")
  list(
    workbook = workbook %||%
      file.path(rev, "Tabelas_Site_OD2023_REV_190225.xlsx"),
    table_list = file.path(rev, "Lista de tabelas OD2023-190225.docx"),
    microdata = file.path(rev, "Banco2023_divulgacao_190225.sav"),
    shapes = file.path(rev, "002_Site Metro Mapas_190225", "Shape"),
    variables = file.path(root, "pod_variable_name.xlsx"),
    cbd = odsp_raw_dir("shapesMiniAnel"),
    regions = odsp_raw_dir("district_regions.csv")
  )
}
