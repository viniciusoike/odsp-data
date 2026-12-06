# Raw-input location
#
# Raw survey inputs live outside the repo, under the DATA_ROOT folder set in
# ~/.Renviron (e.g. DATA_ROOT="/Volumes/T7 Touch/bases-de-dados"), at
# DATA_ROOT/odsp/raw/. When DATA_ROOT is unset, the build falls back to the
# repo's data-raw/ folder.

#' Path to a raw input
#'
#' @param ... Path components below the raw-input folder.
#' @return A file path. Aborts when DATA_ROOT is set but its odsp folder is
#'   missing, e.g. because the external drive is unplugged or locked.
#' @keywords internal
#' @noRd
odsp_raw_dir <- function(...) {
  data_root <- Sys.getenv("DATA_ROOT")

  if (!nzchar(data_root)) {
    cli::cli_inform(
      "{.envvar DATA_ROOT} is not set; reading raw inputs from {.path data-raw}."
    )
    return(here::here("data-raw", ...))
  }

  root <- file.path(data_root, "odsp", "raw")
  if (!dir.exists(root)) {
    cli::cli_abort(c(
      "Raw inputs not found at {.path {root}}.",
      "i" = "{.envvar DATA_ROOT} is {.path {data_root}}.",
      "i" = "Plug in and unlock the data drive, or unset {.envvar DATA_ROOT}."
    ))
  }
  file.path(root, ...)
}

#' Connect to the 2017 POD database, read-only
#'
#' @return A `SQLiteConnection`. Aborts when the database file is missing,
#'   instead of letting SQLite create an empty one.
#' @keywords internal
#' @noRd
connect_pod_db <- function() {
  path <- odsp_raw_dir("DB_ORIGEM_DESTINO_SP")
  if (!file.exists(path)) {
    cli::cli_abort("Survey database not found at {.path {path}}.")
  }
  DBI::dbConnect(RSQLite::SQLite(), dbname = path, flags = RSQLite::SQLITE_RO)
}
