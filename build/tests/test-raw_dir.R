# Tests for the raw-input location. Run from the repo root:
#   Rscript -e 'testthat::test_dir("build/tests")'

`%||%` <- rlang::`%||%`
source(here::here("build", "raw_dir.R"))
source(here::here("build", "sources_2023.R"))

local_data_root <- function(env = parent.frame()) {
  root <- withr::local_tempdir(.local_envir = env)
  dir.create(file.path(root, "odsp", "raw"), recursive = TRUE)
  withr::local_envvar(DATA_ROOT = root, .local_envir = env)
  root
}

local_pod_db <- function(root) {
  path <- file.path(root, "odsp", "raw", "DB_ORIGEM_DESTINO_SP")
  con <- DBI::dbConnect(RSQLite::SQLite(), dbname = path)
  DBI::dbWriteTable(con, "zones", data.frame(code_zone = 1:2))
  DBI::dbDisconnect(con)
  path
}

test_that("raw inputs live under DATA_ROOT when it is set", {
  root <- local_data_root()
  expect_equal(
    odsp_raw_dir("2023", "x.xlsx"),
    file.path(root, "odsp", "raw", "2023", "x.xlsx")
  )
})

test_that("a set DATA_ROOT without the odsp folder aborts and names it", {
  withr::local_envvar(DATA_ROOT = file.path(tempdir(), "unplugged-drive"))
  expect_error(odsp_raw_dir(), "DATA_ROOT")
})

test_that("an unset DATA_ROOT falls back to data-raw with a message", {
  withr::local_envvar(DATA_ROOT = NA)
  expect_message(
    path <- odsp_raw_dir("2023"),
    "DATA_ROOT"
  )
  expect_equal(path, here::here("data-raw", "2023"))
})

test_that("the 2023 sources resolve under DATA_ROOT", {
  root <- local_data_root()
  raw <- file.path(root, "odsp", "raw")
  sources <- od2023_sources()
  expect_equal(
    sources$variables,
    file.path(raw, "2023", "pod_variable_name.xlsx")
  )
  expect_equal(sources$cbd, file.path(raw, "shapesMiniAnel"))
  expect_equal(sources$regions, file.path(raw, "district_regions.csv"))
})

test_that("a missing survey database aborts without creating a file", {
  root <- local_data_root()
  expect_error(connect_pod_db(), "DB_ORIGEM_DESTINO_SP")
  expect_false(file.exists(file.path(
    root,
    "odsp",
    "raw",
    "DB_ORIGEM_DESTINO_SP"
  )))
})

test_that("the survey database opens read-only", {
  root <- local_data_root()
  local_pod_db(root)
  con <- connect_pod_db()
  withr::defer(DBI::dbDisconnect(con))
  expect_equal(DBI::dbReadTable(con, "zones")$code_zone, 1:2)
  expect_error(DBI::dbExecute(con, "DELETE FROM zones"), "readonly")
})
