# Runs the crosswalk analysis end to end, each script in a fresh R process.
# From the odsp-data root: Rscript analysis/crosswalk-2017-2023/run.R

scripts <- list.files(
  here::here("analysis", "crosswalk-2017-2023", "R"),
  pattern = "^[0-9]{2}_.*\\.R$",
  full.names = TRUE
)

for (script in scripts) {
  cli::cli_h1(basename(script))
  status <- system2("Rscript", shQuote(script))
  if (status != 0) {
    cli::cli_abort("{.file {basename(script)}} failed.")
  }
}

testthat::test_dir(here::here("analysis", "crosswalk-2017-2023", "tests"))
