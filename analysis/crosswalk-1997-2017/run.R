# Run the 1997-2007 and 2007-2017 crosswalk analysis, then its tests.
# From the odsp-data root:
#   Rscript analysis/crosswalk-1997-2017/run.R

dir <- here::here("analysis", "crosswalk-1997-2017")
scripts <- c(
  "01_inputs.R",
  "02_boundary_moves.R",
  "03_split_weights.R",
  "04_options_1997_2007.R"
)

for (script in scripts) {
  cli::cli_h1(script)
  callr::rscript(file.path(dir, "R", script), show = TRUE)
}

testthat::test_dir(file.path(dir, "tests"), stop_on_failure = TRUE)
