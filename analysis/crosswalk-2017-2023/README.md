# Zone crosswalk between POD 2017 and POD 2023

This folder holds the analysis behind the 2017 ↔ 2023 zone crosswalk served by
`odsp::read_od_crosswalk()`. It compares ways to split the 8 zones that Metrô
divided in 2023, checks the result adversarially, and documents the choice:
census 2022 residents for `weight_pop` and 2023 published jobs for
`weight_jobs`. `report.qmd` is the write-up and `SPEC.md` the approved
design.

## Requirements

- The raw POD files under `DATA_ROOT/odsp/raw/` (see `build/raw_dir.R`). The
  scripts read the official 2017–2023 correspondence, the 2017 and 2023
  microdata (`.sav`), the earlier correspondences and the raw zone
  shapefiles. On this machine they live on the T7 drive, so plug it in first.
- An internet connection on the first run: `geobr` downloads the 2022 census
  tracts (about 380 MB) and `censobr` the tract population table.
- R packages: odsp, sf, dplyr, tidyr, haven, readxl, geobr, censobr, cli,
  here, testthat; for the report also quarto, ggplot2, patchwork, ekioplot
  and knitr.

## Running

From the odsp-data root:

```sh
Rscript analysis/crosswalk-2017-2023/run.R
quarto render analysis/crosswalk-2017-2023/report.qmd
```

`run.R` runs the numbered scripts in `R/` in order, each in a fresh R
process, then runs `tests/`, which check the outputs against the numbers
in `SPEC.md`. The full run takes about 5 minutes, mostly the bootstrap in
`05_compare.R`. Set `B` to fewer draws for a quick pass (`B=50`).

| Script | Does |
|---|---|
| `01_zones.R` | Reads the official correspondence, overlays the zone layers, classifies pairs |
| `02_microdata.R` | Builds weighted household, person, income, job and trip points |
| `03_census.R` | Assigns 2022 census tracts to 2023 zones |
| `04_split_shares.R` | Child shares inside the split parents under each source |
| `05_compare.R` | Scores the methods against point truth, with a bootstrap |
| `06_crossfit.R` | Cross-fit and census-referenced scores |
| `07_verify.R` | Adversarial checks and the like-for-like growth test |
| `08_older_waves.R` | Structure of the 1997–2007 and 2007–2017 correspondences |

`methods.R` holds the weighting and scoring functions shared by 05 and 06,
and `_common.R` the paths and helpers.

## Outputs

Scripts write to `output/`. The CSV files are zone-level summaries and are
committed. The `.rds` files hold record-level microdata extracts, census
geometry and model runs; they are ignored by git and rebuilt by the
pipeline.
