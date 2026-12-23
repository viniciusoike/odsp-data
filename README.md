# odsp-data

Data assets for the [`odsp`](https://github.com/viniciusoike/odsp) R package.

This repository hosts the pre-built data files for the **São Paulo
Origin-Destination Survey** (*Pesquisa Origem-Destino* / POD, conducted by
Metrô-SP). The `odsp` package downloads these on demand and caches them locally
— they are intentionally kept out of the R package tarball.

## Releases

- **`data-2017`** — curated tables and travel tables for the 2017 survey:
  - `tbl_pod.csv.gz` — zone-level aggregated tables
  - `tbl_pod_travel.rds` — travel tables (motive, mode, OD, time)
  - `geo_pod.rds` — zone-level tables joined to geometry (`sf`)
  - `geo_pod_travel.rds` — travel tables joined to geometry (`sf`)
- **`data-2023`** — zone tables and boundaries for the 2023 survey:
  - `tbl_pod_2023.csv.gz` — zone-level aggregated tables, same schema as 2017
  - `geo_pod_2023.rds` — zone-level tables joined to the 2023 zone geometry
    (`sf`)
  - `zones_2023.rds`, `districts_2023.rds`, `cities_2023.rds` — the 2023
    boundaries (`sf`), served by odsp's `read_od_zones()`,
    `read_od_districts()` and `read_od_municipalities()`
  - `tbl_pod_travel_2023.rds`, `geo_pod_travel_2023.rds` — travel tables, same
    structure as 2017
  - `crosswalk_2017_2023.csv.gz` — 2017 <-> 2023 zone crosswalk, both
    directions, with population and jobs weights for the split 2017 zones

The `.csv.gz` files are tab-delimited in both years, despite the extension.

## Layout

- `data/` — the built artifacts (also published as the Release assets above).
- `build/` — the pipeline that produces them. Two waves, two sources:
  - `raw_dir.R` — `odsp_raw_dir()` locates the raw inputs and
    `connect_pod_db()` opens the 2017 database read-only.
  - **2017** (from the raw SQLite database):
    - `build_pod_tables.R`, `build_pod_travel_table.R` — the table builders
      (`import_pod_*`, `pod_table_*`). These were relocated out
      of the `odsp` package so it stays a pure serving layer. The travel
      shapers (`travel_motive_tables()`, `travel_mode_tables()`,
      `travel_od_tables()`) are shared with the 2023 build.
  - **2023** (from the published Excel "site tables" + Word table-list doc —
    there is no equivalent SQLite database for this wave):
    - `sources_2023.R` — `od2023_sources()` names the input files of the
      19/02/2025 package.
    - `dictionary_2023.R` — `build_dictionary_2023()` parses the sheet list,
      table names, per-table Excel ranges, and column dictionary into
      `dictionary_pod23`.
    - `build_pod_tables_2023.R` — `build_pod_tables_2023()` reads all 32 site
      tables (incl. the wide origin×destination travel matrices Tab24–30) into
      tidy tibbles with standardized English names.
    - `aggregate_2023.R` — `aggregate_pod_tables_2023()` rolls the site tables
      up into the **same 77-column curated schema as the 2017 `tbl_pod`**, so
      `read_od_table(year = 2023)` matches 2017 column-for-column.
    - `build_pod_travel_tables_2023.R` — `build_pod_travel_tables_2023()`
      shapes Tab21 (mode), Tab23 (motive), Tab30 (OD matrix) and the trip
      microdata (travel time) into the 2017 travel tables, with the 2017 mode
      and motive groups.
    - `shapes_2023.R` — `build_shapes_2023()` builds the 2023 zone/district/
      municipality `sf` boundaries (CBD flag + São Paulo region join).
    - `standard_names_2023.R` — curated English column names per table, kept as
      a reference / cross-check (the same names also ship in the column
      dictionary's `new_names`).
    - `run_2023.R` — orchestrates the 2023 build and writes the zone tables
      and boundaries to `data/`.
    - `crosswalk.R` — builds the 2017 <-> 2023 zone crosswalk from Metrô's
      official correspondence sheet, 2022 census tracts (`geobr`, `censobr`)
      and the 2023 jobs table.
    - `validate_2023.R` — checks the built zone table against the published
      "Total RMSP" rows, per-zone plausibility, agreement with 2017, the
      zone/district/municipality structure, the share units, the boundary
      geometry and the 2017 schema.
  - `tests/` — testthat tests for the 2023 table reader, the 2023 travel
    tables, the zone crosswalk and the raw-input location
    (`Rscript -e 'testthat::test_dir("build/tests")'`).
  - `run.R` — orchestrates the 2017 build and writes `data/`.
  - `manifest.R` — prints the integrity manifest, by year, to paste into
    `odsp`.

## Rebuilding (once per survey wave)

### Raw inputs

The build reads raw inputs from `$DATA_ROOT/odsp/raw/`. Set `DATA_ROOT` in
`~/.Renviron`, for example `DATA_ROOT="/Volumes/T7 Touch/bases-de-dados"`.
When `DATA_ROOT` is unset, the build reads from `data-raw/` instead. When it is
set but the folder is missing, for example because the drive is unplugged, the
build stops with an error. The paths below are relative to that raw-input
folder.

### 2017

1. Place the raw SQLite database at `DB_ORIGEM_DESTINO_SP` in the raw-input
   folder (not redistributed here). The build opens it read-only.
2. From the repo root: `Rscript build/run.R` (needs `odsp` installed plus the
   build packages: DBI, RSQLite, dplyr, tidyr, purrr, stringr, janitor, sf,
   readr, vroom, here, cli).
3. `Rscript build/manifest.R` and paste the output into `od_data_manifest()` in
   `odsp`'s `R/cache.R` — the md5s must match these files.
4. Upload the four `data/` files to a Release (`gh release create <tag>
   <files>`); the matching survey year gets its own tag.

### 2023

The 2023 build reads Metrô's **revised site package of 19/02/2025**:

- File: `Site_190225_PesquisaOD2023.zip`
- URL: <https://transparencia.metrosp.com.br/sites/default/files/Site_190225_PesquisaOD2023.zip>
- sha256: `1844d38ad83c86cbb679f24c04e317aa49704c5009f8e5a0d0246f026f06bd9d`

It replaces the package of 07/02/2025 (`Tabelas_Site_OD2023_070225.xlsx`),
whose Tab1, Tab6 and Tab7 give wrong households, families, cars, total income
and income per capita for most zones from 115 to 527: households differ in
379, families in 414 and cars in 398 (zone 358, Cascatas, had 67,369
households for 6,546 people). The error comes from the household and family
expansion factors (`FE_DOM`, `FE_FAM`) of the earlier microdata
(`Banco2023_divulgacao_310125`), which reproduce those tables exactly; the
190225 microdata reproduces the revised ones. The other site tables, the
table-list text and the shapefiles are the same in both packages.

Download the zip to `2023/` in the raw-input folder and extract it to
`2023/rev_190225/` (not redistributed here). `build/sources_2023.R`
names every input:

```
2023/rev_190225/Tabelas_Site_OD2023_REV_190225.xlsx  # the 32 site tables
2023/rev_190225/Lista de tabelas OD2023-190225.docx   # table-list doc
2023/rev_190225/002_Site Metro Mapas_190225/Shape/    # zone, district, municipality shapefiles
2023/rev_190225/Corresp2017_2023_190225.xlsx          # 2017 -> 2023 zone correspondence
2023/pod_variable_name.xlsx                           # column dictionary ("OD 2023" sheet)
shapesMiniAnel/                                       # shared CBD boundary
district_regions.csv                                  # shared district→region lookup
```

Then build the curated zone artifacts (extra packages: `officer`, `readxl`,
`here`, `tibble`, `stringi`):

```sh
Rscript build/run_2023.R
# -> data/tbl_pod_2023.csv.gz  (527 zones x 77 cols, same schema as 2017)
#    data/geo_pod_2023.rds     (same, joined to 2023 zone geometry)
#    data/{zones,districts,cities}_2023.rds
#    data/tbl_pod_travel_2023.rds, data/geo_pod_travel_2023.rds
Rscript build/validate_2023.R
Rscript build/crosswalk.R     # -> data/crosswalk_2017_2023.csv.gz
Rscript build/manifest.R      # paste into od_data_manifest() in odsp
```

`validate_2023.R` also checks each surveyed zone: people per household between
1.5 and 5, families per household between 1 and 1.3, per-capita income below
mean family income, and rank agreement of population, households, cars and
income with the 2017 zone of the same name. The 070225 workbook fails these
checks; to see it, build it to another folder and validate that folder:

```sh
RAW="$(Rscript -e 'source("build/raw_dir.R"); cat(odsp_raw_dir())')"
Rscript build/run_2023.R "$RAW/2023/Tabelas_Site_OD2023_070225.xlsx" /tmp/od2023_070225
Rscript build/validate_2023.R /tmp/od2023_070225 "$RAW/2023/Tabelas_Site_OD2023_070225.xlsx"
```

Upload the `data/*_2023.*` files to the `data-2023` Release
(`gh release create data-2023 data/*_2023.*`, or `gh release upload` for files
added later).

Boundaries are repaired on the sphere (s2) and cast to MULTIPOLYGON; code
columns are numeric, as in 2017.

Shares (`share_*`) are percentages (0 to 100), as in 2017. Zones that Metrô did
not survey (parks, airports, campuses and other low-density zones) have `NA`
household, population and income values in 2023; the 2017 table stores `0`.

**Editorial note:** 2023 income (`income_avg`/`income_pc`/`income_med`) is left
**nominal**, in reais of October 2023. The 2017 builder multiplies income by an
IPC-FIPE factor of 1.1609; there is no 2023 equivalent baked in. Pick a
deflator before comparing 2017 and 2023 income in real terms.

The 2023 **travel tables** follow the 2017 structure: trips attracted by
motive (Tab23) and by main mode (Tab21) per destination zone, and the total OD
matrix (Tab30). Motive and mode categories use the 2017 labels, so Metrô's
"Táxi não convencional/app" is stored as "Táxi não convencional" and
"Passageiro de moto e de mototáxi" as "Passageiro de moto". Zones that Metrô
marks "-" in Tab21 and Tab23 attract no trips and store `0`, as in 2017.

Travel time is the trip-weighted mean duration (`duracao`, weight `fe_via`) by
origin zone and trip type, computed from the 2023 microdata
(`Banco2023_divulgacao_190225.sav`). The same computation reproduces the
published 2017 table exactly. Metrô's Tab20 is not used: it is by zone of
residence, and its "A pé" and "Bicicleta" headers are swapped. A zone with no
trips of a type stores `0`, as in 2017. As in 2017, only `travel_time` carries
geometry in `geo_pod_travel_2023.rds`.

## Source

Original survey: <https://www.metro.sp.gov.br/pesquisa-od/>. The raw microdata
is **not** redistributed here — see `read_od_microdata()` in `odsp`.

## Licence

The data is under CC BY 4.0 and the code is under the MIT licence. Metrô's rules of
use also apply to the data. They require citing the Portal da Transparência do Metrô
and keeping a statement on edited content. [LICENSE-DATA.md](LICENSE-DATA.md) has the
text to copy.
