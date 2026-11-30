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
- **`data-2023`** — zone tables for the 2023 survey, ready to publish:
  - `tbl_pod_2023.csv.gz` — zone-level aggregated tables, same schema as 2017
  - `geo_pod_2023.rds` — zone-level tables joined to the 2023 zone geometry
    (`sf`)
  - Travel tables: TODO.

The `.csv.gz` files are tab-delimited in both years, despite the extension.

## Layout

- `data/` — the built artifacts (also published as the Release assets above).
- `build/` — the pipeline that produces them. Two waves, two sources:
  - **2017** (from the raw SQLite database):
    - `build_pod_tables.R`, `build_pod_travel_table.R` — the table builders
      (`import_pod_*`, `pod_table_*`, `connect_pod_db`). These were relocated out
      of the `odsp` package so it stays a pure serving layer.
  - **2023** (from the published Excel "site tables" + Word table-list doc —
    there is no equivalent SQLite database for this wave):
    - `dictionary_2023.R` — `build_dictionary_2023()` parses the sheet list,
      table names, per-table Excel ranges, and column dictionary into
      `dictionary_pod23`.
    - `build_pod_tables_2023.R` — `build_pod_tables_2023()` reads all 32 site
      tables (incl. the wide origin×destination travel matrices Tab24–30) into
      tidy tibbles with standardized English names.
    - `aggregate_2023.R` — `aggregate_pod_tables_2023()` rolls the site tables
      up into the **same 77-column curated schema as the 2017 `tbl_pod`**, so
      `read_od_table(year = 2023)` matches 2017 column-for-column.
    - `shapes_2023.R` — `build_shapes_2023()` builds the 2023 zone/district/
      municipality `sf` boundaries (CBD flag + São Paulo region join).
    - `standard_names_2023.R` — curated English column names per table, kept as
      a reference / cross-check (the same names also ship in the column
      dictionary's `new_names`).
    - `run_2023.R` — orchestrates the 2023 build and writes
      `data/tbl_pod_2023.csv.gz` + `data/geo_pod_2023.rds`.
    - `validate_2023.R` — checks the built zone table against the published
      "Total RMSP" rows, the zone/district/municipality structure, the share
      units and the 2017 schema.
  - `run.R` — orchestrates the 2017 build and writes `data/`.
  - `manifest.R` — prints the integrity manifest, by year, to paste into
    `odsp`.

## Rebuilding (once per survey wave)

### 2017

1. Place the raw SQLite database at `data-raw/DB_ORIGEM_DESTINO_SP` (not
   redistributed here).
2. From the repo root: `Rscript build/run.R` (needs `odsp` installed plus the
   build packages: DBI, RSQLite, dplyr, tidyr, purrr, stringr, janitor, sf,
   readr, vroom).
3. `Rscript build/manifest.R` and paste the output into `od_data_manifest()` in
   `odsp`'s `R/cache.R` — the md5s must match these files.
4. Upload the four `data/` files to a Release (`gh release create <tag>
   <files>`); the matching survey year gets its own tag.

### 2023

Place the OD2023 source files under `data-raw/2023/` (not redistributed here;
download the "Pacote de Anexos" from the survey site):

```
data-raw/2023/Tabelas_Site_OD2023_070225.xlsx   # the 32 site tables
data-raw/2023/Lista de tabelas OD2023.docx       # table-list doc
data-raw/2023/pod_variable_name.xlsx             # column dictionary ("OD 2023" sheet)
data-raw/2023/Shape/{Zonas,Distritos_..._region,Municipios}_2023.{shp,...}
data-raw/shapesMiniAnel/                          # shared CBD boundary
data-raw/district_regions.csv                     # shared district→region lookup
```

Then build the curated zone artifacts (extra packages: `officer`, `readxl`,
`here`, `tibble`, `stringi`):

```sh
Rscript build/run_2023.R
# -> data/tbl_pod_2023.csv.gz  (527 zones x 77 cols, same schema as 2017)
#    data/geo_pod_2023.rds     (same, joined to 2023 zone geometry)
Rscript build/validate_2023.R
Rscript build/manifest.R      # paste into od_data_manifest() in odsp
```

Upload the two files to the `data-2023` Release
(`gh release create data-2023 data/tbl_pod_2023.csv.gz data/geo_pod_2023.rds`).

Shares (`share_*`) are percentages (0 to 100), as in 2017. Zones that Metrô did
not survey (parks, airports, campuses and other low-density zones) have `NA`
household, population and income values in 2023; the 2017 table stores `0`.

**Editorial note:** 2023 income (`income_avg`/`income_pc`/`income_med`) is left
**nominal** (2023 R$). The 2017 builder deflates income with an IPC-FIPE factor;
there is no 2023 equivalent baked in. Pick a deflator before publishing if you
want 2017↔2023 income comparable in real terms.

Still to do: the 2023 **travel tables**. The 2023 travel site tables (Tab16–23
and the matrices Tab24–30) do not map 1:1 onto the 2017 motive/mode/od/time
list, so they need a separate editorial pass and a later upload to
`data-2023`.

## Source

Original survey: <https://www.metro.sp.gov.br/pesquisa-od/>. The raw microdata
is **not** redistributed here — see `read_od_microdata()` in `odsp`.
