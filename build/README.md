# Build the data files

These scripts produce the files in `data/`, which are also the assets of the
`data-2017` and `data-2023` releases. Run every command from the repository root.

## Scripts

Both waves share two scripts.

| Script | Purpose |
|---|---|
| `raw_dir.R` | Locates the raw inputs and opens the 2017 database read-only |
| `manifest.R` | Prints the md5 of each file, by year, for `odsp` |

The 2017 files come from a SQLite database.

| Script | Purpose |
|---|---|
| `run.R` | Runs the 2017 build and writes to `data/` |
| `build_pod_tables.R` | Builds the zone tables |
| `build_pod_travel_table.R` | Builds the travel tables. The 2023 build uses its `travel_motive_tables()`, `travel_mode_tables()` and `travel_od_tables()` |

The 2023 files come from the Excel tables, shapefiles and microdata that Metrô
publishes.

| Script | Purpose |
|---|---|
| `run_2023.R` | Runs the 2023 build and writes to `data/` |
| `sources_2023.R` | Names the input files |
| `dictionary_2023.R` | Reads the sheet list, table names, cell ranges and column names |
| `build_pod_tables_2023.R` | Reads the 32 site tables into tidy tibbles with English names |
| `aggregate_2023.R` | Aggregates the site tables into the 77 columns of the 2017 zone table |
| `build_pod_travel_tables_2023.R` | Builds the travel tables from Tab21 (mode), Tab23 (purpose), Tab30 (origin and destination) and the microdata (travel time) |
| `shapes_2023.R` | Builds the zone, district and municipality boundaries |
| `standard_names_2023.R` | Lists the English column names of each table, as a cross-check |
| `crosswalk.R` | Builds the 2007–2017 and 2017–2023 zone crosswalks from Metrô's correspondence sheets, the census tracts of 2010 and 2022, and the jobs of the newer wave |
| `harmonized_areas.R` | Joins the 1997 zones whose boundaries moved into the areas that compare 1997 with 2007 |
| `validate_2023.R` | Checks the 2023 files |

Run the tests with `Rscript -e 'testthat::test_dir("build/tests")'`.

## Raw inputs

The build reads raw inputs from `$DATA_ROOT/odsp/raw/`. Set `DATA_ROOT` in
`~/.Renviron`, for example `DATA_ROOT="/path/to/data"`. When `DATA_ROOT` is unset,
the build reads from `data-raw/` instead. When it is set but the folder is missing,
the build stops with an error. The paths below are relative to that raw-input
folder.

## Rebuild 2017

1. Place the raw SQLite database at `DB_ORIGEM_DESTINO_SP` in the raw-input
   folder (not redistributed here). The build opens it read-only.
2. Run `Rscript build/run.R` (needs `odsp` installed plus the
   build packages: DBI, RSQLite, dplyr, tidyr, purrr, stringr, janitor, sf,
   readr, vroom, here, cli).
3. Run `Rscript build/crosswalk.R 2007-2017`, which writes
   `data/crosswalk_2007_2017.csv.gz`. It needs `metro/od_2007/` and
   `metro/od_2017/` in the raw-input folder.
4. Run `Rscript build/harmonized_areas.R`, which writes
   `data/harmonized_areas_1997_2007.csv.gz`. It needs the maps in
   `metro/od_1997/` and `metro/od_2007/`. It also reads two committed files:
   the groups in `analysis/crosswalk-1997-2017/output/` and the 1997–2007
   correspondence in `analysis/crosswalk-2017-2023/output/`. Run
   `analysis/crosswalk-1997-2017/run.R` to compute the groups again.
5. Run `Rscript build/manifest.R` and paste the output into `od_data_manifest()`
   in `R/cache.R` of the `odsp` repository. `odsp` rejects a download whose md5
   does not match.
6. Upload the `data/` files listed under `2017` in `build/manifest.R` to a Release (`gh release create <tag>
   <files>`); the matching survey year gets its own tag.

## Rebuild 2023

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
Rscript build/crosswalk.R 2017-2023  # -> data/crosswalk_2017_2023.csv.gz
Rscript build/manifest.R      # paste into od_data_manifest(), as for 2017
```

`validate_2023.R` checks the regional totals, the geography, the travel tables and
the columns against 2017. It also checks each surveyed zone: people per household between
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

## Definitions in the 2023 tables

Shares (`share_*`) are percentages (0 to 100), as in 2017. Zones that Metrô did
not survey (parks, airports, campuses and other low-density zones) have `NA`
household, population and income values in 2023, and `0` in the 2017 table.

Income (`income_avg`, `income_pc`, `income_med`) stays in nominal reais of October
2023. The 2017 build multiplies income by an IPC-FIPE factor of 1.1609.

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
