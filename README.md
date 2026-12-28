# odsp-data

Tables, boundaries and a zone panel for the **São Paulo Origin-Destination
Survey** (*Pesquisa Origem e Destino*), conducted by Metrô-SP. The files cover
the 2017 and 2023 waves.

The [`odsp`](https://viniciusoike.github.io/odsp/) R package downloads and caches
the tables and boundaries, so most R users do not need this repository.

## Read the data

In R, use the package.

```r
odsp::read_od_table(year = 2023)
odsp::read_od_zones(year = 2023)
```

You can also read a release file directly. The `.csv.gz` files in the `data-2017`
and `data-2023` releases are tab-delimited.

```r
readr::read_tsv("https://github.com/viniciusoike/odsp-data/releases/download/data-2023/tbl_pod_2023.csv.gz")
```

## Releases

[`data-2017`](https://github.com/viniciusoike/odsp-data/releases/tag/data-2017)
has the curated tables for 2017.

| File | Contents |
|---|---|
| `tbl_pod.csv.gz` | Zone tables: population, age, education, income, cars and jobs |
| `geo_pod.rds` | Zone tables with the zone boundaries (`sf`) |
| `tbl_pod_travel.rds` | Travel tables by purpose, mode, origin and destination, and travel time |
| `geo_pod_travel.rds` | Travel tables, with the boundaries on the travel times |
| `crosswalk_2007_2017.csv.gz` | Links between the 2007 and 2017 zones in both directions, with population and jobs weights |
| `harmonized_areas_1997_2007.csv.gz` | Area of each 1997 and 2007 zone, for comparing the two years on 287 areas |

[`data-2023`](https://github.com/viniciusoike/odsp-data/releases/tag/data-2023)
has the same tables for 2023, the 2023 boundaries and the zone crosswalk.

| File | Contents |
|---|---|
| `tbl_pod_2023.csv.gz`, `geo_pod_2023.rds` | Zone tables, with the columns of 2017 |
| `tbl_pod_travel_2023.rds`, `geo_pod_travel_2023.rds` | Travel tables, with the structure of 2017 |
| `zones_2023.rds`, `districts_2023.rds`, `cities_2023.rds` | Boundaries (`sf`) |
| `crosswalk_2017_2023.csv.gz` | Links between the 2017 and 2023 zones in both directions, with population and jobs weights |

[`panel-2017-2023-v0.1.0`](https://github.com/viniciusoike/odsp-data/releases/tag/panel-2017-2023-v0.1.0)
is an experimental panel of both waves on the 2017 zones, with standard errors.
Its [data dictionary](analysis/panel-dictionary-2017-2023/README.md) describes
the columns and how to test changes.

## Before you compare the waves

- 2017 income is in January 2021 prices and 2023 income is in reais of October
  2023.
- Age shares use the population of the whole region in 2017 and of each zone in
  2023. Compare the age totals instead.
- Zones that Metrô did not survey have `0` for resident values in 2017 and `NA` in
  2023.
- Zone codes differ between the waves. Use the crosswalk to match them.

The help page of
[`read_od_table()`](https://viniciusoike.github.io/odsp/reference/read_od_table.html)
has the details, and the article
[Comparing the 2017 and 2023 waves](https://viniciusoike.github.io/odsp/articles/comparing-2017-2023.html)
explains the limits of the survey data, such as the change in trip weights.

## Repository layout

- `data/` has the files of the `data-2017` and `data-2023` releases.
- `build/` has the scripts that produce them. Its [README](build/README.md)
  explains how to rebuild the files.
- `analysis/` has the panel, the studies behind the crosswalk weights and a test
  of how comparable the 2017 and 2023 waves are.

## Source

Metrô publishes the survey at <https://www.metro.sp.gov.br/pesquisa-od/>. This
repository does not redistribute the microdata. `odsp::read_od_microdata()`
downloads it from Metrô.

## Licence

The data is under CC BY 4.0 and the code is under the MIT licence. Metrô's rules of
use also apply to the data. They require citing the Portal da Transparência do Metrô
and keeping a statement on edited content. [LICENSE-DATA.md](LICENSE-DATA.md) has the
text to copy.
