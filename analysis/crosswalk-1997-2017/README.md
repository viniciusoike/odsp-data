# Zone crosswalks for 1997, 2007 and 2017

This folder tests whether Metrô's zone correspondences are good enough to
compare the 1997, 2007 and 2017 surveys.

- **2007–2017:** the official table works. Zone boundaries that moved outside it
  affect 0.1% of residents and 0.4% of trips. `build/crosswalk.R` builds
  `data/crosswalk_2007_2017.csv.gz` from it.
- **1997–2007:** the official table misplaces 1.6% of residents and 1.8% of
  trips, and 61 of the 389 zones of 1997 are off by more than 5% in residents.
  No crosswalk is published for this pair.

## What the tables leave out

Metrô's tables cover every zone and give each newer zone one parent, so zones
only split. In 1997–2007, 59 zones split and there are 460 pairs. In 2007–2017,
48 zones split and there are 517 pairs. The maps show other changes: strips of
land pass from one zone to a neighbour and no table records them.

The 2007 and 2017 records have coordinates. The table below compares the zone
that holds each record on the older map with the zone the official table gives.
Moves under 1% of the area of both zones count as drawing noise.

| Pair | Measure | Moved | Zones off by more than 5% | More than 10% | More than 25% |
|---|---|---|---|---|---|
| 1997–2007 (389 zones) | Residents | 1.6% | 61 | 35 | 16 |
| | Trips | 1.8% | 84 | 43 | 17 |
| | Jobs | 2.1% | 96 | 49 | 16 |
| 2007–2017 (460 zones) | Residents | 0.1% | 12 | 7 | 4 |
| | Trips | 0.4% | 32 | 13 | 4 |
| | Jobs | 0.6% | 39 | 25 | 5 |

The census gives the same size for the moves of residents: 1.5% in 2000 and
1.6% in 2010 for 1997–2007, and 0.1% in 2010 for 2007–2017.
`output/zone_differences.csv` lists every zone. A 5% gap in one zone can come
from a handful of sampled households, so read the counts as orders of magnitude.

## Weights for the 2007 zones that split

Going from 2007 to 2017, the crosswalk splits a zone by residents in the 2010
census (`weight_pop`) or by jobs published for 2017 (`weight_jobs`). The error
below is the share of residents or jobs, in the 48 split zones, that differs
from where the 2007 sample is.

| Weight | Residents | Jobs |
|---|---|---|
| Census 2010 residents | 20.2 | 28.0 |
| 2017 households | 20.2 | 27.5 |
| 2017 residents | 20.4 | 27.9 |
| 2017 jobs | 27.9 | 21.7 |
| Area | 26.0 | 26.2 |
| Equal parts | 27.5 | 28.4 |

Sampling noise alone would give about 12 for residents, because each 2007 zone
has few sampled households. The rest is a real error of the weights, or comes
from households being sampled in clusters. Zone 344 has the largest gap: the
census puts 45% of its residents in zone 377 and the sample puts 22%.
Totals of 2007 on the 2017 zones are therefore approximate inside a split zone.
From 2017 to 2007 no zone is split, so this error does not arise.

## Options for 1997–2007

Each option is applied to the 2007 records and compared with the 1997 map. This
uses only records located in the zone they are coded to, so the counts for the
official table can differ slightly from the first table.

| Option | Areas | Residents misplaced (net) | Areas off by more than 5%: residents | Trips | Jobs |
|---|---|---|---|---|---|
| Official table | 389 | 1.29% | 61 | 84 | 97 |
| Split by 2010 census residents | 389 | 1.01% | 56 | 84 | 108 |
| Merge zones with moves of 10% or more | 331 | 0.45% | 18 | 23 | 27 |
| Merge zones with moves of 5% or more | 287 | 0.21% | 2 | 1 | 1 |
| Merge zones with moves of 2% or more | 234 | 0.01% | 0 | 0 | 0 |
| Municipalities | 39 | 0.20% | 1 | 1 | 2 |

Census shares barely help. Merging works, at the cost of detail: at 5%, 165 of
the 389 zones join 63 larger areas. `output/merged_areas_1997_2007.csv` has the
area of each zone under the three thresholds. The merges were chosen with the
same 2007 records that score them, so their errors are a lower bound.

The 1997 records have no coordinates. Nothing here tests the 1997 data itself.

## Running

```sh
Rscript analysis/crosswalk-1997-2017/run.R
```

This takes about a minute and then checks the outputs against this page. It
needs the raw files under `DATA_ROOT/odsp/raw/` (see `build/raw_dir.R`) and, on
the first run, an internet connection for the census tracts (`geobr` and
`censobr`). The `.rds` files in `output/` hold record-level data and stay out of
git.
