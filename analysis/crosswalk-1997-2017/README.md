# Zone crosswalks for 1997, 2007 and 2017

This folder tests whether Metrô's zone correspondences are good enough to
compare the 1997, 2007 and 2017 surveys.

- **2007–2017:** the official table works for the region and for most zones.
  Boundaries that moved outside it affect 0.1% of residents and 0.4% of trips.
  `build/crosswalk.R` builds `data/crosswalk_2007_2017.csv.gz` from it.
- **1997–2007:** the official table misplaces 1.6% of residents and 1.8% of
  trips, and 61 of the 389 zones of 1997 are off by more than 5% in residents.
  The two years are compared on 287 areas instead, which join zones that
  exchanged 5% or more of their residents, trips or jobs. 165 of the 389 zones
  lose their own detail. `build/harmonized_areas.R` builds
  `data/harmonized_areas_1997_2007.csv.gz`.

These numbers treat overlaps under 1% of both zones as drawing noise. The
section on sensitivity shows how they change with that assumption.

## What the tables leave out

Metrô's tables cover every zone and give each newer zone one parent, so zones
only split. In 1997–2007, 59 zones split and there are 460 pairs. In 2007–2017,
48 zones split and there are 517 pairs. The maps show other changes: strips of
land pass from one zone to a neighbour and no table records them.

The 2007 and 2017 records have coordinates. The table below compares the zone
that holds each record on the older map with the zone the official table gives.
Records outside either map, or outside the zone they are coded to, cannot be
confirmed and do not count as moved. Jobs include the second job, as in Metrô's
totals.

| Pair | Measure | Moved | Zones off by more than 5% | More than 10% | More than 25% |
|---|---|---|---|---|---|
| 1997–2007 (389 zones) | Residents | 1.6% | 61 | 35 | 16 |
| | Trips | 1.8% | 84 | 43 | 17 |
| | Jobs | 2.1% | 95 | 48 | 16 |
| 2007–2017 (460 zones) | Residents | 0.1% | 12 | 7 | 4 |
| | Trips | 0.4% | 32 | 13 | 4 |
| | Jobs | 0.6% | 39 | 25 | 5 |

The census gives the same size for the moves of residents: 1.5% in 2000 and
1.6% in 2010 for 1997–2007, and 0.1% in 2010 for 2007–2017.
`output/zone_differences.csv` lists every zone. A 5% gap in one zone can come
from a handful of sampled households, so read the counts as orders of magnitude.

### Sensitivity

The maps were drawn separately, so thin overlaps can be real moves or drawing
noise, and the data does not tell them apart. The table shows the share moved
when overlaps below each size are ignored.

| Pair | Measure | None ignored | 0.5% | 1% | 2% | 5% |
|---|---|---|---|---|---|---|
| 1997–2007 | Residents | 2.2% | 1.8% | 1.6% | 1.2% | 0.6% |
| | Trips | 2.6% | 2.0% | 1.8% | 1.3% | 0.6% |
| | Jobs | 3.2% | 2.4% | 2.1% | 1.6% | 0.7% |
| 2007–2017 | Residents | 0.3% | 0.2% | 0.1% | 0.1% | 0.0% |
| | Trips | 1.4% | 0.8% | 0.4% | 0.2% | 0.1% |
| | Jobs | 2.1% | 1.2% | 0.6% | 0.3% | 0.1% |

For residents, 1997–2007 has over six times the moves of 2007–2017 at every
threshold. For trips and jobs in 2007–2017, the 1% figures are closer to a
lower bound.

Metrô gives the 1997–2007 correspondence in two files, and they disagree on 2007
zone 368. `CORRESP`, in the 2007 folder, puts it in zone 372, and
`corresp_zonasOD2007e1997.xls`, in the 1997 folder, puts it in 375. This
analysis uses 372. Zone 375 has more of the area, but with it the residents,
trips and jobs match the maps less well: moved trips rise from 1.8% to 1.9%
and moved residents stay at 1.6%. `output/move_sensitivity.csv` has both tests.

## Weights for the 2007 zones that split

Going from 2007 to 2017, the crosswalk splits a zone by residents in the 2010
census (`weight_pop`) or by jobs published for 2017 (`weight_jobs`). The table
compares each weight with where the 2007 sample is, in the 48 split zones. It
shows the weighted absolute percentage error (WAPE). Half of it is the share
that would have to change zones to match the sample.

| Weight | Residents | Jobs |
|---|---|---|
| Census 2010 residents | 20.2 | 27.9 |
| 2017 households | 20.2 | 27.4 |
| 2017 residents | 20.4 | 27.8 |
| 2017 jobs | 27.9 | 21.4 |
| Area | 26.0 | 26.0 |
| Equal parts | 27.5 | 28.0 |

So the census weights put about 10% of the residents of these zones in a
different zone than the sample does. Each 2007 zone has few sampled households.
If the census shares were exact and households were sampled independently, the
WAPE would still be about 12. The sample is clustered in ways the microdata does
not describe, so this benchmark cannot say how much of the 20.2 is an error of
the weights. Zone 344 has the largest gap: the census puts 45% of its residents
in zone 377 and the sample puts 22%.

From 2017 to 2007 no zone is split, so this error does not arise.

## Options for 1997–2007

Each option is applied to the 2007 records and compared with the 1997 map. This
uses only records located in the zone they are coded to, so the counts for the
official table can differ slightly from the first table.

Scoring the merges with the records that chose them flatters them. In the
held-out columns, half of the households choose the merges and the other half
score every option, averaged over 30 random halves. Half a sample is noisier, so
compare the options within a column.

| Option | Areas | Residents misplaced (net) | Areas off by more than 5%: residents | Trips | Held out: residents misplaced | Held out: areas off, residents | Trips |
|---|---|---|---|---|---|---|---|
| Official table | 389 | 1.29% | 61 | 84 | 1.31% | 62 | 78 |
| Split by 2010 census residents | 389 | 1.01% | 56 | 84 | 1.26% | 68 | 87 |
| Merge zones with moves of 10% or more | 331 | 0.45% | 18 | 24 | 0.63% | 24 | 29 |
| Merge zones with moves of 5% or more | 287 | 0.21% | 2 | 1 | 0.37% | 15 | 16 |
| Merge zones with moves of 2% or more | 234 | 0.01% | 0 | 0 | 0.23% | 8 | 9 |
| Municipalities | 39 | 0.20% | 1 | 1 | 0.19% | 2 | 1 |

Census shares barely change the result. Merging improves it, at the cost of
detail: at 5%, 165 of the 389 zones join 63 larger areas, and residents
misplaced fall from 1.31% to 0.37% on held-out households. Some merged areas
stay off by more than 5%. `output/merged_areas_1997_2007.csv` has the area of
each zone under the three thresholds.

### The 5% merge

The 5% merge is the one in `data/harmonized_areas_1997_2007.csv.gz`. Its costs
and limits are listed below.

- 165 of the 389 zones of 1997 join 63 areas, with 2 to 12 zones each. Those
  areas hold 49% of the 2007 residents. The other 224 zones keep their detail.
- Each merged area is contiguous. Eight of them cross a municipal border, so the
  areas do not add up to municipalities.
- **The method cannot be tested on the 1997 data.** The 1997 records have no
  coordinates, so nothing shows where they are on the 2007 map. Every test here
  uses other data: the 2007 records and the census tracts of 2000 and 2010.

The census tracts played no part in choosing the merges, so they give the best
measure of the error that remains.

| Source | Zones or areas | Net error | Residents in another area | Off by more than 5% | More than 10% | More than 25% |
|---|---|---|---|---|---|---|
| Census 2000, official table | 389 | 1.28% | 1.52% | 65 | 36 | 21 |
| Census 2000, merged areas | 287 | 0.47% | 0.53% | 20 | 9 | 5 |
| Census 2010, official table | 389 | 1.25% | 1.55% | 68 | 38 | 18 |
| Census 2010, merged areas | 287 | 0.50% | 0.56% | 23 | 13 | 3 |

The net error is the share of residents that would have to change areas to
correct the totals. Moves in opposite directions cancel in it and still count in
the next column. After the merge, 20 to 23 of the 287 areas are off by more than
5%. Counting every overlap, however thin, gives a net error of 0.6%, 0.8% of
residents in another area, and 24 to 27 areas.

The test has limits of its own. Each tract counts at a single point, so a tract
cut by a boundary goes entirely to one side. Both censuses count only residents
of permanent private homes, and the 2000 map leaves out the rural tracts that
`geobr` serves separately, with about 87,000 residents of the region.

In the 2000 census the largest gap is between
Pinheirinho (332) and Miguel Badra (335), with about 10,800 residents. The 2007
sample puts that move below the 5% cutoff. The error for trips and jobs has no
such test. On held-out households it is 0.39% for trips and 0.48% for jobs.
`output/area_differences_1997_2007.csv` lists the areas with a gap.

## Running

```sh
Rscript analysis/crosswalk-1997-2017/run.R
```

This takes about a minute and then checks the outputs against this page. It
needs the raw files under `DATA_ROOT/odsp/raw/` (see `build/raw_dir.R`) and, on
the first run, an internet connection for the census tracts (`geobr` and
`censobr`). The `.rds` files in `output/` hold record-level data and stay out of
git.
