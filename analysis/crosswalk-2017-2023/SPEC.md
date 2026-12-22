# odsp 2017↔2023 zone crosswalk: design spec

Status: draft for approval. No build code exists yet.

## Recommendation

**2023→2017: plain aggregation, weight 1.** Every 2023 zone nests in exactly one 2017 zone. Metrô's official sheet (`Corresp2017_2023_190225.xlsx`, sheet "Correspondência") lists 527 (2017, 2023) pairs. These match the 527 non-sliver pieces of the polygon overlay pair for pair [verified, analysis/crosswalk-2017-2023/R/01_zones.R]. Area, point and census weights all reduce to this matrix, so the method choice does not matter here [verified].

**2017→2023: weight 1 for the 509 one-to-one zones (298 unchanged, 211 renumbered).** Only the 8 split parents (18 children) need estimated weights, and they get two columns [verified for the zone counts; the weight choice is a judgment].
- `weight_pop` is the child's share of the parent's 2022 census population (`V0001`, tracts assigned by point on surface). Use it for resident-based variables (hh, pop, income totals).
- `weight_jobs` is the child's share of the parent's jobs in `read_od_table(2023)`. Use it for workplace-based variables.

**What the verification changed.** The comparison recommended M3, which uses the 2023 table's household shares and in practice sends everything to the main child. Its main argument was that POD 2023 also puts the whole parent's population in the main child, so M3 would be like-for-like. The adversarial check refuted that argument [verified, analysis/crosswalk-2017-2023/R/07_verify.R]. It holds for 5 parents (299, 414, 415, 416, 475). In 390, 413 and 453, the 2023 main-child population matches the census of the main child alone. M3's point-truth advantage shows only that the 2017 sample fell in the main child: 349 of 350 sampled households sit in it. It does not show where residents live, and the census puts 3–34% of each parent's residents in the other children [verified]. M3 also writes 0 jobs into all 10 non-main children, while 2023 publishes jobs in 6 of them [verified].

**Evidence on the 18 split children.** WAPE is in %. Truth is 2017 microdata points in 2023 polygons, so it reflects where the sample fell [verified, analysis/crosswalk-2017-2023/output/metrics.csv].

| Method | hh | jobs | jobs, cross-fit | hh vs census truth |
|---|---|---|---|---|
| M1b area | 119.2 | 110.3 | 109.8 | 88.2 |
| M3 2023 hh table (all to main child) | 1.0 | 5.9 | 6.2 | 32.7 |
| M4 census 2022 pop (`weight_pop`) | 31.7 | 24.1 | 25.1 | 0 (by construction) |
| M5b 2023 jobs table (`weight_jobs`) | 5.2 | 6.3 | 7.5 | n/a |

Point truth cannot tell M3 from M4 for residents, because no 2017 household was sampled in 9 of the 10 non-main children. The bootstrap has zero variance there [verified]. The like-for-like check below divides the 2023 main-child population by the 2017 parent population carried into the main child under each rule. Total population grew 2.0% over the period [verified, analysis/crosswalk-2017-2023/R/07_verify.R].

| 2017 parent | 299 | 390 | 413 | 414 | 415 | 416 | 453 | 475 |
|---|---|---|---|---|---|---|---|---|
| census share of main child | 0.81 | 0.64 | 0.88 | 0.97 | 0.88 | 0.95 | 0.66 | 0.80 |
| growth under M3 | +40% | −20% | +1% | −4% | −7% | +12% | −33% | −7% |
| growth under M4 | +73% | +25% | +14% | −1% | +6% | +17% | +2% | +15% |

Neither rule gives plausible growth in every parent, and zone noise from 30–65 sampled households is large [inferred]. M4 is still the only independent evidence on where residents live, and it is the right rule for non-POD data. For jobs, M4 sends 2,146 of zone 453's 6,289 jobs to child 461, where 2023 publishes 378. `weight_jobs` sends 511 [verified]. That gap is why jobs get their own column.

## Alternatives considered

- **Area weights (M1a/M1b).** WAPE is 110–119% on every variable, and all 18 children exceed 10% error. Most of each split parent is rural land. Keeping slivers (M1a) also leaks values into zones whose truth is 0 [verified].
- **M3, everything to the main child.** Its like-for-like argument fails in 3 of 8 parents (453 shows a spurious −33%). It also zeroes jobs in children where 2023 publishes them [verified]. Users can still reproduce it by collapsing split children (see open question 1).
- **M2, 2017 household points.** It is scored on its own sample and does not beat M3 out of sample. Its one non-trivial weight rests on one household [verified]. It would also tie the build to the microdata.
- **M5a, 2017 job points.** It has 16–74 points per parent and no measurable gain over table shares out of sample [verified].
- **M6a–c, shrinkage and fallback hybrids.** They import area bias (M6a), are unstable (M6b, with a jobs interval of 0.1–34.5%), or fit neither use case (M6c) [verified].
- **Per-parent "mirror POD 2023" rule.** All-to-main in 299/414/415/416/475 and census shares in 390/413/453. It is fitted to 8 points, 413 is close to ambiguous (ratio 0.87 against a census main share of 0.88), and it changes if Metrô revises the 2023 expansion [inferred]. See open question 1.

## Product scope

Ship the crosswalk only. Harmonized tables add nothing for additive totals outside the 18 children. Inside them, they differ from a crosswalk only through the same sample-placement issue [verified]. The crosswalk already covers non-additive POD statistics in the exact direction. Users can recode 2023 microdata `zona` to 2017 zones through the 2023→2017 rows and then run `od_survey_design()`, which gives means, medians, OD matrices and design-based SEs [inferred; not built or tested]. The 2017→2023 direction for microdata would need per-record coordinates inside the split parents, which is out of scope.

## Table schema

The asset `crosswalk_2017_2023.csv.gz` has 1,054 rows, 527 per direction.

| column | type | content |
|---|---|---|
| `year_from`, `year_to` | integer | 2017/2023 or 2023/2017 |
| `code_zone_from`, `code_zone_to` | double | zone codes, same type as `read_od_table()$code_zone` |
| `name_zone_from`, `name_zone_to` | character | names from `read_od_zones(2017)` and `read_od_zones(2023)`; the official sheet misspells two 2023 names ("Cohab Jova Real", "Lageado") |
| `relation` | character | `"unchanged"`, `"renumbered"` or `"split"` (a pair involving one of the 8 split parents) |
| `weight_pop` | double | in [0, 1] |
| `weight_jobs` | double | in [0, 1] |

The table must satisfy the following invariants.
- There are no NA values, and each (`year_from`, `code_zone_from`, `code_zone_to`) is unique.
- Both weights sum to 1 within each (`year_from`, `code_zone_from`).
- In 2023→2017, each 2023 zone appears exactly once and both weights are 1.
- In 2017→2023, there are 517 source zones and 527 target zones, each target has one source, and weights other than 1 occur only where `relation == "split"`.
- The 2017→2023 pairs equal the official sheet, and the 2023→2017 pairs are the same pairs swapped.
- Per direction, the relation counts are 298 unchanged, 211 renumbered and 18 split.

## odsp API

```r
read_od_crosswalk(from = 2017, to = 2023, refresh = FALSE)
```

- The function validates `from` and `to` with `check_od_year()` (R/read_od.R:21) and aborts when `from == to`.
- It fetches the asset with `od_cache_fetch("crosswalk_2017_2023.csv.gz", 2023)` and returns the requested direction as a tibble with the schema above. The asset lives in the `data-2023` release because 2023 introduced the change. It is registered as `od_assets(2023)$crosswalk` (R/read_cached_tables.R:10) and gets an md5 entry under `2023` in `od_data_manifest()` (R/cache.R:107).
- The help page states which weight fits which variable. It explains that means (such as `income_avg`) need numerator and denominator crosswalked separately. It also gives the per-parent 2023 coverage note for 299/414/415/416/475 versus 390/413/453.

```r
xw <- read_od_crosswalk(from = 2017, to = 2023)
read_od_table(2017) |>
  dplyr::select(code_zone, hh, pop, jobs) |>
  dplyr::inner_join(xw, by = c(code_zone = "code_zone_from")) |>
  dplyr::summarise(
    hh = sum(hh * weight_pop),
    pop = sum(pop * weight_pop),
    jobs = sum(jobs * weight_jobs),
    .by = code_zone_to
  )
```

For 2023→2017, users should sum with `na.rm = TRUE` only when they accept treating unsampled 2023 zones (NA) as 0 [verified that 35 2023 zones are NA].

## Build steps in odsp-data

1. Add `build/crosswalk.R`, a plain script next to `build/run.R`. It reads the "Correspondência" sheet from `odsp_raw_dir("2023", "rev_190225", "Corresp2017_2023_190225.xlsx")` (data from row 7; column 1 is the 2017 code, column 2 the 2023 code, column 3 the 2023 name) [verified layout].
2. Take 2017 names from `odsp::read_od_zones(2017)`, build the 2017→2023 rows and set `relation` from the counts of children per parent and from code equality.
3. Compute `weight_pop` for the 18 split rows with `geobr::read_census_tract(2022, "SP", simplified = TRUE)` and `censobr::read_tracts(2022, "Basico")` (`V0001`), using point on surface in EPSG:31983 against `odsp::read_od_zones(2023)` [verified method in analysis/crosswalk-2017-2023/R/03_census.R]. Compute `weight_jobs` from `odsp::read_od_table(2023)$jobs`, treating NA as 0. The build does not use the microdata.
4. Mirror the 2017→2023 rows into 2023→2017 with weights 1, assert every invariant with `stopifnot()`, and write `data/crosswalk_2017_2023.csv.gz`.
5. Add the file under `2023` in `build/manifest.R`, upload it to the `data-2023` release and paste the md5 into `od_data_manifest()`.

## Validation and tests

The odsp-data side adds `build/tests/test-crosswalk.R`, which checks the following.
- Every schema invariant holds.
- The pair set equals the non-sliver pieces of the `read_od_zones(2017)` × `read_od_zones(2023)` overlay, a slow test skipped without the zones.
- The 18 split weights equal the values in analysis/crosswalk-2017-2023/output/split_shares.csv (`census_pop`, `tab23_jobs`) to 1e-6.
- Totals are preserved: crosswalked `hh`, `pop` and `jobs` sum to the source totals in both directions.

The odsp side adds network-free tests that use a fixture crosswalk in `tests/testthat/helper-data.R`.
- The reader returns the schema, and `from`/`to` select the direction.
- An invalid year and `from == to` abort.
- A corrupted download fails its integrity check.
- The real artifact passes the manifest, gated on `ODSP_DATA_DIR` like tests/testthat/test-year-2023.R:196.

As a one-off manual check before release, rerun analysis/crosswalk-2017-2023/R/07_verify.R against the built table [not yet done].

## Open questions for the user

1. **Should the 2017→2023 resident weight be census shares, or should it mirror POD 2023?** Recommended: census shares (`weight_pop`), with the 2023 coverage note in the docs. Mirroring POD 2023 matches published 2023 main-child figures in all 8 parents, but it is fitted to 8 points and changes if Metrô re-expands.
2. **Should `weight_jobs` ship, or should one weight column serve everything?** Recommended: ship it. Census population is a poor proxy for jobs in 453 (2,146 vs 378 published).
3. **Should the table flag 390/413/453, where 2023 seems to omit the residents of the non-main children?** Recommended: document it on the help page and add no column. The undercount pattern is inferred from census ratios and is not stated by Metrô [inferred].
4. **Should odsp ship a helper such as `od_crosswalk_apply()` that also handles means?** Recommended: no for now, since the join-and-summarise above is five lines. Add one if users get means wrong.
5. **Should census tracts be simplified or full-resolution?** Recommended: simplified. Full resolution is 1.2 GB, and only 18 weights depend on it. About 2% of population sits in tracts that straddle zone boundaries [verified].
