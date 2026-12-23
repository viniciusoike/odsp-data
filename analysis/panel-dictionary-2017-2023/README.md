# Data dictionary for the 2017–2023 São Paulo OD panel

This dictionary defines common age, income, mode, and trip-purpose variables for a panel on **2017 OD zone boundaries**. The panel compares zone estimates from two independently sampled survey waves. The dictionary preserves the original unit of each measure and records when a common definition requires a recode or a change of price base.

| File | Contents |
|---|---|
| [variables.csv](variables.csv) | Variable names, wave-specific inputs, record grain, transformation, population covered, expansion weight, denominator, missing-value rule, and comparability status. |
| [categories.csv](categories.csv) | Stable category keys, English and Portuguese labels, raw codes by wave, interval bounds, and links from detailed to broad categories. |
| [income-prices.csv](income-prices.csv) | Source and target price months, official index levels, and conversion factors. |
| [validate.R](validate.R) | Checks the dictionary structure and applies the recodes to both Metrô microdata releases. |

## Panel keys, weights, and coverage

- Store the survey label as `wave` (2017 or 2023) and the common geographic key as `code_zone_2017`. In 2017, retain the source zone ID. In 2023, use the 2023-to-2017 rows of [the zone crosswalk](../../data/crosswalk_2017_2023.csv.gz) to map residence `zona` and both trip endpoints `zona_o` and `zona_d`. Each 2023 zone has one 2017 parent. Apply this lookup before grouping or calculating shares. Keep the original zone IDs for traceability.
- Use `(wave, id_pess)` for unique people and `(wave, id_fam)` for unique families. Confirm that the geography, weight, and relevant source values are constant within the key before collapsing repeated trip rows. The released SPSS files capitalize some 2023 weight fields (`Fe_fam` and `Fe_via`). The definitions below use lower-case names after import.
- Sum `fe_pess` for resident estimates and `fe_fam` for family estimates. A person belongs to their own family's income band. A person-weighted income distribution therefore measures residents by family income. A family-weighted distribution measures families. Retain the unit in the output.
- Use one row per positive-weight trip for trip estimates. An internal trip has valid origin and destination codes in the wave's OD system (1–517 or 1–527). Sum `fe_via` for that universe, including trips within the same zone. Store the `trip_axis` as `residence`, `origin` or `destination` for zone totals. Use both endpoint keys for an OD matrix. Metrô's Tables 21 and 23 count by destination.
- A long-form zone estimate is keyed by `wave`, `code_zone_2017`, measure, and category. Include the trip axis in keys for trip-zone estimates. Calculate proportions by summing the eligible numerator and denominator on the same geography, then dividing. Report the unclassified weight or its share of the eligible universe before category filtering, so readers can see how much weight was excluded from the classified denominator.
- Preserve the resident coverage status as `all_observed`, `partly_observed`, or `all_missing`. Determine coverage from source zone records and the survey coverage flags before recoding, including when a source table encodes an unsurveyed area as zero. Treat an all-missing area as unavailable. Label an aggregate of observed children in a partly observed parent as partial. A valid category can have zero count on observed support. A proportion with zero or unavailable denominator is missing. Trip estimates by origin or destination have their own coverage and internal-trip filters. Trips by residence follow the resident coverage. [Coverage audit](../stress-test-2017-2023/report.qmd#coverage-on-common-geography)

## Age

`age_band` uses the 11 common bands from Table 2. Both ends are inclusive for bounded integer ages. An empty upper bound means the last group is open-ended. `age_group` rolls them up to 0–14, 15–59, and 60+. The released 2017 microdata contain no age-zero records, so the dictionary keeps the common 0–3 band for the youngest group. Recalculate age shares from counts and person weights on the target geography. The shipped 2017 age shares use a different denominator.

## Income

`family_income_nominal` retains the original monthly family income in `renda_fa`. `family_income_real_oct2023` applies the national IPCA index ratio to the published source price months. The 2017 multiplier is 6,716.74 / 4,961.84 (about 1.35367928) from April 2018 to October 2023. The factor for the 2023 wave is 1. Use the raw SPSS income amounts for this conversion. The package's curated 2017 aggregate income amounts already use a January 2021 price base. [IBGE series and index values](https://apisidra.ibge.gov.br/values/t/1737/n1/all/v/2266/p/201804,202310)

`family_income_band` uses the 2023 Table 5 cutoffs as fixed real thresholds for both waves. The five bands in October 2023 reais are **[0, 2,640]**, **(2,640, 5,280]**, **(5,280, 10,560]**, **(10,560, 15,840]**, and **(15,840, +∞)**. Assign each family or person using the unrounded converted amount. Preserve a valid zero. These thresholds describe monthly family income, without adjustment for family size. Source income imputation can still affect cross-wave comparisons after price adjustment.

The 2017 person-weighted distribution reconstructed from the released `renda_fa` matches the original Table 5 at its native thresholds. Applying the 2023 cutoffs to the revised 2023 microdata gives the same regional population total as the revised Table 5, but the largest band differs by about 10,360 expanded residents. The harmonized panel uses the explicit income rule above and should cite its own microdata-derived estimates.

## Mode

`trip_mode_group` uses the shared `TIPVG` categories **collective, individual, walking, and bicycle**. `trip_mode_detail` uses the wave-specific main mode in `MODOPRIN`. It distinguishes rail, bus, charter, school transport, car, taxi and ride-hailing, motorcycle, bicycle, walking, and a recorded other mode. Collective includes charter and school transport. Recorded other main modes fall under individual, as in the released data.

The detailed mapping places 2023 motorcycle taxi in motorcycle. The added source code shifts the codes for bicycle, walking, and other modes in 2023. Combine the two taxi categories when comparing waves. Their common group supports a taxi and ride-hailing series with both source categories represented. Walking uses Metrô's published definition of trips made entirely on foot, including work and education walks of any length and other walks over 500 metres.

Metrô expands each trip with the person weight times a factor that depends on the wave and the main mode. [trip-weight-factors.csv](output/trip-weight-factors.csv) lists the factors, taken from the ratio `fe_via / fe_pess`. They changed between waves, most of all for metropolitan buses and bicycles, so part of a change in mode comes from the weights. The panel column `estimate_person_weighted` gives the same count without the factor. The [comparison article](https://viniciusoike.github.io/odsp/articles/comparing-2017-2023.html#trip-weights-changed-for-some-modes) shows which results depend on it.

The category map describes main mode, with one category per trip. Use the wave's codes on `MODO1` through `MODO4` for an analysis of legs or any-use indicators, with those results identified separately from main-mode shares.

## Trip purpose

`trip_purpose_detail` uses the destination purpose `MOTIVO_D`, except when the destination is residence (code 8), in which case it uses the origin purpose `MOTIVO_O`. A selected code of 8 or an unrecognized code stays missing. The detailed list has ten non-home purposes, including industry, commerce, and services as separate work categories. `trip_purpose_group` groups those three under work and keeps education separate. The other category includes job search.

The rule reproduces 2017 `MOT_SRES` and 2023 `MOTIVO` for every internal positive-weight trip in the released microdata. The trip-purpose category is independent of the axis used to count the trip.

## Category format and evidence

A pipe in `codes_2017` or `codes_2023` lists alternative source codes for the same category. `lower` and `upper` store interval bounds for age and income. An empty upper bound means no upper limit. `parent_domain` and `parent` link detail to broader outcomes. The `comparability` field in the variable dictionary uses:

- `direct` for shared measures with aligned coding or bounds.
- `derived` for common measures rebuilt from weights, counts, or source fields.
- `coarsened` for a common group covering finer source categories.
- `conditional` for a common operational definition with a remaining measurement caveat.
- `source_only` for source values retained to build a comparable measure.

Metrô sources are the 2017 `OD_2017_v1.sav` and layout, the revised `Banco2023_divulgacao_190225.sav` and layout, and both waves' original Tables 2, 5, 21, and 23. The geographic assumptions, source fingerprints, and documentation limits are in the [stress-test report](../stress-test-2017-2023/report.qmd). [Metrô OD releases](https://www.metro.sp.gov.br/pesquisa-od/)

From the `odsp-data` root, run:

```sh
Rscript analysis/panel-dictionary-2017-2023/validate.R
```

Use `--metadata-only` to check the CSV contracts without the original SPSS files. The full check uses the existing `DATA_ROOT` convention. It checks category boundaries and source codes, applies the income conversion to both waves, and compares the mode and purpose recodes record by record.

## Panel files and validation

The panel is under CC BY 4.0. Cite Metrô's portal and keep its statement on edited content when you share it. [LICENSE-DATA.md](../../LICENSE-DATA.md) has the text to copy.

[Download the harmonized panel](output/panel.csv.gz). It has 108,570 rows covering both waves and all 517 common zones. A row contains one measure and category on one axis. Each trip appears once by residence of the traveller, once by origin and once by destination. Select one axis before calculating regional trip totals. Counts and weights retain their unrounded precision, and standard errors keep six significant digits. The file is comma-delimited, while the `.csv.gz` files in `data/` are tab-delimited.

| Panel column | Use |
|---|---|
| `wave`, `code_zone_2017`, `name_zone_2017` | Common zone and survey wave. Use the numeric key, since zone names can repeat. |
| `measure`, `category`, `axis` | Measure ID, dictionary category, and residence, origin, or destination axis. The measure identifies the counting unit. |
| `estimate`, `share` | Weighted category count and fraction of the eligible denominator. |
| `estimate_se`, `share_se` | Standard errors of `estimate` and `share`. Empty when the count is zero, and `share_se` also when the share is one, because the sample then shows no variation. |
| `n` | Unweighted survey records behind the estimate: people, families, or trips. Sum it across a measure's categories for the zone's sample. |
| `n_households` | Sampled households behind the estimate. One household can appear in several categories, so do not sum it. |
| `estimate_person_weighted` | Trip count with the person weight `fe_pess` in place of `fe_via`. Empty for residents and families. |
| `denominator`, `unclassified_weight` | Weight with a valid category and weight with no valid category, repeated across that measure's categories. Sum the counts rather than the repeated denominators. |
| `resident_coverage` | Resident or family support on the 2017 zone, for every measure on the residence axis. Empty for trips by origin or destination. |

Each measure is a full distribution of one domain in [categories.csv](categories.csv).

| `measure` | Domain | Unit | Weight | Axes |
|---|---|---|---|---|
| `resident_age_band` | `age_band` | People | `fe_pess` | Residence |
| `resident_age_group` | `age_group` | People | `fe_pess` | Residence |
| `resident_income_band` | `income_band` | People | `fe_pess` | Residence |
| `family_income_band` | `income_band` | Families | `fe_fam` | Residence |
| `trip_mode_detail` | `mode_detail` | Trips | `fe_via` | Residence, origin, destination |
| `trip_mode_group` | `mode_group` | Trips | `fe_via` | Residence, origin, destination |
| `trip_purpose_detail` | `purpose_detail` | Trips | `fe_via` | Residence, origin, destination |
| `trip_purpose_group` | `purpose_group` | Trips | `fe_via` | Residence, origin, destination |

### Use the panel

- **Relate trips to age or income** on the residence axis. The other two axes count trips made by residents of any zone.
- **Compare a zone between waves** on the residence axis only when `resident_coverage` is `all_observed` in both. In 2023, eight zones are `partly_observed`, and a filter on rows would keep their 2017 values. Rows by origin or destination have no coverage value, so do not filter them by it.
- **Test a change in a share** by dividing it by the combined standard error, since the waves are independent samples: `(share_2023 - share_2017) / sqrt(share_se_2017^2 + share_se_2023^2)`. An absolute value above 1.96 is significant at about 5%. Most changes in one zone are within the sampling error. Correct for multiple tests when you compare many zones.
- **Leave a change untested** when either standard error is empty. This is common in rare categories, such as bicycle trips in one zone. Use broader categories or larger areas instead.
- **Add zones** on the residence axis by summing `estimate` and taking the square root of the summed `estimate_se^2`. Households in different zones are sampled independently. By origin or destination, one household contributes to several zones, so this shortcut does not hold.
- **Handle empty standard errors when adding zones** by the reason they are empty. A zone with an `estimate` of zero adds zero to the variance. A zone with an empty `estimate` was not observed, so the sum does not cover the whole area. Report the total as partial when any zone is not `all_observed`.
- **Join boundaries** by matching `code_zone_2017` to `code_zone` in `odsp::read_od_zones(2017)`, which also has the district and municipality codes.

### Standard errors

The standard errors use the survey zones as strata and the households as clusters, without a finite population correction. This is the design of `odsp::od_survey_design()`, and the values match it. They take the expansion weights and the trip factors as fixed. Metrô also stratified both samples by household income, but the microdata does not identify those strata. For other statistics, such as trips per resident, build the design from the microdata.

The build compares the panel with unrounded published values after putting zone-level benchmarks on the same 2017 geography. It uses Table 1 for resident and family totals, Table 2 for age, Table 5 for resident income, Tables 21 and 23 for destination-side mode and purpose, and Table 30 for both trip margins. Metrô publishes no trips by zone of residence. The build checks their regional totals by mode and purpose against Tables 21 and 23, and checks that every trip category has the same regional total on the three axes. Counts pass within 0.0001 weighted units. The 2017 Table 5 comparison reclassifies **nominal** microdata at the original cutoffs as a separate control. Family income bands have no published family-count cross-tab in Table 5, so the build checks their total against the published number of families.

| Matched regional total | 2017 | 2023 |
|---|---:|---:|
| Residents | 20,821,671 | 21,236,852 |
| Families | 6,983,561 | 7,873,144 |
| Internal trips | 42,006,660 | 35,661,062 |

Of 52,876 comparisons, 51,743 matched and 1,100 concern unobserved resident or family cells. The other 33 are the documented 2023 income-band differences. They include five regional bands and 28 zone-band comparisons across 14 zones. The largest difference is about 10,360 weighted residents at the regional level and 3,568 in a zone. The differences offset at the regional population total. No other comparison failed.

The build keeps 25 common zones unavailable for resident and family estimates in each wave. In 2023, another eight common zones carry partial resident coverage. For trips, an entirely blank set of mode or purpose cells is treated as zero only when the same native destination has a published zero in Table 30. The detailed ledger records where that rule was applied.

- [Validation summary](output/validation-summary.csv)
- [Cell-level reconciliation](output/validation-details.csv.gz)
- [Input and code fingerprints](output/inputs-md5.csv)

Rebuild from the repository root with the original workbooks and SPSS releases available through `DATA_ROOT`.

```sh
Rscript analysis/panel-dictionary-2017-2023/test-panel.R
Rscript analysis/panel-dictionary-2017-2023/build-panel.R
```

The build checks unique panel keys, category count and share identities, and output read-back. It writes the aggregate files to `output/`.
