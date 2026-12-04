# Assignment A upstream dependencies and outputs

All paths are project-relative. Household inputs/outputs, identifiers, full diagnostic logs and local baseline snapshots remain ignored. No matching/estimation or paper outputs are regenerated here.

## Sources and execution

- `03-wealth-index-simplified.qmd`: raw household HR and 1997 WI files, MICS hh.sav, existing national scores and weights; corrected historical/WI_03 generator described in wealth_generation_A.md; metadata-only helper extracted from timing audit (no candidate assignment functions).
- `04-variable-consolidation.qmd`: the seven chapter 03 household files plus HR household-head characteristics; `data/derived/spatial_covars_spei_staggered.rds`; `data/derived/cluster_treatment_classification_staggered.csv`.
- 5 km: same household construction with `data/derived_robustness/spatial_covars_spei_staggered_5km.rds` and `data/derived/cluster_treatment_classification_staggered_5km.csv`.
- 15 km: same household construction with `data/derived/spatial_covars_spei_staggered_15km.rds` and `data/derived/cluster_treatment_classification_staggered_15km.csv`.

Only first four upstream chunks of 04 are authorized in A. The later observation-report chunk reads matching caches and writes paper outputs and is excluded. No chapter 10 execution is needed; its matching/specification integration belongs to B.

The 15 km classification currently lacks 2018 although spatial covariates cover it. An old 2018 household cache under data/covars_available has only 555 rows and lacks current treatment timing; common-wave classifications disagree with current production. It cannot fill the gap. The generator reports missing radius-wave inputs explicitly, updates supported waves, and records the blocker in `data/derived/radius_upstream_status.csv`. No 2018/15 km household output is manufactured, and all-seven-wave readiness is not claimed.

## Output map

- `data/derived/wealth_indices/household_scores_historical_corrected.csv`: corrected historical scores from restricted raw inputs; no obsolete BEFORE scores.
- Same directory: `WI03_household_scores_export.csv`, `pooled_indices_scores.csv`, `pooled_index_coefficients.csv`, `WI03_pooled_exclusions.csv`, `WI03_pooled_missing_by_variable.csv`, `WI03_pca_assertions.csv`; validator additionally writes `integration_missingness.csv`.
- `data/derived/hh_<year>_rural_simpler.rds`, years 1997, 2008, 2011, 2013, 2016, 2018, 2021: primary/reconstructed/pooled wealth, original weights, completion and actual-date metadata, full-cluster dispersion and valid/missing counts.
- `data/derived/wealth_dispersion_clusters.rds`: unique DHSYEAR/hv001 rows over the full interviewed rural populations, before geographical/treatment restrictions and matching. Principal `wealth_sd_cluster`; complementary `wealth_index_A_sd_cluster`; signed household z-score preserved separately.
- `data/derived/hr_<year>_final.rds`, all seven years; `hr_consolidated_1997_2008_2011_2013_2016_2018_2021.rds`.
- `data/derived/hr_<year>_final_5km.rds`, all seven years; `hr_consolidated_5km_1997_2008_2011_2013_2016_2018_2021.rds`.
- `data/derived/hr_<year>_final_15km.rds`, six years excluding 2018; `hr_consolidated_15km_1997_2008_2011_2013_2016_2021.rds`.
- `data/derived/radius_upstream_status.csv`: explicit availability by radius/wave, including the 2018/15 km blocker.

Existing legal classifications, spatial/covariate/SPEI caches, matching artifacts and paper files remain unchanged. The regenerated household inputs make matching caches downstream stale; B must apply its cache/clean rematching requirements before estimating anything.

## Entry condition for Assignment B

The missing current 15 km classification for wave 2018 is the first dependency to resolve at the beginning of Assignment B (radius harmonization). Until it is regenerated from current production inputs, the 15 km arm has six waves only and no all-wave 15 km matching may start; the recorded blocker is `data/derived/radius_upstream_status.csv`.

## Validated source identities

SHA-256 of local source files used for extraction:

| Source under documentation/wealth-index-complex | SHA-256 |
|---|---|
| 03-wealth-index-corrected.R | B7E8F49B1A4EE30432576A38463245B76CFBDF344C53090AF645255C3CB0C81B |
| WI_02_pooled_indices.R | 4F9939EF06C85DB5FAD8F587BB3C4096D19A8A095B4004755D63354379B86337 |
| WI_03/WI_03_final_validation.R | C80A8A123AF3A78999216F2AE1EA9B9C8FC5723DF74DBDCCCCB6BEF213A75255 |

See wealth_generation_A.md for extracted portions and the executable replacements. The source copies in utils/wealth are versioned; the old ignored audit files are not needed to run the generation path.
