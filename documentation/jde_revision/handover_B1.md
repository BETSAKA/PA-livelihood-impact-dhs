# Assignment B1 handover: resolution of the missing 15 km / 2018 dependency

Scope executed (only): the upstream dependency resolution required at the beginning of Assignment B — regenerate the missing 2018 treatment classification at 15 km, complete the corresponding household consolidation, update the radius availability manifest, rerun the relevant upstream validation, and prepare the Index B missingness correction of `validation_A_final.md`. Assignment A was not audited or rerun. No genetic matching was rerun, no treatment effects were estimated, no paper files were touched, and no legal chronology, treatment definition, survey-wave timing or geographical-eligibility convention was modified.

## Commits (branch `jde-submission-revision`, base `bafd7f1`)

- `246de8e` fix: include MICS 2018 in the 15 km treatment classification (chapter 10 `classification-15km` chunk; module comment).
- `ce7034c` feat: 15 km-only regeneration path for the 2018 household consolidation (optional `radii` argument in `utils/jde_consolidate_radii.R`; new `utils/jde_regenerate_15km_2018.R`).
- Working tree clean at handover except the pending `validation_A_final.md` Index B correction (see unresolved items).

## Root cause

`10-sensitivity-checks.qmd`, chunk `classification-15km`, called `tc_classify_buffer(buffer_dist = 15000, gps_list = ...)` with only six waves — the `"2018" = gps_2018` entry was omitted, unlike the 5 km chunk. The classification module (`utils/treatment_classification_robustness.R`) is wave-agnostic: same PA universe, same legal chronology (`pa_treatment_dates_provenance.csv`), same June-1 reference-date convention, same T1–T10 invariants for every wave. The 2018 spatial covariates at 15 km already covered the wave. The fix restores the omitted wave in the production chunk; the obsolete 555-row `data/covars_available/hr_2018_final_15km.rds` was not used.

## Implementation

1. `10-sensitivity-checks.qmd` (line ~2059): added `"2018" = gps_2018` to the 15 km `gps_list`, making a future chapter re-render reproduce the seven-wave classification.
2. `utils/jde_regenerate_15km_2018.R` (new, tracked): standalone runner, `Rscript --vanilla`, no interactive session, ≤2 workers. Stage `classification`: loads the seven GPS files with the chapter's verbatim recipe, runs `tc_prepare()` + `tc_classify_buffer(15000, ...)` (T1–T10 invariants enforced), asserts the six previously available waves are identical to the existing CSV at the parsed-CSV level, then overwrites `data/derived/cluster_treatment_classification_staggered_15km.csv`. Stage `consolidation`: extracts `build_year` verbatim from its chapter 04 definition (including the chunk-local `vars_to_nest`/`vintage_override` constants), calls the existing `consolidate_radius_inputs()` with `radii = "15"` and `allow_incomplete = FALSE` (strict completeness), and md5-checks the pre-existing 15 km wave files afterwards.
3. `utils/jde_consolidate_radii.R`: optional `radii` argument (default = all arms, behavior unchanged) plus a partial-rerun merge of `data/derived/radius_upstream_status.csv` so a 15 km-only run does not clobber the 5 km rows.
4. The stale six-wave consolidated file was not deleted (deletion was blocked); it was renamed to `data/derived/hr_consolidated_15km_1997_2008_2011_2013_2016_2021.rds.superseded_by_7wave` so it cannot be mistaken for the current output. It can be removed once B's matching work confirms the new consolidated set.

## Generated inputs (all gitignored, under `data/derived/`)

- `cluster_treatment_classification_staggered_15km.csv`: 3,175 rows, seven waves. 2018: 774 clusters (53 Treatment, 361 Control, 360 Excluded); the six pre-existing waves are unchanged.
- `hr_2018_final_15km.rds`: 12,889 completed MICS households, 555 clusters (wave-level counts match the completion checkpoint).
- `hr_consolidated_15km_1997_2008_2011_2013_2016_2018_2021.rds`: the complete seven-wave 15 km consolidated set.
- `hr_<year>_final_15km.rds` for 1997–2021 (ex-2018) were rebuilt by the utility and proved **byte-identical** (md5) before/after, twice.
- `radius_upstream_status.csv`: 14/14 rows TRUE (5 km and 15 km); with the primary arm this makes all 21 radius-wave combinations available.

## Validation results

- Classification: T1–T10 invariants passed for all seven waves (module-internal check at 15 km).
- Pre-overwrite invariance: six previously available waves identical (field-level `all.equal`, all nine columns) to the prior CSV.
- Consolidation determinism: two independent runs produced byte-identical `hr_*_final_15km.rds` for all seven waves (7/7 on the rerun).
- Standalone validator `Rscript --vanilla utils/jde_validate_upstream.R` (log `private_B/final_validation_B1.log`): `PASS: generated outcomes, full-cluster dispersion, dates, controls and existing classifications` and `PASS: seven waves in all radius arms`; `private_A/final_radius_validation.csv` now has 21 available radius-wave rows. Timing-retention checks unchanged (276 households / 9 EAs / 5 PA catchments / 18–196 days). Per-wave missingness unchanged (Index A: 13/89/0/0/0/10/0; Index B: 5,124/140/0/0/0/16/0).
- Warnings: the 13 consolidation warnings (captured inline in `private_B/consolidation_15km_2018_warn.log`) are all the known label-only `bind_rows` value-label conflicts on `hv015`, `hv219`, `hv220`, `hv025` (labels taken from the first input; values preserved and verified by the validator), plus the routine dplyr-build notice. One earlier consolidation attempt failed before writing anything (extraction bug, fixed and documented in `agent_progress/assignment_B1.md`).

## Index B statement in `validation_A_final.md` (author decision: left unchanged)

The sentence "Index B is missing only in 1997 (as designed)" is inaccurate. Per the existing diagnostics (`data/derived/wealth_indices/integration_missingness.csv`, `WI03_pooled_exclusions.csv`, `WI03_pooled_missing_by_variable.csv`), Index B is absent in 1997 by design and additionally missing for 140 of 13,364 households in 2008 and 16 of 12,889 in 2018 (WI_03 pooled-PCA exclusions for missing asset variables, never zero-filled); Index A is missing on the same basis for 13 (1997), 89 (2008) and 10 (2018) households. No wealth reconstruction is needed. On 5 December 2026 the author reviewed the prepared correction and decided to leave `validation_A_final.md` unchanged; the accurate missingness statement is therefore documented here and in `agent_progress/assignment_B1.md` only.

## Remaining dependencies for Assignment B (unchanged, per protocol)

1. Regenerated household inputs make downstream matching caches stale; B must apply its cache/rematching requirements before estimating anything (clean 10 km 2018 reference: 10,568 eligible, 996 treated, 1,992 matched, zero incomplete interviews — to be confirmed against the finalized inputs).
2. The chapter 10 rendered tables/figures derived from the classification are stale until the next full render (Assignment D); only the classification chunk and CSV are current.
3. `private_A/artifact_manifest.csv` still reflects A's end state (it lists `hr_2018_final_15km.rds` as the single missing artifact); it was deliberately not overwritten so A's provenance record stays intact. B1's logs are under `documentation/jde_revision/private_B/`.

No restricted data, household microdata, identifiers or private diagnostics were committed. Full command logs: `documentation/jde_revision/private_B/` (classification, consolidation ×2, validator).
