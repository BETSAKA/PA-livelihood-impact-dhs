# Assignment A final upstream validation

`Rscript --vanilla utils/jde_run_upstream.R final` (background task, log mirrored to `documentation/jde_revision/private_A/final_upstream.log`) completed on 4 December 2026 by reaching the end of the runner; the runner's final statement is the standalone validator `utils/jde_validate_upstream.R`, whose status lines are the run's exit summary.

Regenerated in dependency order: seven `data/derived/hh_<year>_rural_simpler.rds` (wealth alternatives, interview metadata, full-cluster dispersion), `data/derived/wealth_dispersion_clusters.rds`, seven primary `hr_<year>_final.rds` plus consolidated, seven 5 km `hr_<year>_final_5km.rds` plus consolidated, six available 15 km `hr_<year>_final_15km.rds` plus consolidated (2018 absent), and `data/derived/radius_upstream_status.csv`.

## Validator outcome

- PASS: completion, primary invariance, controls/classification and corrected-cache checks. All waves keep full rural interviewed rows; 2018 shows 14,421 raw MICS records reduced to 12,889 completed (1,532 removed, matching the completion checkpoint); `primary_unchanged` and `existing_controls_classification_unchanged` are TRUE in every wave.
- PASS: generated outcomes, full-cluster dispersion, dates, controls and existing classifications. Every wave: unique wave/EA/household keys, all interviews completed, one-to-one score joins within 1e-12, PAP centile = reconstructed (1997/2008/2011/2013) or published (2016/2018/2021), dispersion SDs recomputed exactly with valid counts and NA (never zero) for undefined SD, signed z-scores preserved, radius arms byte-equal on all household fields and `st_as_text`-equal on geometry against the pre-A baseline, required arm-specific fields present (STATUS_YR radius arms, treatment_year 10 km), and classification fields equal to the direct source CSVs including excluded records.
- BLOCKED: all-wave radius readiness — the only missing current input is the 15 km classification for wave 2018 (see `data/derived/radius_upstream_status.csv` and `assignment_A_dependencies.md`). This is the known upstream gap; the old 555-row `data/covars_available/hr_2018_final_15km.rds` was not substituted.

Rural counts (households/clusters): 1997 5,124/160; 2008 13,364/445; 2011 6,025/199; 2013 6,375/204; 2016 9,295/295; 2018 12,889/555; 2021 15,364/486. Index B is missing only in 1997 (as designed); interview dates present for all households. Timing audit under the frozen wave-level design: 276 households, 9 EAs, 5 PA catchments, interviewed 18–196 days after their individually attributable 2 December 2008 temporary orders — all retained, no restriction applied. Full tables: `private_A/final_outcomes_metadata.csv`, `final_radius_validation.csv`, `timing_retention.csv`, `final_validation.csv`, `sessionInfo.txt`.

## Warnings

Recurring bind_rows value-label conflicts on `hv015`, `hv219`, `hv220`, `hv025` (labels taken from the first input) are label-only; values are preserved and verified by the invariance checks. The 15 km/2018 BLOCKER warning is the expected reported gap. No other unexpected warnings in the final log.

## Provenance

`Rscript --vanilla utils/jde_record_upstream_provenance.R` wrote `private_A/artifact_manifest.csv`: 72 artifact identities (sources, restricted raw inputs, unchanged caches, generated outputs); the single expected missing output is `data/derived/hr_2018_final_15km.rds`.

Optional `capture_historical_warnings.R` was not rerun at finalization because it would re-execute the historical generator; the corrected historical export was already cross-validated at the completion stage.

## Blocker carried to Assignment B

The current 15 km classification lacks 2018 although spatial covariates cover that wave. Resolving it (regenerating the classification from current production inputs) is an entry condition for Assignment B's radius harmonization; until then the 15 km arm has six waves and `hr_consolidated_15km_1997_2008_2011_2013_2016_2021.rds` is its complete consolidated output. Regenerated household inputs make downstream matching caches stale; B must apply its cache/rematching requirements before estimating anything.
