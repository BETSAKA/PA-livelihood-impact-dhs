# Handover — Assignment C3 (registered H2 reporting and corrective inequality estimation)

**Date:** 2026-12-05 · **Branch:** `jde-submission-revision` · **Base:** `668ca8b` (C2b handover) · **End:** `53e63f3`
**Scope executed (only):** C15 (registered signed within-cluster wealth z-score, regenerated on the finalized A/B inputs including the MICS correction), C16/C17 (corrective H2: within-cluster SD of production rural centiles — principal — and of pooled Index A — complementary; endpoint, placebo and seven-wave staggered static, 10 km, original matching), plus the H2 label corrections and multiple-testing exports required by the protocol. NOT executed: H3 (C18–C20), the joint registered H2/H3 BH family (C21 → C4), H1 re-estimation as a scope item, manuscript/supplementary edits, matching or wealth regeneration, any new weighting/radius/event-study grid.

## Commits

| Commit | Purpose |
|---|---|
| `9b7472d` | docs: C15–C17 marked `planned_C3` in the manifest (before estimation) |
| `86a9136` | feat: H2 sections of chapter 07 rewritten (registered C15 preserved and re-labelled; new corrective C16/C17 cluster-level chunks; misleading labels corrected) |
| `2eb9ff4` | fix: cluster-constancy check scoped to the checked columns |
| `611dd7a` | fix: weighted-balance identity with relative tolerance (float cancellation on large covariates) |
| `32f75c4` | fix: carried-dispersion check compares household values to file A directly (join name collision) |
| `87bc48b` | fix: cluster frame carries canonical dispersion outcome names |
| `98a3abd` | fix: BH family restricted to the two corrective endpoint tests (placebos remain diagnostics) |
| `f0703e6` | outputs: validated C3 results + manifest statuses `executed_C3` |
| `53e63f3` | fix: restore missing closing quote in the C17 manifest row (CSV re-read check passes, 25 rows) |

## The registered H2 outcome (C15) and why it is not an inequality measure

The registered outcome is the **signed** within-cluster standardized wealth deviation, $Z_i = (W_i-\mu_g)/\sigma_g$ (production centile, mean/SD computed within the reference cluster; `03-wealth-index-simplified.qmd`, `add_zscore_from_centile`; verified signed — no absolute value anywhere in the pipeline). By construction it has **zero unweighted mean and unit variance within every reference cluster**: within-cluster centering and scaling mechanically remove all between-cluster variation. Its regression coefficient therefore identifies a weighted shift in treated households' relative position within their cluster (through within-cluster selection, weighting or adjustment); **it cannot identify a change in local wealth dispersion**. This explanation is now stated in the chapter text, the figure caption and both plot titles. The estimates were preserved, not substituted; a null was not interpreted as absence of an inequality effect, and no elite-capture claim is made from dispersion alone.

### C15 results (household level, `w_all`, EA × survey-wave clustering; from fitted objects)

| Specification | Estimate (SE) | 95% CI | p (raw) | n / clusters |
|---|---|---|---|---|
| Endpoint DID 2008–2021 (`treat_post`) | **+0.0339 (0.0171)** | [0.00014, 0.0677] | 0.049 | 5,130 / 187 |
| Placebo DID 1997–2008 (design diagnostic) | −0.0045 (0.0337) | [−0.0713, 0.0623] | 0.893 | 2,742 / 107 |
| Staggered static did2s (existing output) | +0.0165 (0.0109) | [−0.0049, 0.0380] | 0.130 | 11,214 / 437 |
| Staggered event study (existing output; exploratory) | bins in export | | | 11,214 / 437 |

- The endpoint estimate **reproduces previous production exactly** (0.034, SE 0.017): the 2008/2021 matched inputs are unchanged and the controls are the production set (`spei_wc_n_1` + head age/sex + five static 2000 covariates).
- The staggered static differs from the stale production value (0.024, SE 0.014) **only through the corrected MICS 2018 matching cache**, exactly as the H1 static did (10.310 → 9.003). Zero complete-case exclusions asserted (no NA `zscore_wealth`, no missing controls in the matched 10 km samples).
- Event-study bins (2-yr, ±10; refs −1 and never): all pre-treatment bins insignificant (largest |estimate| 0.019 at bin −3, p 0.165); post-treatment bins insignificant except bin +3 (0.0254, SE 0.0138, p 0.066). Labelled exploratory/supplementary (existing dynamic output; outside the registered BH family).
- Raw p-values exported for all C15 rows; the joint registered H2/H3 endpoint BH family is deliberately left to C4 (`adjust_family` column records this).

## Corrective H2 outcomes (C16 principal, C17 complementary)

Construction (identical for both outcomes, as required): one observation per **nominal survey wave × EA**; estimation weight `w_cluster` = **sum of `w_all` over the corresponding matched households** in that estimation sample; dispersion joined by unique keys (wave, EA) from Assignment A's full-cluster export (`wealth_dispersion_clusters.rds`) and **never recomputed on the matched subset or a treated/control subset**; undefined SD (fewer than two valid scores) never replaced by zero. Controls: five static 2000 matching covariates + `spei_wc_n_1` (PAP prior-year SPEI only) + head age (combined-weight mean over matched households with valid values) and head sex (combined-weight female share), per the protocol and manifest. Nominal-wave treatment assignment, cohort definitions and the C1 estimation framework preserved (`g_eff` post-June-1 shift; earliest cohort NOT reclassified as treated in 2008).

Inference: with one observation per wave × EA, EA clustering is equivalent to heteroskedasticity-robust cluster-level inference; `feols` cluster-robust VCOV on the unique wave × EA identifier (fixest default finite-sample correction respected). The staggered static uses `did2s` two-stage estimation (first stage: controls + treatment cohort + survey wave on untreated observations) with the package's two-stage-corrected variance (no second-stage-only override).

### C16 — SD of production rural wealth centiles (centile-SD points, 0–100 scale)

| Specification | Estimate (SE) | 95% CI | p (raw) | p (BH, corrective endpoint family) | Clusters (wave × EA) |
|---|---|---|---|---|---|
| Endpoint 2008–2021 | −2.12 (1.63) | [−5.33, 1.08] | 0.193 | 0.385 | 187 |
| Placebo 1997–2008 (diagnostic) | +3.20 (2.51) | [−1.78, 8.19] | 0.205 | — | 107 |
| Staggered static (7 waves) | −1.88 (1.11) | [−4.06, 0.30] | 0.091 | — | 437 |

### C17 — SD of pooled Index A (fixed scale: pooled mean 0, SD 1)

| Specification | Estimate (SE) | 95% CI | p (raw) | p (BH, corrective endpoint family) | Clusters |
|---|---|---|---|---|---|
| Endpoint 2008–2021 | −0.024 (0.092) | [−0.205, 0.156] | 0.792 | 0.792 | 187 |
| Placebo 1997–2008 (diagnostic) | +0.080 (0.123) | [−0.165, 0.325] | 0.519 | — | 107 |
| Staggered static (7 waves) | −0.001 (0.063) | [−0.125, 0.123] | 0.990 | — | 437 |

All six corrective estimates are statistically insignificant; per the assignment's reporting rules these nulls are **not** interpreted as evidence of no inequality effect.

### Estimation population, cluster counts and PA coverage

Underlying matched households per wave × group are identical to C01–C03 (e.g. 2008: 1,063 Treatment / 1,063 Control; 2021: 1,502 / 1,502; total 11,214 households, 437 wave × EA clusters; endpoint 5,130 households in 187 clusters; placebo 2,742 in 107). Full per-specification wave × group tables (households underlying, clusters, complete-case clusters, excluded clusters, PA counts, summed `w_cluster`) in `output/h2_c3_sample_counts.csv`. Treated PA coverage: 27 PAs (2008), 10 (1997), 14 (2011), 16 (2013), 14 (2016), 25 (2018), 33 (2021) — as in C1.

Untreated first-stage support at cluster level (`output/h2_c3_first_stage_support.csv`): every treated cohort has untreated (not-yet-treated) cluster-observations in earlier waves — 2009: 3 (1997) + 9 (2008); 2014: 3 (1997) + 2 (2008) + 1 (2013); 2015: 4/23/11/19 across 1997/2008/2011/2013; 2020: 1 (2008) + 1 (2018); the `never` cohort is present in all seven waves (14/48/17/28/22/61/55). All cohort fixed effects estimable.

## Validation (all 21 checks pass; `output/h2_c3_validation.csv`)

- Unique wave × EA identifiers (no duplicates); strictly positive cluster weights.
- Cluster-constant covariates verified within every wave × EA (group, treat, WDPAID, treatment date, SPEI, five static covariates — and the two dispersion columns).
- **Exact correspondence with Assignment A's validated measures**: (i) the dispersion columns carried by the matched data are identical to the standalone A export; (ii) both SDs were **independently recomputed from the full rural interviewed files** (`hh_<yr>_rural_simpler.rds`, sample SD with ≥ 2 valid scores, valid counts recorded) for all 2,344 wave × EA rows — maximum absolute difference 0 (exact); household counts match `n_hh_cluster` exactly.
- Weighted aggregation: `w_cluster` equals the summed `w_all` of the corresponding matched households for every specification (endpoint/placebo/static; zero complete-case exclusions in all six corrective fits, so aggregate weights are preserved exactly); the weighted balance identity holds for every cluster-constant covariate (weighted household mean returns the cluster value; relative tolerance 1e-10).
- Treatment status/cohort equivalence: cluster-level `treat_on`, `g_eff` and `treatment_cohort` are elementwise identical to the chapter's household-level construction (`dat2`); corrective cluster sets are exactly the matched C01–C03 cluster sets.
- Household-level controls aggregated with combined weights as specified; counts of valid age/sex households recorded.
- Actual regression formulas and inference conventions verified in-chunk (formulas built from the frozen control strings; did2s two-stage variance, not second-stage-only).

**Warnings:** `fixest` reports "VCOV matrix is not positive semi-definite and was 'fixed'" on several cluster-level hetero-robust 2×2 models (small G, many regressors; the same warning class occurs in the pre-existing supplementary dispersion chunk). The repaired matrix is used, as implemented; documented rather than suppressed. No estimation failures; all six corrective models estimable.

## Outputs

- `output/h2_c3_results.csv` — 85 tidy rows, direct export from fitted objects: spec_id (C15/C16/C17), analysis, row_type (effect / effect_dynamic), term, outcome, outcome_units, weight_scheme, estimator, inference, estimate, SE, CI, raw p, `p_BH` + `adjust_family` (corrective endpoint family: C16 0.385, C17 0.792; C15 rows flagged "joint family deferred to C4"), n_obs, n_clusters.
- `output/h2_c3_sample_counts.csv` — per-specification wave × group household/cluster/PA counts and weight sums, including complete-case columns for the cluster-level specs.
- `output/h2_c3_validation.csv` — the 21 named validation checks.
- `output/h2_c3_first_stage_support.csv` — untreated cluster-level first-stage support by cohort × wave.
- Regenerated registered-H2 artifacts (existing filenames preserved): `paper/tables/table_DID_zscore.rds`, `paper/tables/h2_staggered_static_tb.rds`, `paper/tables/did2s_es_2yr_zscore.rds`, `paper/figures/h2_2x2_plot.rds` (retitled: "relative position, not dispersion"), `paper/figures/h2_event_study_plot.rds` (retitled likewise).
- `output/did_2x2_h2_supplementary_dispersion.csv` regenerated **byte-identically** (secondary diagnostics unchanged — consistency cross-check).
- Driver/log (gitignored): `documentation/jde_revision/private_C/run_c3.R`, `run_c3.log`. All execution in independent `Rscript --vanilla` processes; no interactive-session use. Versions: R 4.5.1, fixest 0.13.2, did2s 1.2.0, modelsummary 2.5.0, dplyr 1.2.1, sf 1.0.21.

## Label corrections and the old absolute-z plot

- Chapter 07: the registered outcome is now explicitly labelled "signed within-cluster z-score — relative position, not dispersion" in the section prose, figure caption and both plot titles (previously "Impact on inequalities…"); the supplementary dispersion section is explicitly marked secondary with a pointer to C16/C17.
- **Old absolute-z plot:** `paper/figures/distr_zs.png` and `paper/figures/Distribution of the wealth index zscore (percentile).png` are byte-identical stale PNGs showing a strictly non-negative (absolute) z-score distribution labelled "the wealth index zscore" — i.e. the old absolute-z presentation of the registered outcome. They are referenced **only** by manuscript/presentation files (`paper/manuscript*.qmd`, `Presentation/wcere_conference/*`), which are out of C3 scope, and no generating code for them exists in the current book. Per the protocol ("regenerate it or remove it") this must be resolved in Assignments D/E: regenerate from the signed outcome (e.g. the chapter-06 boxplot code) or remove the figure and its references. No manuscript file was edited here.
- Chapter 10's exploratory multiple-testing section (H2 z-score 2×2/event-study duplicate with an 11-test FDR table and stale hard-coded prose) was left untouched — it is chapter-10 prose/outputs for Assignment D; noted here so it is not mistaken for the registered corrective family.
- `stat_desc_wealth_index.qmd` (standalone, not part of the Quarto book) overwrites `zscore_wealth` with a *global* standardization — exploratory only; flagged for cleanup awareness, not modified.

## Remaining limitations / notes for C4 and D

- The joint registered H2/H3 endpoint BH adjustment (C21) awaits the H3 contrast — C4.
- The book is not rendered; the stale 25-Nov provenance paragraph in chapter 07 and prose counts elsewhere remain (Assignment D).
- H2 corrective results are one-observation-per-wave × EA with cluster weights; household-level heterogeneity within clusters is not modelled (by design, per protocol). Sparse per-cohort cluster support (e.g. 2020 cohort: 1 untreated cluster in 2008/2018) makes the static first stage feasible but thin for some cohorts — reported, not tuned.
- Nothing was pushed; no restricted microdata, identifiers or private logs committed; `documentation/*` files were force-added individually after review, per established practice.
- Scratch backups of the two serialization-diff H1 RDS artifacts are in the session scratch dir; the tracked HEAD versions are unchanged in content (H1 CSVs/LaTeX byte-identical).

**Stopping point reached:** manifest statuses updated (C15–C17 `executed_C3`; C18–C21 still `deferred`). Per assignment: stop here — do not proceed to H3.
