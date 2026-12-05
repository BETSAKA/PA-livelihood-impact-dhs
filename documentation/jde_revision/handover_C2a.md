# Assignment C2a handover: alternative wealth measures, alternative weighting, non-registered regression-adjustment sensitivity

Scope executed (only): the C2a subset of Assignment C robustness — (1)
alternative wealth measures C05–C08 (PAP-oriented rural centiles; pooled fixed
-scale Index A and Index B; staggered static excluding MICS 2018 only), with
outcome missingness exported and common-sample benchmarks distinguishing
measurement from sample-composition effects; (2) alternative weighting C09–C10
(fractional matching; approximate post-matching entropy calibration) on the
primary wealth-centile outcome for endpoint, placebo and staggered static,
reusing the validated weighting loader and `w_all` directly; (3) an
explicitly **non-registered** regression-adjustment sensitivity C22–C25
(10 km endpoint, placebo, staggered static and staggered event study without
any regression covariates), recorded in the protocol and the specification
manifest **before** estimation, with individual pretreatment coefficients,
CIs and the joint pretrend test. Reused the C1 estimation code and all of its
conventions. NOT executed: C11–C14 (radius arms, existing alternative
counterfactuals, permanent-decree sensitivity — deferred), H2/H3 (C3/C4),
genetic-matching reruns, wealth reconstruction, renders, manuscript or
supplementary edits.

## Commits (branch `jde-submission-revision`, start `08becf5`)

| Commit | Purpose |
|---|---|
| `19aeea1` | docs: record the C2a scope and the explicitly non-registered regression-adjustment sensitivity (C22–C25) in the protocol and specification manifest **before estimation**; C05–C10 marked `planned_C2a` |
| `c14c856` | feat: C2a robustness H1 sections in chapter 07 (alternative wealth measures, alternative weighting via loader, no-covariate sensitivity) |
| `0105ef0` | outputs: validated C2a robustness results (C05–C10, C22–C25) with missingness, common-sample benchmarks and weighting diagnostics; manifest statuses → `executed_C2a` |
| (this commit) | docs: handover_C2a.md |

## Files and commands

- `07-estimation_staggered.qmd`: one new section "Robustesse H1 (C2a)" with
  five chunks (`c2a-helpers`, `c2a-alt-wealth`, `c2a-alt-weights`,
  `c2a-nocov`, `c2a-exports`) inserted before "## Effect on inequalities".
  Purely additive (442 insertions, no deletions); C1 chunks and H2/H3
  sections untouched; no manuscript files touched.
- Commands: `Rscript --vanilla <scratch>/run_c2a.R` — a driver that extracts
  the five C1 H1 chunks plus the five C2a chunks **by label** from the QMD and
  evaluates them in one clean `Rscript --vanilla` process (code executed ==
  chapter code; top-level results autoprinted; `options(warn = 1)`). Log:
  `documentation/jde_revision/private_C/run_c2a_C2a.log` (gitignored).
- Versions: R 4.5.1, fixest 0.13.2, did2s 1.2.0, modelsummary 2.5.0, sf
  1.0.21, dplyr 1.2.1 (same as C1).

## Inputs reused (no regeneration)

- B2-finalized matched caches `data/derived/data_matched_<yr>.rds` (10 km,
  seven waves incl. corrected 2018), which carry the Assignment A alternative
  wealth columns (`wealth_centile_rural_pap`, `score_A`, `score_B`).
- Validated weighting loader `utils/jde_matched_weights.R` with
  `weighting = "original"` / `"fractional"` / `"approx_calibrated"`
  (`check_dual = FALSE` for bulk loads, per B3 note); estimation weight
  `w_all` used directly, never multiplied twice.
- No matching reruns, no wealth regeneration, no upstream reruns.

## Validation (all passed)

- **Reuse validation:** the C2a estimation helpers reproduce the C1 estimates
  exactly (endpoint = C01, placebo = C02, staggered static = C03 coefficients
  compared from fitted objects); `c2a_build_dat2` reproduces the chapter's
  `dat2` derived columns (treat_on, g_eff, treatment_cohort, event-time bins)
  exactly.
- **Weighting invariants (C09/C10), reasserted from the loaded data:** identity
  `w_all = w_svy × weights` in both variants; calibrated treated combined
  weights identical to original (all waves); total control combined weight
  preserved (max relative deviation 1.7e-16); fractional treated `w_all ==
  w_svy` (matching weight 1); cluster sets identical to original. Calibration
  diagnostics reproduce B3 exactly (KL 0.007 / 4.30 / 116.6 / 29.1 / 31.0 / 0 /
  23.6 by wave; 2018 kept exactly as already feasible; SLSQP status 3;
  max |SMD| ≤ 0.1 in every solved wave).
- **Warnings:** same benign classes as C1 — five "package compiled under R
  4.5.x" notices and haven value-label conflicts on `hv015`/`hv025` during
  `bind_rows` (columns not used in estimation). No estimation warnings.
- **Missingness** (`output/h1_c2a_outcome_missingness.csv`): primary and PAP
  centiles complete in every wave × group of the matched 10 km samples;
  `score_A` missing for 17 households (2008 only: 12 Control, 5 Treatment;
  0.47–1.13% per group); `score_B` missing for all 616 households of 1997 (by
  design), 22 in 2008 and 1 in 2018. Complete-case exclusions for the
  primary-outcome and weighting specifications: **zero**.
- **Common-sample benchmarks** (original outcome re-estimated on each
  alternative outcome's complete-case sample): endpoint 12.903 (6.162) vs C01
  13.054; placebo −3.288 (9.810) vs C02 −3.409; static 8.953 (4.226) vs C03
  9.003 — Index A/B complete-case filtering moves the primary benchmark
  negligibly, so the difference between the centile and index estimates is a
  measurement difference, not sample composition. For C08 (MICS 2018
  exclusion), the benchmarks are 10.886 (4.483) and 11.133 (4.921), above C03
  (9.003): the wave exclusion itself shifts the primary-outcome benchmark, so
  part of the C08 comparison is sample composition, as designed.
- **Timing/cohort guards:** unchanged from C1 (same data and construction;
  cohort-support chunk re-ran identically).

## Results (treatment coefficients, from fitted objects; full coefficient sets in the exports)

| Spec | Estimate (SE) | 95% CI | p | n / clusters |
|---|---|---|---|---|
| C05 PAP centile endpoint | 11.835 (6.177) | [−0.35, 24.02] | 0.057 | 5,130 / 187 |
| C05 PAP centile placebo | −1.738 (9.661) | [−20.89, 17.42] | 0.858 | 2,742 / 107 |
| C05 PAP centile static | 8.425 (4.229) | [0.14, 16.72] | 0.046 | 11,214 / 437 |
| C06 Index A endpoint | 0.218 (0.153) | [−0.08, 0.52] | 0.155 | 5,113 / 187 |
| C06 Index A placebo | −0.155 (0.276) | [−0.70, 0.39] | 0.575 | 2,725 / 107 |
| C06 Index A static | 0.141 (0.099) | [−0.05, 0.34] | 0.152 | 11,197 / 437 |
| C07 Index B endpoint | 0.162 (0.159) | [−0.15, 0.48] | 0.309 | 5,108 / 187 |
| C07 Index B static | 0.123 (0.114) | [−0.10, 0.35] | 0.281 | 10,575 / 413 |
| C08 Index A static, excl. 2018 | 0.218 (0.103) | [0.02, 0.42] | 0.034 | 9,205 / 334 |
| C08 Index B static, excl. 2018 | 0.175 (0.120) | [−0.06, 0.41] | 0.143 | 8,584 / 310 |
| C09 fractional endpoint / placebo / static | 12.585 (6.182) / −3.167 (9.659) / 8.796 (4.227) | | 0.043 / 0.744 / 0.038 | 5,717 / 3,272 / 12,743 |
| C10 calibrated endpoint / placebo / static | 13.310 (6.246) / −3.865 (9.723) / 9.339 (4.251) | | 0.034 / 0.692 / 0.028 | 5,130 / 2,742 / 11,214 |
| C22 no-covariate endpoint | 12.195 (6.681) | [−0.98, 25.37] | 0.070 | 5,130 / 187 |
| C23 no-covariate placebo | −1.357 (10.012) | [−21.21, 18.49] | 0.893 | 2,742 / 107 |
| C24 no-covariate static | 8.878 (4.610) | [−0.16, 17.92] | 0.054 | 11,214 / 437 |
| C25 no-covariate event study | see export | | | 11,214 / 437 |

- C25 pretreatment bins (−5, −4, −3, −2): 0.035 (3.65), −0.914 (3.03), 6.183
  (5.49), 5.364 (6.07) — all individually insignificant; **joint Wald test over
  bins −5…−2: stat 0.532, p = 0.712** (4 df, did2s two-stage-corrected
  clustered variance). Post-treatment bins: 0: 1.170 (6.45); 1: 6.900 (7.45);
  2: 8.264 (6.73); 3: 11.112 (5.16, p 0.032); 4: 6.653 (10.27); 5: 19.376
  (9.65, p 0.045).
- C07 static has 413 clusters because Index B is unavailable in 1997 (6
  effective waves), as registered. C08 has 334/310 clusters (6 waves).
- Units: C05/C09/C10/C22–C25 wealth centile points (0–100); C06/C07/C08
  fixed-scale pooled index points (pooled mean 0, SD 1). All estimators,
  weights, treatment definitions, fixed effects, event-time conventions and
  EA × survey-wave clustering identical to C1.

## Outputs

- `output/h1_c2a_results.csv` — 175 tidy rows: every coefficient of every
  fitted model (C05–C10, C22–C25) plus the C25 joint-pretrend Wald row,
  with spec_id, analysis, row_type (effect/benchmark/wald_test), outcome,
  outcome units, weight scheme, estimator, inference, SE, CI, p-value,
  n_obs, n_clusters.
- `output/h1_c2a_sample_counts.csv` — per-specification wave × group
  households/EAs/PAs for every estimation sample.
- `output/h1_c2a_outcome_missingness.csv` — outcome availability by wave ×
  group.
- `output/h1_c2a_weighting_diagnostics.csv` — per-wave calibration
  diagnostics (solver status, max |SMD| before/after, KL) joined with the
  in-chunk weight-invariance checks.

## Notes, deviations and disclosure

- The no-covariate sensitivity (C22–C25) is recorded as **explicitly
  non-registered** (author instruction of 5 December 2026). Before the
  protocol/manifest recording, two mechanics probes on subsampled data
  (did2s no-covariate first-stage syntax; `fixest::wald()` behaviour on
  did2s objects) were run; their outputs were not used for any
  specification, reporting or interpretation decision. Disclosed in the
  progress file.
- The driver re-executes the five C1 chunks: the tracked C1 outputs were
  regenerated byte-identical (`h1_2x2_table.tex`, `table_DID_WI.rds`,
  `did2s_es_2yr.rds`, `output/h1_primary_results_C1.csv`,
  `output/h1_c1_sample_counts.csv` all unmodified); five plot/table RDS
  artifacts differed only at the serialization level (identical numeric
  content, verified via the unmodified tidy CSV and LaTeX table) and were
  restored from HEAD after the runs; regenerated copies retained in scratch
  for inspection.
- The first protocol-edit wording was blocked by the editing guard as
  potentially overclaiming pre-registration; the applied wording states the
  check is explicitly non-registered/post-registration and was recorded
  before the full-sample estimation.
- Chapter prose counts elsewhere remain stale (Assignment D); the stale
  25-Nov provenance paragraph in chapter 07 remains untouched.

## Remaining items / prerequisites for C2b–C4

- C11–C14 (radius 5/15 km sensitivity, existing alternative counterfactuals,
  permanent-decree sensitivity) are untouched and still `deferred` in the
  manifest — presumably C2b; C15–C21 (H2/H3, multiple-testing convention) go
  to C3/C4.
- `paper/tables/jde_key_results.csv` and the rendered book remain stale
  (Assignment D).
- Nothing was pushed; no restricted data, identifiers or private logs
  committed; `documentation/*` files were force-added individually after
  review, per established practice.
