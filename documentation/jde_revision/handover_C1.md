# Assignment C1 handover: primary H1 estimates and validation

Scope executed (only): Assignment C1 — the Assignment C specification manifest
(all approved C analyses, including those deferred to C2/C3/C4), then the four
primary H1 specifications on the finalized upstream and matching inputs: the
2008–2021 endpoint DID, the 1997–2008 placebo DID, the seven-wave staggered
`did2s` static estimate and the seven-wave staggered event study. 10 km,
`weighting = "original"`, production rural wealth centiles
(`wealth_centile_rural_weighted`), estimation weight `w_all`. No H2/H3
estimation, no alternative outcomes/weights/radii, no renders of the book, no
manuscript changes. A correction round (author decision of 5 December 2026)
restored the PAP prior-year SPEI control; see "Correction round" below.

## Commits (branch `jde-submission-revision`, start `fbc36f7`)

| Commit | Purpose |
|---|---|
| `008bf41` | docs: Assignment C specification manifest (frozen specification matrix) — committed **before** any estimation |
| `b25deea` | feat: H1 primary estimation on finalized inputs via weight loader, three-term SPEI controls (superseded initial C1 run) |
| `d6b1c35` | outputs: validated primary H1 estimates on finalized inputs (superseded initial C1 run) |
| `328f111` | docs: handover_C1.md (initial version) |
| `902b614` | docs: SPEI control restored to PAP prior-year specification per author decision (07 H1 code, protocol, manifest) |
| `a431e75` | outputs: regenerated primary H1 estimates under the PAP prior-year SPEI control |
| (this commit) | docs: handover_C1.md updated with the correction round |

## Specification manifest

`documentation/jde_revision/specification_manifest_C.csv` — 21 specifications
(C01–C21) × 19 fields (outcome, estimand, sample, waves, geography, treatment
convention, weight scheme, covariates, estimator, inference, reference period,
reporting role, comparison exports, status, notes). Frozen before estimation;
subsequently amended once, by explicit dated author decision (2026-12-05,
recorded in the C01 notes field): the SPEI control was restored to the PAP
prior-year specification. Status: C01–C04 `executed_C1`; C05–C14 (H1
robustness: rural-specific centiles, pooled A/B, MICS-exclusion, fractional,
approx-calibrated, 5/15 km, existing alternative counterfactuals and
permanent-decree sensitivity) deferred to C2; C15–C17 (H2) to C3; C18–C21
(H3 + multiple-testing convention) to C4. The approved multiple-testing
convention (C21) is recorded, not implemented.

## Correction round: SPEI control restored to the PAP specification

Author decision (5 December 2026): harmonization across the 5, 10 and 15 km
analyses must follow the PAP, which specifies SPEI for the year preceding the
survey. Actions and verification:

- **Temporal reference verified from the construction code.**
  `utils/spei_precompute.R` (and its 15 km variant) computes the monthly water
  balance (Hargreaves PET), the SPEI at the 12-month scale, and its mean by
  calendar year (`spei_mean`, 1981–2021); `04-variable-consolidation.qmd`
  (`build_year(year = y, spei_years = (y-2):y)`) filters the long series to
  years `y-2:y` and pivots to columns `spei_wc_<year>`. The wave renames
  therefore make `spei_wc_n_1 = spei_wc_<y-1>` the mean annual 12-month-scale
  SPEI of the calendar year **preceding** the survey wave (e.g. 2008 →
  `spei_wc_2007`; 2018 → `spei_wc_2017`) — exactly the PAP prescription.
- **Formula sweep.** All estimation specifications in
  `10-sensitivity-checks.qmd` (5 km and 15 km endpoint/placebo/static/
  event-study radii arms) and all H2/H3 sections of chapter 07 already use
  `spei_wc_n_1` only (`spei_wc_n_2`/`spei_wc_n` appear there only as column
  renames). The only non-PAP-compliant code was the three-term harmonized
  control set introduced in the initial C1 run in the H1 sections of chapter
  07; it was reverted (endpoint/placebo formula `controls_pap`, both H1
  `did2s` first stages; extra `var_labels` entries removed).
- **Protocol and manifest updated** (`902b614`): the Controls row of the
  frozen-decision table and the H1 paragraph of the protocol now document the
  PAP prior-year control and the dated supersession of the three-term reading;
  the manifest's CTRL_H1 / CTRL_H2_CLUST definitions were corrected, C15's
  provisional reconciliation note resolved, and a dated amendment note added
  to C01.
- All other controls, estimators, weights, treatment assignments, cohort and
  event-time conventions and inference are unchanged by the correction.

## Production changes (`07-estimation_staggered.qmd`, H1 sections only)

- Data loading goes through `utils/jde_matched_weights.R` with explicit
  `radius = "10km"`, `weighting = "original"` (wave-specific SPEI renames
  kept). For the original specification the loader returns the B2-finalized
  `data_matched_<yr>.rds` unchanged with normalized weight columns
  (`w_svy = hv005/1e6`, `w_match = weights`, `w_all = w_svy × w_match`); the
  chapter identity `w_all = w_svy * weights` is preserved and asserted.
- Controls: five static 2000 matching covariates (`treecover_area_2000`,
  `slope_2000`, `elevation_2000`, `population_count_2000`,
  `traveltime_2000_2000`), head age (`hv220`) and sex (`hv219`), and
  `spei_wc_n_1` (PAP prior-year SPEI) — identical across H1, H2 and H3
  sections of chapter 07 and across all three radius arms in chapter 10.
- The H2/H3 sections were **not executed**; their reconciliation belongs to
  C3/C4. The stale provenance paragraph (25 November 2026) in the chapter
  remains; refreshing it is chapter prose for Assignment D.
- New chunk labels `h1-staggered-static` and `h1-event-study` (used by the
  run driver; no behavioral change).
- Estimators, nominal survey-wave treatment assignment, cohort definitions
  (`g_eff` with the post-June-1 shift — earliest cohort NOT reclassified as
  treated in 2008), event-time bins (2-year, clipped ±10), reference bins
  (`-1` and `never`) and EA × survey-wave clustering (`cluster_uid =
  interaction(DHSYEAR, hv001)`) are unchanged. No PA-specific pretreatment
  support restriction; no interview-date restrictions; 2008–2009 fully
  pretreatment.

## Execution and validation

Executed code is the chapter code itself: a driver extracted the five H1
chunks by label from `07-estimation_staggered.qmd` and evaluated them in one
clean `Rscript --vanilla` process (no interactive R session, no render).
Logs: `documentation/jde_revision/private_C/run_h1_C1.log` (initial,
superseded run), `run_h1_C1_warn_diag.log` (warnings + attribution
diagnostics), `run_h1_C1_PAP.log` (corrected run; gitignored). Versions: R
4.5.1, fixest 0.13.2, did2s 1.2.0, modelsummary 2.5.0, sf 1.0.21, dplyr 1.2.1.

**Warnings (13, all benign, identical in both runs):** five "package compiled
under R 4.5.x" notices (dplyr, fixest, did2s, modelsummary, nloptr); seven
haven value-label conflicts on `hv015`/`hv025` during `bind_rows` (labels
taken from the first wave; these columns are not used in H1 estimation); one
modelsummary LaTeX preamble notice. No estimation warnings; **zero dropped
observations**.

**Complete-case exclusions: zero.** In every wave × treatment group,
`n_complete_case = n_households` for the outcome and full control set
(`output/h1_c1_sample_counts.csv`).

**Sample support** (households / EAs / PAs; treated PAs for Treatment rows):

| Wave | Treatment | Control |
|---|---|---|
| 1997 | 308 / 10 / 8 | 308 / 14 / – |
| 2008 | 1,063 / 35 / 27 | 1,063 / 48 / – |
| 2011 | 409 / 14 / 10 | 409 / 17 / – |
| 2013 | 724 / 23 / 16 | 724 / 28 / – |
| 2016 | 605 / 19 / 14 | 605 / 22 / – |
| 2018 | 996 / 42 / 25 | 996 / 61 / – |
| 2021 | 1,502 / 49 / 33 | 1,502 / 55 / – |

Total 11,214 households, 437 EA × wave clusters. Endpoint sample 5,130
households / 187 clusters; placebo sample 2,742 / 107. Endpoint timing guards
pass: no 2008 Treatment household already treated at the 2008 reference date;
every 2021 Treatment household treated at the 2021 reference date.

**Cohorts and first-stage support** (`data/derived/cohort_support.csv`
regenerated): cohorts 2009 (5 PAs), 2014 (3), 2015 (31), 2020 (2); every
cohort has untreated (not-yet-treated) first-stage observations in earlier
waves (2020: 30 in 2008 and 25 in 2018; never cohort present in all seven
waves). All cohorts therefore have estimable cohort fixed effects.

**Event-study reference and bin support:** reference bins `-1` (−2 to −1
years: 929 treated households / 30 EAs / 20 PAs) and `never` (fixed at 0 by
construction); every bin −5…5 has treated support (smallest: bin −3, 60
households / 2 EAs / 2 PAs; largest: bin +3, 1,296 / 42 / 30). Full bin
support is embedded in the event-study plot and its tidy export.

## Primary H1 results (corrected run, from fitted model objects)

From `output/h1_primary_results_C1.csv` (tidy, direct export; full
coefficient sets included there). Treatment coefficients:

| Spec | Estimator | Coefficient (SE) | 95% CI | p | n / clusters |
|---|---|---|---|---|---|
| C01 endpoint 2008–2021 | feols 2×2, `treat_post` | **13.054 (6.166)** | [0.97, 25.14] | 0.036 | 5,130 / 187 |
| C02 placebo 1997–2008 | feols 2×2, `treat_post` | −3.409 (9.782) | [−22.58, 15.76] | 0.728 | 2,742 / 107 |
| C03 staggered static | did2s, `treat_on::1` | **9.003 (4.228)** | [0.71, 17.29] | 0.033 | 11,214 / 437 |
| C04 event study | did2s, bins (ref −1, never) | see export | | | 11,214 / 437 |

Event-study bins (centile points): all pre-treatment bins (−5…−2)
statistically insignificant (largest |t| ≈ 1.17 at bin −2: 5.95, SE 5.08);
post-treatment bins 0–2 insignificant (2.72, 6.76, 5.91); bin +3 = 11.87
(SE 4.74, p = 0.012); bin +4 = 6.45 (SE 9.86, p = 0.51); bin +5 = 17.40
(SE 9.56, p = 0.069). Variance: the did2s package's two-stage-corrected
estimator (default; no second-stage-only override); feols models clustered
at EA × survey wave.

## Superseded three-period SPEI results (transparency record)

The initial C1 run (`b25deea`/`d6b1c35`, outputs superseded by `a431e75`)
used the three-term SPEI control set (`spei_wc_n_2 + spei_wc_n_1 +
spei_wc_n`). Per the author decision these results are **not** a robustness
specification and are recorded here and in the Git history only, for
transparency of what changed and why:

| Spec | Three-term estimate (SE) | PAP t-1 estimate (SE) |
|---|---|---|
| C01 endpoint | 4.679 (5.742), p 0.416 | 13.054 (6.166), p 0.036 |
| C02 placebo | −2.882 (10.846), p 0.791 | −3.409 (9.782), p 0.728 |
| C03 static | 8.723 (4.210), p 0.038 | 9.003 (4.228), p 0.033 |
| C04 bins +3 / +5 | 12.206 (4.889), p 0.013 / 17.634 (9.579), p 0.066 | 11.872 (4.735), p 0.012 / 17.403 (9.561), p 0.069 |

## Comparison with previous production results

Previous production (`paper/tables/jde_key_results.csv`, `h1_2x2_table.tex`,
rendered 25 Nov 2026 on pre-B2 inputs with t-1-only controls): endpoint
13.054 (6.166); placebo −3.409 (9.782); static 10.310 (4.233; 419 clusters).

- The corrected endpoint (13.054, SE 6.166) and placebo (−3.409, SE 9.782)
  **reproduce previous production exactly**: the 2008/2021/1997 matched
  inputs are unchanged (as B2 verified) and the restored controls are the
  production ones. An attribution diagnostic (private log
  `run_h1_C1_warn_diag.log`) had already established this equivalence under
  the three-term variant.
- The corrected static estimate (9.003, SE 4.228, 437 clusters) differs from
  previous production (10.310, SE 4.233, 419 clusters) **only through the
  corrected MICS 2018 matching cache** (B2) — confirmed by the same
  diagnostic, which gave 9.003 (4.228) with old controls on finalized inputs.
- No specification was adjusted in response to significance; the manifest
  (as amended by the dated author decision) was applied as-is.

## Outputs (all from fitted model objects; existing filenames preserved)

Regenerated under the corrected specification: `paper/tables/table_DID_WI.rds`,
`paper/tables/h1_2x2_table.tex`, `paper/tables/h1_staggered_static_tb.rds`,
`paper/tables/did2s_es_2yr.rds`, `paper/figures/h1_2x2_plot.rds`,
`paper/figures/h1_2x2_table.rds`, `paper/figures/h1_event_study_plot.rds`,
`paper/figures/count_binned_obs_plot.rds`,
`data/derived/cohort_support.csv` (gitignored data dir).
`output/h1_primary_results_C1.csv` (tidy C01–C04) and
`output/h1_c1_sample_counts.csv` (wave × group counts) reflect the corrected
run. `paper/tables/jde_key_results.csv` is now consistent for the endpoint
and static rows but remains a `jde_diagnostics.R` product refreshed in
Assignment D.

## Remaining items / notes for C2–D

- The SPEI control is now uniform (`spei_wc_n_1`) across H1/H2/H3 sections of
  chapter 07 and all three radius arms of chapter 10; no further control
  reconciliation is pending.
- `paper/tables/jde_key_results.csv` and the rendered book are stale
  (Assignment D). The provenance paragraph and prose counts in 07 refresh at D.
- The superseded three-period results exist only in the Git history
  (`b25deea`, `d6b1c35`), the private logs and the transparency record above.
- Run driver and logs live in `private_C/` (gitignored); the chunk-extraction
  driver is reusable for C2–C4 runs of the same chapter.
