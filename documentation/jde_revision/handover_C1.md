# Assignment C1 handover: primary H1 estimates and validation

Scope executed (only): Assignment C1 — the Assignment C specification manifest
(all approved C analyses, including those deferred to C2/C3/C4), then the four
primary H1 specifications on the finalized upstream and matching inputs: the
2008–2021 endpoint DID, the 1997–2008 placebo DID, the seven-wave staggered
`did2s` static estimate and the seven-wave staggered event study. 10 km,
`weighting = "original"`, production rural wealth centiles
(`wealth_centile_rural_weighted`), estimation weight `w_all`. No H2/H3
estimation, no alternative outcomes/weights/radii, no renders of the book, no
manuscript changes.

## Commits (branch `jde-submission-revision`, start `fbc36f7`)

| Commit | Purpose |
|---|---|
| `008bf41` | docs: Assignment C specification manifest (frozen specification matrix) — committed **before** any estimation |
| `b25deea` | feat: H1 primary estimation on finalized inputs via weight loader, harmonized SPEI controls (C1) |
| `d6b1c35` | outputs: validated primary H1 estimates on finalized inputs (C1) |
| (this commit) | docs: handover_C1.md |

## Specification manifest

`documentation/jde_revision/specification_manifest_C.csv` — 21 specifications
(C01–C21) × 19 fields (outcome, estimand, sample, waves, geography, treatment
convention, weight scheme, covariates, estimator, inference, reference period,
reporting role, comparison exports, status, notes). Frozen before estimation;
no specification was added or modified afterwards. Status: C01–C04
`executed_C1`; C05–C14 (H1 robustness: rural-specific centiles, pooled A/B,
MICS-exclusion, fractional, approx-calibrated, 5/15 km, existing alternative
counterfactuals and permanent-decree sensitivity) deferred to C2; C15–C17 (H2)
to C3; C18–C21 (H3 + multiple-testing convention) to C4. The approved
multiple-testing convention (C21) is recorded, not implemented.

## Production changes (`07-estimation_staggered.qmd`, H1 sections only)

- Data loading now goes through `utils/jde_matched_weights.R` with explicit
  `radius = "10km"`, `weighting = "original"` (wave-specific SPEI renames kept).
  For the original specification the loader returns the B2-finalized
  `data_matched_<yr>.rds` unchanged with normalized weight columns
  (`w_svy = hv005/1e6`, `w_match = weights`, `w_all = w_svy × w_match`); the
  chapter identity `w_all = w_svy * weights` is preserved and asserted.
- **Control reconciliation.** The frozen protocol control specification is the
  five static 2000 matching covariates + head age (`hv220`) and sex (`hv219`)
  + `spei_wc_n_2 + spei_wc_n_1 + spei_wc_n`. The actual production formulas
  used `spei_wc_n_1` only (the PAP's prior-year prescription). Reconciled to
  the frozen specification in the endpoint/placebo formula (`fs_controls`,
  now built from `controls_h1`) and in both H1 `did2s` first stages. The
  deviation from the PAP is documented in the chapter comment, in the manifest
  (CTRL_H1) and here. All three SPEI variables exist with zero missingness in
  every wave (1997: `spei_wc_1995/1996/1997`, etc.).
- The H2/H3 sections retain their old hardcoded t-1-only formulas and were
  **not executed**; their reconciliation belongs to C3/C4. The stale
  provenance paragraph (25 November 2026) in the chapter remains; refreshing
  it is chapter prose for Assignment D.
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
Logs: `documentation/jde_revision/private_C/run_h1_C1.log` and
`run_h1_C1_warn_diag.log` (gitignored). Versions: R 4.5.1, fixest 0.13.2,
did2s 1.2.0, modelsummary 2.5.0, sf 1.0.21, dplyr 1.2.1.

**Warnings (13, all benign):** five "package compiled under R 4.5.x" notices
(dplyr, fixest, did2s, modelsummary, nloptr); seven haven value-label
conflicts on `hv015`/`hv025` during `bind_rows` (labels taken from the first
wave; these columns are not used in H1 estimation); one modelsummary LaTeX
preamble notice. No estimation warnings; **zero dropped observations**.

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

## Primary H1 results (from fitted model objects)

From `output/h1_primary_results_C1.csv` (tidy, direct export; full
coefficient sets included there). Treatment coefficients:

| Spec | Estimator | Coefficient (SE) | 95% CI | p | n / clusters |
|---|---|---|---|---|---|
| C01 endpoint 2008–2021 | feols 2×2, `treat_post` | **4.679 (5.742)** | [−6.65, 16.01] | 0.416 | 5,130 / 187 |
| C02 placebo 1997–2008 | feols 2×2, `treat_post` | −2.882 (10.846) | [−24.38, 18.62] | 0.791 | 2,742 / 107 |
| C03 staggered static | did2s, `treat_on::1` | **8.723 (4.210)** | [0.47, 16.97] | 0.038 | 11,214 / 437 |
| C04 event study | did2s, bins (ref −1, never) | see export | | | 11,214 / 437 |

Event-study bins (centile points): all pre-treatment bins (−5…−2)
statistically insignificant (largest |t| ≈ 1.22 at bin −2: 6.13, SE 5.01);
post-treatment bins 0–2 insignificant (2.41, 5.98, 6.16); bin +3 = 12.21
(SE 4.89, p = 0.013); bin +4 = 4.03 (SE 10.44, p = 0.70); bin +5 = 17.63
(SE 9.58, p = 0.066). Variance: the did2s package's two-stage-corrected
estimator (default; no second-stage-only override); feols models clustered
at EA × survey wave.

## Comparison with previous production results

Previous production (`paper/tables/jde_key_results.csv`, `h1_2x2_table.tex`,
rendered 25 Nov 2026 on pre-B2 inputs with t-1-only controls): endpoint
13.054 (6.166); placebo −3.409 (9.782); static 10.310 (4.233; 419 clusters).

Attribution diagnostic (private log `run_h1_C1_warn_diag.log`; diagnostic
only, not exported as a result): refitting the **old t-1-only control set** on
the finalized inputs reproduces the previous endpoint (13.054, SE 6.166) and
placebo (−3.409, SE 9.782) **exactly** — the 2008/2021/1997 matched inputs
are unchanged (as B2 verified) — and gives a static estimate of 9.003
(4.228) with 437 clusters. Therefore:

- The endpoint/placebo changes are **entirely attributable to the approved
  harmonized control specification** (adding SPEI t-2 and t). The same-wave
  SPEI term (`spei_wc_n`) carries a large positive coefficient (21.27, SE
  2.98) in the endpoint, which absorbs wave-level variation previously
  attributed to the treatment × post interaction.
- The remaining static gap (9.003 → 10.310 previously) is attributable to the
  **corrected MICS 2018 matching cache** (437 vs 419 clusters); the
  harmonized controls move the static estimate from 9.003 to 8.723.

No specification was adjusted in response to significance; the frozen
manifest was applied as-is.

## Outputs (all from fitted model objects; existing filenames preserved)

Regenerated: `paper/tables/table_DID_WI.rds`, `paper/tables/h1_2x2_table.tex`,
`paper/tables/h1_staggered_static_tb.rds`, `paper/tables/did2s_es_2yr.rds`,
`paper/figures/h1_2x2_plot.rds`, `paper/figures/h1_2x2_table.rds`,
`paper/figures/h1_event_study_plot.rds`,
`paper/figures/count_binned_obs_plot.rds`,
`data/derived/cohort_support.csv` (gitignored data dir). New: 
`output/h1_primary_results_C1.csv` (tidy C01–C04), 
`output/h1_c1_sample_counts.csv` (wave × group counts). `paper/tables/jde_key_results.csv`
is now stale relative to C1 and is regenerated by `paper/jde_diagnostics.R`
in Assignment D.

## Remaining items / notes for C2–D

- H2/H3 sections of 07 keep t-1-only controls until their assignments; the
  harmonized control helper (`controls_h1`) is available for them.
- `paper/tables/jde_key_results.csv` and the rendered book are stale
  (Assignment D). The provenance paragraph and prose counts in 07 refresh at D.
- The `spei_wc_n` (same-year) coefficient is large in the endpoint; this is a
  property of the approved specification, reported without interpretation.
- Run driver and logs live in `private_C/` (gitignored); the chunk-extraction
  driver is reusable for C2–C4 runs of the same chapter.
