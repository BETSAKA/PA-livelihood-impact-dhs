# Handover — Assignment D: reproduction book and output synchronization

Dates worked: 2026-12-06. Branch `jde-submission-revision`.
Start commit `9024dd6` (C5b-2 handover state), final commit `51d048d`.

## What was executed (actual commands, exit codes)

- Baseline snapshot of validated C results before any overwrite:
  `cp output/*.csv documentation/jde_revision/private_D/baseline_snapshot/output/`
  + `sha256sum` manifest + copy of `specification_manifest_C.csv`. Key values
  verified present pre-render: H1 endpoint `treat_post` 13.0540 (6.1660),
  n 5,130 / 187 clusters (C01); staggered `treat_on::1` 9.0030 (4.2278),
  n 11,214 / 437 (C03). Local machine only (no remote/latitude work), per
  assignment.
- Matching-cache validation: `Rscript --vanilla utils/jde_validate_matching.R`
  (exit 0) — all 21 radius×wave combinations PASS or PASS_BALANCE_FLAG (the
  three pre-existing widened-caliper combos: 15km-1997, 15km-2013, 5km-2011);
  `documentation/jde_revision/private_B/matching_validation_B2.csv`.
- Power recomputation (prose validation only, no model changes):
  `Rscript --vanilla documentation/jde_revision/private_D/power_check{,2}.R`.
- Paper exports: `Rscript --vanilla paper/export_key_results.R` (exit 0);
  `Rscript --vanilla paper/jde_diagnostics.R` (exit 0).
- Book renders (repo root; `_quarto.yml` `execute: warning: true, error: false`):
  - attempt 1 `quarto render` — FAILED at 09-sensitivity-checks.qmd chunk
    `classification-15km` (missing MICS 2018 branch); chapters index+01–08
    completed (log `private_D/render_D.log`).
  - attempt 2 `quarto render --incremental` — **exit 0**, all 14 files
    (log `render_D2.log`).
  - attempt 3 `quarto render --incremental` — **exit 0**, all 14 files;
    tmap/gtsave path-leak suppressions verified (log `render_D3.log`).
  - attempt 4 `quarto render --incremental` — **exit 0**, all 14 files;
    ch. 09 st_read/units leaks fixed (log `render_D4.log`).
  - attempt 5 `quarto render --incremental` — **exit 0** (final; log
    `render_D5.log`): ch. 01/02 st_read quiet fix; final leak scan clean.
- Post-render verification: `Rscript --vanilla
  documentation/jde_revision/private_D/compare_outputs.R` (writes
  `private_D/postrender_comparison.csv`).

## Per-chapter render status (final render)

All 14 files executed with `eval` per current sources; zero chunk errors
(`error: false` — any error would have stopped the render). Warnings:
citeproc missing keys only (`mapme.biodiversity`; `austin2009`, `ho2007`;
`2002`, `2010`; `chung2018`, `deaton1985`, `keele2010`, `rosenbaum2002`) —
references.bib gaps for Assignment E. Package-version, value-label
(`hv015`/`hv025` conflict) and one VCOV non-positive-semidefinite warning are
as validated in C; documented here and in chapter outputs.

## Rename map (child-health withdrawal, 2026-12-06)

| Old | New |
|---|---|
| 08-child-health-outcomes.qmd | deleted |
| 09-household-deplacement-outcomes.qmd | 08-household-deplacement-outcomes.qmd |
| 10-sensitivity-checks.qmd | 09-sensitivity-checks.qmd |
| 11-puissance-test.qmd | 10-puissance-test.qmd |
| 12-conclusion.qmd | 11-conclusion.qmd |
| 13-references.qmd | 12-references.qmd |

Active cross-references updated ("chapitre 10"→09 in 05/07; utility
comments in `utils/{pa_permanent_scenario,spei_precompute_15km,
treatment_classification_robustness,jde_matching_refresh}.R`); historical
one-off drivers (`run_assignment_C5a.R`, `validate_assignment_C4.R`,
`jde_regenerate_15km_2018.R`) and dated audits intentionally keep old
references. Dated decision recorded in
`implementation_protocol_jde_v2.md` §Frozen methodological decisions →
"Dated revision decisions"; frozen executed specification manifest untouched.

## Commits

1. `1dd5f54` — remove child-health chapter, renumber 09–12, update
   `_quarto.yml` + cross-references, protocol decision record.
2. `0054635` — drop obsolete rendered pages from `docs/` (child-health page
   and its figure assets; old-name pages).
3. `6dd6124` — sensitivity chapter: remove legacy 5/15 km H2 signed-z and H3
   subgroup sections (508 lines); keep H1 arms, C5a CiC, shared prep chunks;
   correct pre-trend wording; retitle retained CiC subsection.
4. `4b68a29` — power chapter stale quantities corrected from a standalone
   recomputation of its own code (staggered +9.0 (4.2); staggered H2 +0.017
   (0.011), MDE 0.031; ICC 0.42; ~26 hh/cluster; DE ~13; 5,607 treated
   households / 192 treated cluster-waves; z range/IQR).
5. `247a51f` — `paper/export_key_results.R` (scripted
   `jde_key_results.csv` from validated C exports, schema preserved,
   staggered rows corrected) + `jde_diagnostics.R` rerun on final inputs
   (2018 retention row = validated corrected cache 10,568/996/0.018;
   design-robustness values unchanged).
6. `f9f0a62` — fix 15 km household-count chunk: MICS 2018 branch (was a
   render blocker).
7. `f77a9bf` — suppress console messages leaking local absolute paths
   (tmap_save, gtsave/webshot2, st_read, units startup) in ch. 01/04/09.
8. `76a7449` — ch. 01/02 st_read quiet fix + regenerated public outputs
   from render attempt 4 (`docs/`, `output/`, `paper/`, `plots/QQplots_*`).
   NOTE: the attempt-4 `docs/01-treatment-assignation.html` and
   `docs/02-spatial-covariates.html` blobs in this commit still contained
   the st_read absolute-path leak; superseded in the same session by the
   attempt-5 outputs in `51d048d`. Current HEAD is clean; the two
   historical blobs remain in local Git history only (nothing pushed).
   Removing them would require a history rewrite, which is out of scope —
   flag for the author before any push/publication of this branch.
9. `51d048d` — final regenerated public outputs (render attempt 5, exit 0):
   full leak-free book under renumbered chapter names; search index clean.

## Numerical comparison (post-render vs validated baseline)

Tool: `private_D/compare_outputs.R` (numeric, tol 1e-8, key/value columns;
`private_D/postrender_comparison.csv`).

- 62/66 `output/*.csv` identical to the validated C exports, including all
  principal values (13.054/6.166; 9.003/4.228; 5,130/187; 11,214/437), all
  H2/H3, BH families, migration MHT, radius comparisons.
- `obs_by_year.csv`: 2018 row refreshed to the validated corrected MICS cache
  (12,889 rural completed; 10,568 eligible; 996 treated; 1,992 matched) —
  this book-generated export had been stale since before the 2018 cache
  correction; the refresh is the expected, validated state.
- `h3_c4_validation.csv`: five assertion rows appended by the historical
  `run_assignment_C4.R` driver are not regenerated at render (core 22 checks
  identical). Rows preserved in Git history and in
  `private_D/baseline_snapshot/`.
- `table_demo_climate.csv`, `table_geo.csv`: line-ending-only (CRLF→LF).

## Cache and regeneration decisions

- No genetic matching re-run: caches validated compatible (see validator
  above); `05-matching.qmd` reuses `matching_result_<year>.rds` /
  `data_matched_<year>.rds`; outcome/metadata reattached via loaders
  (`jde_matched_weights.R`, `jde_attach_wealth.R`), so no stale matched
  outcomes.
- No spatial re-extraction: consolidated products read from
  `data/derived/` and `data/derived_robustness/` per chapter documentation;
  expensive blocks remain `eval: false`.
- Cold-generation documentation: dependency order and licensed-input
  prerequisites are in `documentation/jde_revision/provenance_D.md`.
- `_quarto.yml` `warning` changed false→true (surfacing warnings per
  protocol); `error: false` retained (execution stops on error). R/Quarto
  package environment unchanged.

## Output inventory (published)

`docs/` — 14 HTML pages under new chapter names + `search.json`,
`sitemap.xml`, `site_libs/`, per-chapter `*_files/figure-html/` assets.
Privacy scan (final): no local absolute paths, no household identifiers,
no individual coordinates, no secrets in published HTML, search index or
staged outputs; three path-leak classes were found and fixed at source.

## Warnings and notes for E

- Citeproc missing keys listed above (references.bib).
- Stale static figures in `paper/figures/` with no active book consumers:
  `distr_wi.png`, `distr_zs.png`, "Distribution of the rural wealth index
  (percentile).png", "Distribution of the wealth index zscore (percentile).png"
  (absolute-z era), `fig-haz-2x2.png`, `fig-mort-2x2.png` (child health) —
  candidate for removal/regeneration in E.
- `jde_design_robustness.csv` includes the "Common treated-PA support" row —
  exploratory label only; must not become a headline restriction.
- `jde_key_results.csv` staggered rows changed (10.31→9.00 wealth;
  0.0235→0.0165 signed-z) — supplement tables referencing them must be
  reconciled in E.

## Blockers

None outstanding. Full render completed and verified; no partial render.

## Resumption commands (if needed)

- Re-render book: `quarto render` (or `--incremental`) from repo root;
  logs to `documentation/jde_revision/private_D/`.
- Re-verify caches: `Rscript --vanilla utils/jde_validate_matching.R`.
- Re-verify outputs vs baseline:
  `Rscript --vanilla documentation/jde_revision/private_D/compare_outputs.R`.

Assignment E is NOT authorized by this handover (per assignment boundary).
