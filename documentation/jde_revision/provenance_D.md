# Provenance manifest — Assignment D (2026-12-06)

Nonconfidential provenance for the reproduction book and generated public outputs
after the Assignment D render. Restricted inputs (raw DHS/MICS survey files, the
household wealth-score CSV, geospatial extracts requiring licensed access) are
documented by name and role only; they are never committed or published.

## Environment (unchanged during D)

- OS: Windows 10/11 x64; R 4.5.1 (ucrt); Quarto 1.9.37; packages unchanged
  (no upgrades, no lockfile changes) — per protocol.
- Numerical parallelism: ≤ 2 workers; book render single quarto process with
  per-chapter R child processes.

## Book render

- Command: `quarto render` from repo root (attempts 1–2), then
  `quarto render --incremental` (attempts 3–4); `_quarto.yml` sets
  `execute: warning: true, error: false` (errors stop the render; warnings preserved).
- Logs: `documentation/jde_revision/private_D/render_D*.log`; final exit code 0.
- Output: `docs/` (GitHub Pages book, tracked) — 14 HTML pages:
  index, 01–07, 08-household-deplacement-outcomes, 09-sensitivity-checks,
  10-puissance-test, 11-conclusion, 12-references, plus search.json, sitemap.xml,
  site_libs/.

## Dependency order (executable path)

1. `01-treatment-assignation.qmd` — reads raw DHS/MICS GPS shapefiles
   (`data/raw/dhs/DHS_<year>/...FL/*.shp`, `data/raw/mics/2018/GPS Datasets/...`),
   legal registry (`data/legal_texts.rds`, YAML amendment register), and
   `data/PA_creation/wdpa_data/dynamic_wdpa_metadata.csv` + `dynamic_pa_fixed_last.gpkg`
   (products of the *Dynamic conservation boundaries* reconstruction; how to
   obtain: public data repository cited in chapter 01 [@Bedecarrats2026]).
   Writes cluster classifications `data/derived/cluster_treatment_classification_*.csv`,
   `utils/pa_legal_dates.R` exports, and the treatment-date register.
2. `02-spatial-covariates.qmd`, `02bis-spei-calculation.qmd` — static covariates
   (treecover/slope/elevation/population/traveltime) and SPEI. Expensive
   mapme.biodiversity extractions are NOT re-run at render (documented,
   `eval: false` blocks); consolidated products are read from
   `data/derived/spatial_covars_staggered.rds` and
   `data/derived_robustness/spatial_covars_spei_staggered_{5km,15km}.rds`
   (15 km SPEI precomputed by `utils/spei_precompute_15km.R`).
3. `03-wealth-index-simplified.qmd`, `04-variable-consolidation.qmd` — wealth
   centiles (national official-score construction + PAP-oriented centiles) and
   household consolidation; requires authorized raw survey data and the
   restricted WI_03 score export (regenerable per Assignment A chain
   documented in `documentation/jde_revision/wealth_generation_A.md`).
4. `05-matching.qmd` — genetic matching v2 (`utils/matching_v2.R`, seeded
   20260301+year); caches in `data/derived/matching_result_<year>.rds`,
   `data_matched_<year>.rds` (+ `_5km`, `_15km` in `data/derived_robustness/`,
   `data/derived_robustness/data_matched_genmatch_default_<year>.rds`).
   Weighting variants via `utils/jde_matched_weights.R` (deterministic;
   fractional + approximate entropy calibration from
   `utils/fractional_matching_weights.R`, `utils/entropy_calibration_functions.R`).
   Cache validity (keys, covariates, classification, settings, seed, weights)
   re-verified 2026-12-06 with `utils/jde_validate_matching.R`: all 21
   radius×wave combos PASS / PASS_BALANCE_FLAG (3 known widened-caliper combos).
5. `06-descriptive.qmd`, `07-estimation_staggered.qmd` — descriptive tables and
   all frozen C specifications (C01–C18 endpoint/staggered families);
   aggregation helpers `utils/jde_h3_C4.R`, `utils/jde_secondary_bh_C4.R`.
6. `08-household-deplacement-outcomes.qmd` — C5b-1/C5b-2 migration analyses
   (`utils/jde_migration_*.R`).
7. `09-sensitivity-checks.qmd` — 5/15 km radius arms (matching consumed from
   caches; spatial products restored, no re-extraction), GenMatch-default
   variant, alternative counterfactuals, frozen multiple-testing families,
   pseudo-panel, Rosenbaum, sex/age/rainfall heterogeneity, permanent-decree
   scenario (`utils/pa_permanent_scenario.R`).
8. `10-puissance-test.qmd` — power/MDE on the final matched sample.
9. Paper exports: `paper/export_key_results.R` (writes
   `paper/tables/jde_key_results.csv` from validated `output/*.csv`),
   `paper/jde_diagnostics.R` (retention/design-robustness/overlap from
   `data/derived/` caches).

## Output identity

- All 66 `output/*.csv` regenerated at render and compared file-by-file to the
  pre-render validated snapshot (`documentation/jde_revision/private_D/baseline_snapshot/`):
  62 identical numerically (tolerance 1e-8); 4 explainable differences
  (see `private_D/postrender_comparison.csv` and handover_D.md §numerical).
- Principal verified values: H1 endpoint 13.054 (SE 6.166), n 5,130, 187
  clusters (C01); staggered 9.003 (SE 4.228), n 11,214, 437 clusters (C03);
  H2 signed-z endpoint 0.0339 (0.0171); H2 signed-z staggered 0.0165 (0.0109);
  MICS 2018 corrected counts 12,889 rural completed / 10,568 eligible / 996
  treated / 1,992 matched.
- Commit at render: see handover_D.md; CSV checksums in
  `private_D/baseline_snapshot/sha256_output_csv.txt` (baseline) — post-render
  identities are compared numerically, not by hash.

## Known render warnings (nonblocking, recorded for E)

- Citeproc missing keys: `mapme.biodiversity` (index), `austin2009`, `ho2007`
  (05), `2002`, `2010` (02bis/09), `chung2018`, `deaton1985`, `keele2010`,
  `rosenbaum2002` (09).
- Suppressed at source during D (path-privacy): tmap_save and
  gtsave/webshot2 console messages, st_read verbose data-source lines,
  units/udunits startup message.
