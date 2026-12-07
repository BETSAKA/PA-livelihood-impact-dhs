# Socioeconomic Impacts of Terrestrial Protected Areas in Madagascar (2008–2021)

Replication package and analytical Quarto book for the BETSAKA study evaluating the socioeconomic impacts of Madagascar's post-2008 terrestrial protected-area (PA) expansion on neighboring rural households using seven national household surveys (DHS 1997, 2008, 2021; MIS 2011, 2013, 2016; MICS 2018).

- **Published book:** <https://betsaka.github.io/PA-livelihood-impact-dhs/>
- **Pre-Analysis Plan:** [`pre-analysis_plan/PAP.pdf`](pre-analysis_plan/PAP.pdf)
- **Specification registry:** [`output/specification_manifest.csv`](output/specification_manifest.csv)

---

## Repository structure

| Path | Role |
|---|---|
| `_quarto.yml`, `index.qmd`, `01`–`13.qmd` | Self-contained Quarto book chapters covering PA treatment assignment & legal dating (`01`), spatial covariates (`02`), SPEI-12 climate (`03`), wealth indices (`04`), consolidation (`05`), 1:1 genetic matching (`06`), descriptive statistics (`07`), main H1/H2/H3 estimations (`08`), exploratory migration outcomes (`09`), sensitivity checks (`10`), power analysis (`11`), conclusion (`12`), and references (`13`). |
| `utils/` | Reusable, purpose-named R helper scripts grouped by analytical stage (`pa_*`, `spatial_*`, `data_*`, `wealth_*`, `matching_*`, `weights_*`, `estimation_*`, `migration_*`, plus `test_weights_load_matched.R`). |
| `output/` | Canonical aggregate CSV exports and figures organized into five clear subfolders (`descriptive/`, `main_results/`, `sensitivity/`, `migration/`, `diagnostics/`) plus [`output/specification_manifest.csv`](output/specification_manifest.csv). Contains **no** household microdata or cluster GPS coordinates. |
| `paper/` | Manuscript (`manuscript.qmd`), supplementary material (`supplementary_material.qmd`), paper diagnostic scripts (`export_key_results.R`, `design_diagnostics.R`), bibliography (`references.bib`), and aggregate-only display inputs (`tables/`, `figures/`). |
| `pre-analysis_plan/` | Original Pre-Analysis Plan (PDF and source). |
| `docs/` | Rendered HTML Quarto book for GitHub Pages. |
| `data/` *(gitignored, local only)* | Licensed raw DHS/MICS microdata & GPS files (`data/raw/`) and locally generated derived caches (`data/derived/`, `data/derived_robustness/`, `data/PA_creation/`). **Never committed to Git.** |

---

## Three ways to use this repository

### 1. Inspect aggregate results without restricted data
All finalized aggregate estimation tables, sample counts, balance diagnostics, and sensitivity results are publicly available in [`output/`](output/) and indexed in [`output/specification_manifest.csv`](output/specification_manifest.csv).

You can also run the lightweight synthetic unit test for the matching-weights loader with no licensed data:

```bash
Rscript --vanilla utils/test_weights_load_matched.R
```

### 2. Standard cached book render (requires authorized `data/` inputs)
Once licensed raw DHS/MICS files (`data/raw/`) and precomputed spatial/SPEI/matching caches (`data/derived/`, `data/derived_robustness/`, `data/PA_creation/`) are placed locally, render the full Quarto book from the project root:

```bash
quarto render
```

- `_quarto.yml` enforces `execute: warning: true, error: false` (fail-fast on errors; warnings preserved).
- Chapters `02`, `03`, `04`, `06`, and `10` validate and read precomputed spatial, SPEI-12, wealth-reconstruction, and 1:1 genetic-matching caches rather than repeating multi-hour geospatial downloads or genetic optimizations on every render.
- To refresh the paper's key summary CSV from canonical `output/` exports:

```bash
Rscript --vanilla paper/export_key_results.R
```

### 3. Full cold reproduction from raw licensed inputs
Cold reproduction requires obtaining licensed survey microdata and GPS shapefiles directly from the data custodians (redistribution is prohibited):

1. **DHS Program** (<https://dhsprogram.com/>): Madagascar standard DHS 1997 (`MDHR31DT`, `MDIR31DT`, `MDBR31DT`, `MDPR31DT`, GPS), DHS 2008–09 (`MDHR51DT`, `MDIR51DT`, `MDBR51DT`, `MDPR51DT`, GPS), DHS 2021 (`MDHR81DT`, `MDIR81DT`, `MDBR81DT`, `MDPR81DT`, GPS), and MIS 2011 (`MDHR61DT`), 2013 (`MDHR6ADT`), 2016 (`MDHR71DT`) with corresponding cluster GPS files. Place under `data/raw/dhs/`.
2. **UNICEF MICS** (<https://mics.unicef.org/>): Madagascar MICS 2018 household (`hh.sav`), household members (`hl.sav`), women (`wm.sav`), birth history (`bh.sav`), and cluster GPS shapefile (`MadagascarMICS2018GPS.shp`). Place under `data/raw/mics/2018/`. *(Completed interviews are restricted to `HH46 == 1` via `utils/data_validate_upstream.R`.)*
3. **Open spatial & protected-area inputs:** World Database on Protected Areas (WDPA) / SAPM boundaries and curated dynamic PA polygons (`data/PA_creation/dynamic_wdpa.gpkg`, `data/PA_creation/wdpa_data/dynamic_wdpa_metadata.csv`), Madagascar GADM boundaries (`data/raw/gadm/`), and environmental rasters via `mapme.biodiversity` (WorldClim monthly climate, Global Forest Watch, NASA SRTM, WorldPop, Nelson travel time).

Once raw inputs are in place, the cold-generation chain proceeds in order:

1. **PA legal chronology & 10 km cluster classification:** render `01-treatment-assignment.qmd` (uses `utils/pa_legal_dates.R` and `utils/pa_iucn_categories.R`).
2. **Spatial covariates & SPEI-12 (multi-hour compute):** run the `mapme.biodiversity` extraction documented in `02-spatial-covariates.qmd`, then compute annual SPEI-12 caches via:
   - `Rscript --vanilla utils/spatial_compute_spei_10km.R` (10 km primary buffer)
   - `Rscript --vanilla utils/spatial_compute_spei_15km.R` (15 km sensitivity buffer; long-format extraction)
   - 5 km SPEI-12 documentary chunk in `10-sensitivity-checks.qmd`.
3. **Alternative wealth indices (within-wave rural PCA & pooled fixed-scale indices):**
   - `Rscript --vanilla utils/wealth_generate_all.R` (orchestrates `utils/wealth_build_rural_pca.R` and `utils/wealth_build_pooled_index.R`), then render `04-wealth-indices.qmd` and `05-variable-consolidation.qmd`.
4. **1:1 genetic matching across all 21 radius × wave cells (10/5/15 km × 7 waves):**
   - `Rscript --vanilla utils/matching_refresh_caches.R status` (or `verify` / `match <arm>`), built on `utils/matching_genetic.R` (seeded, deterministic two-step `genoud` + greedy Mahalanobis matching).
5. **Full analytical book render:** `quarto render` (chapters `06`–`13`, writing canonical exports to `output/` and rendered HTML to `docs/`).

---

## Utility reference (`utils/`)

- **Protected areas & geography:** `pa_iucn_categories.R`, `pa_legal_dates.R`, `pa_permanent_decree_scenario.R`, `spatial_classify_radii.R`, `spatial_compute_spei_10km.R`, `spatial_compute_spei_15km.R`
- **Data preparation & wealth:** `data_validate_upstream.R`, `data_extract_household_head.R`, `data_consolidate_radii.R`, `wealth_build_rural_pca.R`, `wealth_build_pooled_index.R`, `wealth_generate_all.R`, `wealth_attach_scores.R`
- **Matching & weighting:** `matching_genetic.R`, `matching_refresh_caches.R`, `weights_fractional.R`, `weights_entropy_calibration.R`, `weights_load_matched.R`, `test_weights_load_matched.R`
- **Estimation & migration:** `estimation_h3_heterogeneity.R`, `estimation_secondary_mht.R`, `migration_build_outcomes.R`, `migration_estimate_models.R`

---

## Data privacy & software environment

- **No restricted data in Git:** Licensed household microdata, household IDs, cluster GPS coordinates, and serialized R model/plot objects embedding raw household frames are excluded from version control.
- **Reference environment:** R 4.5.1 (Windows x64) and Quarto 1.9.37 (full package versions recorded in `output/diagnostics/r_package_versions_h3.csv` and `output/diagnostics/r_package_versions_sensitivity.csv`).
