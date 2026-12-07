# Repository Simplification & Public-Release Cleanup Proposal — Assignment E1a

**Date:** 2026-12-07  
**Branch / Base HEAD:** `jde-submission-revision` (`d02c75a`)  
**Companion inventory:** `documentation/jde_revision/repository_inventory.csv`  
**Status:** Read-only proposal — **awaiting explicit author approval before any files are moved, renamed, archived, or removed in E1b.**

---

## 1. Executive Summary & Critical Findings

At HEAD, the repository tracks **812 files** across Git and Git LFS (plus untracked local caches in `data/` and `documentation/`). The E1a dependency and deep recursive privacy audit uncovered **three high-priority issues** that govern the cleanup:

1. **CRITICAL PRIVACY / DATA-RELEASE BLOCKER — 15 tracked files embed restricted DHS/MICS household microdata and/or cluster GPS coordinates:**
   - **6 tracked LFS `.rds` files inside `paper/`** (newly discovered by E1a’s deep environment scan; not caught in E0):
     - `paper/figures/h3_2x2_plot.rds` (6.82 MB) — embeds `11,214 × 82`, `5,130 × 83`, and `2,742 × 83` household microdata frames (`DHSYEAR, hv001, hv002, whhid, hv271, ...`) inside `ggplot2` layer closure environments (`user_env`).
     - `paper/figures/h3_event_study_plot.rds` (15.41 MB) — embeds up to `11,214 × 100` household microdata frames inside layer closure environments.
     - `paper/figures/jde_overlap.rds` (4.79 MB) — embeds the full `55,554 × 83` rural DHS/MICS household dataset directly in `root@data` (unused by manuscript/supplement, which read the PNG).
     - `paper/tables/did2s_es_2yr.rds` (2.71 MB) and `paper/tables/did2s_es_2yr_zscore.rds` (2.71 MB) — raw `fixest` model objects embedding `11,214 × 80` and `7,948 × 80` household microdata frames inside `fml_no_xpd@.Environment` (zero active consumers).
     - `paper/tables/jde_design_models.rds` (7.94 MB) — raw `fixest` list embedding `22,999 × 85` and `5,130 × 87` household microdata frames inside `vcov@.Environment` (zero active consumers).
   - **9 tracked files inside `Presentation/wcere_conference/`** (already present on `origin/main`; >540 MB of Git LFS):
     - `images/spatial_covars_staggered.rds` (266.1 MB, `3,175 × 30` `sf` table with `DHSID, DHSCLUST, LATNUM, LONGNUM, ALT_GPS, geometry`).
     - `tables/cal_spei.rds` (274.0 MB, `3,175 × 32` table with `DHSID, DHSCLUST, LATNUM, LONGNUM, ALT_GPS, geometry, lat`).
     - `images/cluster_treatment_classification_staggered.csv` and `tables/cluster_treatment_classification_staggered.csv` (3,176 rows each with `DHSYEAR, DHSCLUST, geometry`).
     - `tables/{did2s_es_2yr,did2s_es_2yr_zscore,did2s_static,did2s_static_WI,did2s_static_zscore}.rds` (1.3–1.5 MB each, embedding `14,128 × 41` household + GPS frames).
   - *(All 72 files in `output/`, all other 12 `.rds` files in `paper/tables/`, all other 7 `.rds` files in `paper/figures/`, and all 14 HTML pages in `docs/` were scanned and verified **clean** of microdata, coordinates, and local paths.)*

2. **Public naming policy — complete removal of `"jde"` / `"JDE"` from public filenames and public code:**
   - Currently **65 tracked paths** contain `jde` (`32` in `documentation/jde_revision/`, `19` in `utils/`, `14` in `paper/`), plus internal `jde_*` symbol names in active chapters (`03`, `04`, `05`, `07`, `08`, `09`).
   - E1b will rename all active utilities, paper sources, and paper tables/figures to stable, **purpose-based names** (zero `"jde"`/`"JDE"` anywhere in public filenames, code, or prose) while preserving exact numerical invariance.

3. **High-leverage complexity & bloat reduction with minimal churn:**
   - Removing `Presentation/` (158 files, 605 MB incl. >540 MB LFS), `Presentation_backup/` (103 files, 14.5 MB including nested `.git_backup`), `paper/.quarto/` (52 cached Typst files), `plots/` (35 unreferenced side-effect QQ-plots, 5.5 MB), `PA_creation.zip` (14.0 MB unused zip), 6 microdata-bearing `.rds` files in `paper/` (40.4 MB), 6 stale pre-A–D paper renders (15.9 MB), legacy root clutter (`main.qmd`, `pa_sf.csv`, `Rplot.jpeg`, `PA_creation.qmd`, `stat_desc_wealth_index.qmd`, `balance_long_*.csv`), legacy paper drafts, `.posit/assistant/settings.json`, and 17 one-off A–C agent drivers/validators trims the tracked tree from **812 files to ~370 clean public files** and eliminates **~700 MB** of LFS/binary bloat without breaking a single cached render or cold-generation path.

---

## 2. Proposed Target Public Repository Tree

Minimal, flat, reader-facing layout preserving `_quarto.yml` chapter structure, GitHub Pages (`docs/`), and every active or cold-generation dependency:

```text
PA-livelihood-impact-dhs/
├── README.md                          # Expanded project guide: cached render vs cold reproduction & DHS/MICS access
├── _quarto.yml                        # Book configuration (13 chapters; execute: warning: true, error: false)
├── PA-livelihood-impact-dhs.Rproj
├── .gitignore                         # Excludes data/, documentation/private*, paper/.quarto/, plots/, .posit/, *.md scratch
├── .gitattributes                     # Clean LFS rules (no Presentation paths) + LibrePaper rules (if retained)
├── references.bib                     # Main book bibliography (Zotero local file={...} paths stripped)
├── index.qmd
├── 01-treatment-assignation.qmd       # Active chapters (all sf::st_read(..., quiet = TRUE))
├── 02-spatial-covariates.qmd
├── 02bis-spei-calculation.qmd
├── 03-wealth-index-simplified.qmd
├── 04-variable-consolidation.qmd
├── 05-matching.qmd                    # No longer writes balance_long_*.csv to project root
├── 06-descriptive.qmd
├── 07-estimation_staggered.qmd        # No longer writes raw fixest / microdata-bearing ggplot RDS to paper/
├── 08-household-deplacement-outcomes.qmd
├── 09-sensitivity-checks.qmd          # No longer writes unreferenced plots/QQplots_* PNGs
├── 10-puissance-test.qmd
├── 11-conclusion.qmd
├── 12-references.qmd
├── utils/                             # 21 clean, purpose-named R helpers (zero 'jde' or assignment IDs)
│   ├── iucn_sets.R
│   ├── pa_legal_dates.R
│   ├── upstream_checks.R              # renamed from jde_upstream_checks.R
│   ├── household_metadata.R           # renamed from jde_household_metadata.R
│   ├── wealth_attach.R                # renamed from jde_attach_wealth.R
│   ├── wealth_generate.R              # renamed from jde_generate_wealth.R (cold gen)
│   ├── wealth/
│   │   ├── historical_corrected.R     # cold gen (WI_02)
│   │   └── pooled_WI03.R              # cold gen (WI_03)
│   ├── spei_precompute.R              # cold gen (10 km SPEI-12)
│   ├── spei_precompute_15km.R         # cold gen (15 km SPEI-12)
│   ├── consolidate_radii.R            # renamed from jde_consolidate_radii.R
│   ├── treatment_classification_robustness.R
│   ├── matching_v2.R                  # validated PAP 1:1 genetic matching solver
│   ├── matching_refresh.R             # renamed from jde_matching_refresh.R (cold gen / cache verification)
│   ├── fractional_matching_weights.R
│   ├── entropy_calibration_functions.R
│   ├── matched_weights.R              # renamed from jde_matched_weights.R
│   ├── test_matched_weights.R         # renamed from jde_test_matched_weights.R (fast synthetic unit test)
│   ├── h3_heterogeneity.R             # renamed from jde_h3_C4.R (microdata-free plot export)
│   ├── secondary_multiple_testing.R   # renamed from jde_secondary_bh_C4.R
│   ├── migration_outcomes.R           # renamed from jde_migration_helpers.R
│   ├── migration_estimation.R         # renamed from jde_migration_estimation.R
│   └── pa_permanent_scenario.R
├── data/                              # Gitignored locally; exact folder layout & licensed-access steps in README.md
├── output/                            # 72 canonical aggregate CSV/PNG exports (filenames preserved untouched)
├── paper/                             # Clean single manuscript + supplement + clean aggregate displays
│   ├── manuscript.qmd                 # renamed from manuscript_jde.qmd (prose updated in E5)
│   ├── supplementary_material.qmd     # renamed from supplementary_material_jde.qmd (prose updated in E6)
│   ├── export_key_results.R           # writes paper/tables/key_results.csv from output/
│   ├── design_diagnostics.R           # renamed from jde_diagnostics.R (no microdata RDS writes)
│   ├── references.bib                 # Zotero local file={...} paths stripped
│   ├── chicago-author-date.csl
│   ├── figures/                       # Clean PNGs, microdata-free RDS, PA trend scripts (pruned further in E4)
│   └── tables/                        # Clean aggregate CSVs, gt/tinytable RDS, TEX (zero microdata RDS)
├── pre-analysis_plan/                 # Original PAP PDF & source preserved for transparency
├── documentation/                     # Concise public methodological provenance ONLY (zero 'jde')
│   ├── specification_manifest.csv     # promoted from documentation/jde_revision/specification_manifest_C.csv
│   └── reproduction_provenance.md     # promoted/cleaned from provenance_D.md (no private paths or 'jde' refs)
└── docs/                              # Rendered Quarto HTML book for GitHub Pages
```

---

## 3. Exact Move, Rename, Archive, and Exclusion Plan

### 3.1 Rename / Consolidate (Active Public Files — Removing `"jde"` & Assignment IDs)

| Current path | Proposed path | Active consumers to update | Invariance / safety note |
|---|---|---|---|
| `utils/jde_upstream_checks.R` | `utils/upstream_checks.R` | `03`, `04` | Rename file & symbols (`jde_*` → clean prefix); zero logic change |
| `utils/jde_attach_wealth.R` | `utils/wealth_attach.R` | `03` | Rename file & symbols; zero logic change |
| `utils/jde_generate_wealth.R` | `utils/wealth_generate.R` | `03` (cold path) | Preserves `utils/wealth/{historical_corrected,pooled_WI03}.R` chain |
| `utils/jde_household_metadata.R` | `utils/household_metadata.R` | `03` | Rename file & symbols; zero logic change |
| `utils/jde_consolidate_radii.R` | `utils/consolidate_radii.R` | `04` | Rename file & symbols; zero logic change |
| `utils/jde_matched_weights.R` | `utils/matched_weights.R` | `05`, `07`, `09`, `utils/migration_outcomes.R`, `utils/test_matched_weights.R` | Rename `jde_*` helpers; verify exact numerical invariance via `test_matched_weights.R` |
| `utils/jde_test_matched_weights.R` | `utils/test_matched_weights.R` | Manual / CI regression test | Runs in <2 s on synthetic data; no DHS inputs needed |
| `utils/jde_matching_refresh.R` | `utils/matching_refresh.R` | Cold matching reproduction | Parameterize validation output dir away from `documentation/jde_revision/private_B/` |
| `utils/jde_h3_C4.R` | `utils/h3_heterogeneity.R` | `07` | Rename + fix `h3_*_plot` saving so no closure microdata is serialized into `paper/figures/` |
| `utils/jde_secondary_bh_C4.R` | `utils/secondary_multiple_testing.R` | `utils/h3_heterogeneity.R` | Rename; exact same BH outputs to `output/` and `paper/tables/` |
| `utils/jde_migration_helpers.R` | `utils/migration_outcomes.R` | `08`, `utils/migration_estimation.R` | Rename file and `JDE_*` constants |
| `utils/jde_migration_estimation.R` | `utils/migration_estimation.R` | `08` | Rename file and symbols; zero logic change |
| `paper/manuscript_jde.qmd` | `paper/manuscript.qmd` | E3–E5 manuscript build | Replaces legacy pre-revision `paper/manuscript.qmd` (archived first) |
| `paper/supplementary_material_jde.qmd` | `paper/supplementary_material.qmd` | E3–E6 supplement build | Replaces legacy `paper/supplementary_material.qmd` (archived first) |
| `paper/jde_diagnostics.R` | `paper/design_diagnostics.R` | Paper diagnostics | Remove `saveRDS()` microdata writes; output `propensity_overlap.png`, `design_robustness.csv`, `matching_retention.csv` |
| `paper/tables/jde_key_results.csv` | `paper/tables/key_results.csv` | `paper/export_key_results.R`, `paper/supplementary_material.qmd` | Update writer & reader paths |
| `paper/tables/jde_design_robustness.csv` | `paper/tables/design_robustness.csv` | `paper/manuscript.qmd`, `paper/supplementary_material.qmd` | Update reader paths (reconciled with `output/` in E4) |
| `paper/tables/jde_matching_retention.csv` | `paper/tables/matching_retention.csv` | `paper/supplementary_material.qmd` | Update reader paths |
| `paper/figures/jde_overlap.png` | `paper/figures/propensity_overlap.png` | `paper/supplementary_material.qmd` | Update image link |
| `documentation/jde_revision/specification_manifest_C.csv` | `documentation/specification_manifest.csv` | Public methodological provenance | Clean copy/move into reader-facing `documentation/` |
| `documentation/jde_revision/provenance_D.md` | `documentation/reproduction_provenance.md` | Public methodological provenance | Scrub any `"jde"`/internal branch refs; keep exact pipeline provenance |

*(Also scrub minor `"jde"` comments in `utils/fractional_matching_weights.R`, `utils/wealth/historical_corrected.R`, `03`–`09` prose/comments, and strip Zotero `file = {...}` local paths from `references.bib` and `paper/references.bib`.)*

### 3.2 Exclude from Public Version (Privacy Blockers & Tracked Operational Caches)

| Path(s) | Count / Size | Reason | Exact E1b action |
|---|---|---|---|
| `Presentation/wcere_conference/` & `Presentation/wcre_conference/` | 158 files (605.1 MB) | **CRITICAL BLOCKER:** 9 files embed licensed DHS/MICS cluster GPS (`LATNUM`, `LONGNUM`, `geometry`) and/or `14,128 × 41` household microdata | Remove from public Git tree (`git rm -r`), remove LFS lines from `.gitattributes`, archive offline; separate author decision on `origin/main` history purge |
| `paper/tables/did2s_es_2yr.rds`, `did2s_es_2yr_zscore.rds`, `jde_design_models.rds` | 3 files (13.4 MB LFS) | **CRITICAL BLOCKER:** Raw `fixest` objects embed `11,214 × 80` and `22,999 × 85` DHS/MICS household microdata; **zero active consumers** | `git rm` from public repo; remove `saveRDS(did2s_es_2yr, ...)` in `07` and `saveRDS(models, ...)` in `design_diagnostics.R` |
| `paper/figures/jde_overlap.rds` | 1 file (4.8 MB LFS) | **CRITICAL BLOCKER:** Embeds `55,554 × 83` full rural household microdata in `root@data`; **zero active consumers** (supplement uses PNG) | `git rm` from public repo; remove `saveRDS(p_overlap, ...)` in `design_diagnostics.R` |
| `paper/figures/h3_2x2_plot.rds`, `paper/figures/h3_event_study_plot.rds` | 2 files (22.2 MB LFS) | **CRITICAL BLOCKER:** Embed `11,214 × 100` household microdata inside `ggplot` closure `user_env` | Fix `utils/h3_heterogeneity.R` to construct plots in an empty/clean environment from the tiny aggregate summary data frames only (or save PNGs directly); verify 0 embedded microdata via recursive scan |
| `paper/.quarto/` | 52 tracked files | Quarto/Typst local package cache | `git rm -r --cached paper/.quarto/`; add `paper/.quarto/` to `.gitignore` |
| `.posit/assistant/settings.json` | 1 file | Personal IDE permission config | `git rm --cached`; add `.posit/` to `.gitignore` |
| `utils/sync_s3.R` | 1 file | Personal SSPCloud S3 bucket helper (author's personal bucket) | Move to private archive; remove from public `utils/` |
| `data/*`, `documentation/jde_revision/{private_*,agent_progress,discussion_archive,...}`, `documentation/*` (untracked), `AGENTS.md`, `conversation-export.md`, `plan-*.md`, `Todo` | All already gitignored | Restricted raw/derived microdata, local paths, private agent logs, host IPs | Keep excluded via `.gitignore`; document `data/` access in `README.md` |

### 3.3 Archive Outside Reader-Facing Structure (Recoverable Author Archive)

**Proposed recovery policy:** Keep a full, unrewritten local/private backup of the current `jde-submission-revision` history (e.g., local Git tag `archive/pre-E1b-2026-12-07` and/or an offline/private archive directory outside the public Git tree such as `../PA-livelihood-impact-dhs_private_archive/`). That way **nothing is lost**, while the public repository stays clean and `"jde"`-free.

| Items to archive | Count | Rationale |
|---|---|---|
| `utils/jde_run_upstream.R`, `utils/jde_regenerate_15km_2018.R`, `utils/jde_record_upstream_provenance.R`, `utils/jde_validate_{upstream,wealth,matching,weighting}.R` | 7 | One-off Assignment A/B drivers & validators hardcoded to `documentation/jde_revision/private_{A,B}`; cold reproduction is preserved by `03`, `04`, `utils/wealth_generate.R`, `utils/matching_refresh.R`, and `utils/test_matched_weights.R` |
| `utils/check_C3_covariance_C4.R`, `utils/run_assignment_C4.R`, `utils/validate_assignment_C4.R`, `utils/run_assignment_C5a.R`, `utils/validate_migration_C5b_1.R`, `utils/run_c5b_2_{individual,household,h1_sensitivity,mht}.R` | 9 | One-off Assignment C drivers & validators (`run_assignment_C5a.R` still points to pre-renumbering `10-sensitivity-checks.qmd`); chapters `07`, `08`, `09` execute all active models directly and all `output/*.csv` remain preserved |
| `PA_creation.qmd`, `stat_desc_wealth_index.qmd` | 2 | Superseded legacy root QMD notebooks |
| `paper/manuscript.qmd`, `paper/manuscript.typ`, `paper/manuscript_audited.{qmd,docx}`, `paper/supplementary_material.qmd`, `paper/conservation_socioeco_impact_manuscript-1.docx`, `paper/manuscript_files/`, `paper/Abstract.{qmd,pdf}`, `paper/extended_abstract.{qmd,pdf,docx}` (plus ignored `paper/AUDIT_2026-12-02.md`, `paper/WORD_REVIEW_RESPONSE.md`) | 17 tracked + 2 ignored | Superseded pre-revision manuscript drafts, conference abstracts, and internal review notes |
| `Presentation_backup/conference_betsaka/` | 103 | Legacy BETSAKA conference backup containing an embedded `.git_backup` object store and local user paths |
| `documentation/jde_revision/` (30 internal handovers, protocols, manifests, `history_audit/`, `chapter10_C4_multiple_testing_proposed.qmd`) | 30 | Full internal A–E2 revision trail preserved intact in private archive/branch; only clean `specification_manifest.csv` and `reproduction_provenance.md` stay in public `documentation/` |

### 3.4 Remove Obsolete Generated Artifacts

| Item(s) | Count / Size | Provenance & safety check |
|---|---|---|
| `PA_creation.zip` | 1 file (14.0 MB) | Manual upload `d95310a`; zero active consumers (chapters read `data/PA_creation/`) |
| `main.qmd`, `pa_sf.csv`, `Rplot.jpeg` | 3 files | Unused template stub, unreferenced PA dump, accidental R graphics output |
| `balance_long_1997.csv`, `balance_long_2008.csv`, `balance_long_2021.csv` | 3 tracked files | Side-effect root writes from `05-matching.qmd:674-676`; `git rm` and redirect write path inside `05-matching.qmd` to `data/derived/` |
| `plots/QQplots_{1997..2021}/*.png` | 35 files | Unreferenced side-effect PNGs from `09-sensitivity-checks.qmd` (15 km loop overwrites 5 km PNGs); disable disk export or write to `tempdir()` |
| `paper/manuscript_jde.{pdf,docx,html}`, `paper/supplementary_material_jde.{pdf,docx,html}` | 6 files | Stale pre-A–D renders (`2026-12-03`); regenerated cleanly as `paper/manuscript.*` / `paper/supplementary_material.*` in E5/E6 |
| *(Defer to E4 unless author prefers now)* `paper/figures/{fig-haz-2x2,fig-mort-2x2,fig-migrant-2x2,distr_wi,distr_zs}.png` | 5 files | Withdrawn child-health & stale pre-revision displays still linked inside current `manuscript_jde.qmd` / `supplementary_material_jde.qmd`; removing in E4/E5 avoids broken image links before prose update |

---

## 4. Cold-Generation Dependency Verification & Expected Reproduction Impact

Every cold-generation link was traced before recommending any move:

- **Standard cached render (`quarto render`):**
  - Requires authorized local caches in `data/derived/` (and raw DHS/MICS in `data/raw/` for chapters `01` and `08`) plus active `utils/*.R`.
  - **Expected numerical impact of E1b:** **Zero.** All 66 `output/*.csv` files will be SHA-256 / value-checked against the E0/D baseline after the E1b render; any numerical drift stops execution immediately.
  - **Fail-fast preserved:** `_quarto.yml` retains `execute: warning: true, error: false`, and all `sf::st_read()` calls keep `quiet = TRUE`.
- **Cold reproduction (from licensed DHS/MICS raw files + open spatial/WDPA inputs):**
  - **Preserved intact:**
    1. PA chronology & boundaries: `01-treatment-assignation.qmd` + `utils/pa_legal_dates.R` + `utils/iucn_sets.R` + `utils/treatment_classification_robustness.R`.
    2. Spatial covariates & SPEI-12: `02-spatial-covariates.qmd`, `02bis-spei-calculation.qmd`, `utils/spei_precompute.R`, `utils/spei_precompute_15km.R`.
    3. Wealth construction (WI_02 & WI_03): `03-wealth-index-simplified.qmd` → `utils/wealth_generate.R` → `utils/wealth/historical_corrected.R` & `utils/wealth/pooled_WI03.R`, plus `utils/wealth_attach.R`, `utils/household_metadata.R`, `utils/upstream_checks.R`.
    4. Multi-radius consolidation & 21-cell genetic matching: `04-variable-consolidation.qmd` (`utils/consolidate_radii.R`), `05-matching.qmd` (`utils/matching_v2.R`, `utils/matched_weights.R`, `utils/fractional_matching_weights.R`, `utils/entropy_calibration_functions.R`), and `utils/matching_refresh.R`.
    5. Estimation, migration, and sensitivity: `07`, `08`, `09`, `10` with `utils/h3_heterogeneity.R`, `utils/secondary_multiple_testing.R`, `utils/migration_outcomes.R`, `utils/migration_estimation.R`, `utils/pa_permanent_scenario.R`.
  - **Note on C5a / C5b CSV exports:** `08-household-deplacement-outcomes.qmd` and `09-sensitivity-checks.qmd` currently compute all migration/CiC/Rosenbaum models inline during render, while the standalone C5a/C5b drivers originally wrote `output/c5a_*.csv` and `output/c5b_*.csv`. In E1b we keep `output/c5a_*.csv` and `output/c5b_*.csv` intact and can optionally have `08` (and `09`) write them directly on render — or keep them documented as reproducible via archived drivers.
  - **Expanded `README.md`:** E1b will clearly distinguish (a) **reading public aggregate outputs (`output/`)**, (b) **standard cached book render**, and (c) **full cold reproduction** (including exact DHS/MICS registration prerequisites and multi-hour WorldClim/mapme/GenMatch compute times).

---

## 5. Author Decisions Required Before Starting E1b

Please review and confirm (or adjust) the following **5 decisions**:

1. **Approve the proposed target tree and `"jde"` → clean public rename map** (Section 2 & 3.1), including keeping `output/*.csv` filenames stable (zero `"jde"` in `output/`) and keeping `utils/matching_v2.R` as-is to minimize churn.
2. **Approve immediate removal of the 15 microdata/GPS-bearing tracked files** (Section 3.2: 9 in `Presentation/wcere_conference/` + 6 in `paper/`), plus updating `07`, `utils/h3_heterogeneity.R`, and `paper/design_diagnostics.R` so no raw `fixest` or closure-bearing `ggplot` microdata is ever written to `paper/` again.
   - *Separate release question (not executed in E1b):* Since `Presentation/wcere_conference/` (9 files, >540 MB LFS) is already public on `origin/main`, confirm whether you want a **separate post-E6 history-cleanup / fresh public-release repo** plan once all work finishes.
3. **Approve archiving policy (Section 3.3):** Where should the author-private archive live?
   - **Option A (Recommended):** Tag `archive/pre-E1b-2026-12-07` on the local private branch (so every archived file stays 100% recoverable via Git) **and** remove the archived files from the active public tree on `jde-submission-revision`, while keeping `documentation/jde_revision/` accessible locally (gitignored) until E5/E6 finish.
   - **Option B:** Also copy archived files into a sibling local folder outside the repo (`../PA-livelihood-impact-dhs_private_archive/`).
4. **Legacy conference abstracts in `paper/` (`Abstract.{qmd,pdf}`, `extended_abstract.{qmd,pdf,docx}`):** Archive them with legacy drafts (recommended) or keep them in `paper/`?
5. **Withdrawn/stale PNGs in `paper/figures/` (`fig-haz-2x2.png`, `fig-mort-2x2.png`, `fig-migrant-2x2.png`, `distr_wi.png`, `distr_zs.png`):** Defer deletion to **E4** (recommended, so `paper/manuscript.qmd` / `supplementary_material.qmd` don't have broken image links until E4/E5) or delete withdrawn child-health PNGs immediately in E1b?
