# Publication & Privacy Decision Brief — Assignment E0 (2026-12-07)

Concise assessment of privacy, data-release, and publication blockers identified on branch `jde-submission-revision` (HEAD `398edfa`) relative to `origin/main` (`6ceb3bd`). Local paths are redacted as `<USER_HOME>`. No history was rewritten and nothing was pushed.

## 1. Assessment of commit `76a7449` (historical HTML local-path exposure)

- **Exact nature of exposure:** Four occurrences of an unredacted Windows working-directory path (`<USER_HOME>\Documents\Statistiques\PA-livelihood-impact-dhs_v2\data\raw\mics\2018\GPS Datasets\MadagascarMICS2018GPS.shp`) emitted by verbose `sf::st_read()` console output during Quarto render attempt 4.
- **Affected blobs in `76a7449`:**
  - `docs/01-treatment-assignation.html` (1 match)
  - `docs/02-spatial-covariates.html` (1 match)
  - `docs/search.json` (2 matches)
- **Secrets / restricted data check:** **None.** Zero credentials, API tokens, private keys, household identifiers, raw microdata, or coordinates appear in `76a7449`, in `output/`, in `paper/tables/`, or in `docs/` at HEAD. (`utils/sync_s3.R` contains bucket names only, no hardcoded keys.)
- **Current HEAD (`398edfa`) cleanliness in `docs/`:** **Verified clean** (0 local-path matches across all 14 HTML pages and `docs/search.json`, resolved by `51d048d`).
- **Remote reachability (verified against local `refs/remotes/origin/*`):**
  - `76a7449` is reachable **only** from local branch `jde-submission-revision` (not `main`, not any `origin/*` branch, no tags).
  - **Critical context:** The **exact same local Windows path** is **already present on `origin/main`** (`docs/01-treatment-assignation.html`, `docs/02-spatial-covariates.html`, `docs/10-sensitivity-checks.html`, and `docs/search.json`), as well as in all earlier unpushed `docs/` commits on `jde-submission-revision` (`9c5382a`, `230e4c5`, `f225aa4`, `2c387f1`, `0054635`).
- **Recommended remedy:**
  - **Option A (Recommended — minimal):** **No history rewrite for `76a7449`.** Current HEAD `docs/` is already clean, the leaked string is a non-secret local directory path already published in `origin/main`, and preserving `jde-submission-revision` history intact protects full provenance for E2.
  - **Option B (Optional, only if author wants a completely path-free public history):** After E1/E5/E6 finish, publish a clean squashed release branch/archive repository while retaining the full unrewritten history privately. Do **not** rewrite `jde-submission-revision` before E2 completes.

## 2. CRITICAL NEW FINDING — Licensed DHS/MICS cluster geometry in tracked `Presentation/` files

Independent E0 screening of tracked `.csv` and `.rds` files outside `output/` identified a **data-release / license compliance blocker** that pre-dates Assignments A–D and is **already present on `origin/main`**:

- `Presentation/wcere_conference/images/cluster_treatment_classification_staggered.csv` (3,176 rows; columns include `DHSYEAR, DHSCLUST, ..., geometry` with coordinate-like point geometry).
- `Presentation/wcere_conference/tables/cluster_treatment_classification_staggered.csv` (3,176 rows; columns include `DHSYEAR, DHSCLUST, DHSREGNA, ..., geometry` with coordinate-like point geometry).
- `Presentation/wcere_conference/images/spatial_covars_staggered.rds` (Git LFS tracked) and `Presentation/wcere_conference/tables/cal_spei.rds` (Git LFS tracked) — require inspection in E1 to verify whether cluster GPS geometries are embedded.
- *(For comparison: `output/` and `paper/tables/` were scanned and contain **0** `LATNUM`/`LONGNUM`/`hv002`/`hhid` columns or microdata.)*

**Why this matters:** DHS Program and UNICEF MICS GPS datasets are licensed (even displaced DHS cluster coordinates are subject to DHS redistribution terms).

**Decision required from author:**
1. Confirm removal/archiving of `Presentation/wcere_conference/` cluster geometry CSVs (and inspection/removal of any geometry-bearing `.rds` files) from the active public tree during **E1**.
2. Decide separately whether `origin/main` public GitHub history should be sanitized (e.g., via `git filter-repo` + private archive backup) once E2 is finished, before journal submission / public release.

## 3. Additional non-secret local-path hygiene items (pre-existing on `origin/main`)

Present at HEAD (and already on `origin/main`), all benign local paths (no secrets or microdata):
- Zotero `file = {<USER_HOME>\...}` fields in BibTeX files: `references.bib` (4), `paper/references.bib` (741), `Presentation*/references.bib` (815 × 3).
- Hardcoded local figure/bibliography paths in `pre-analysis_plan/PAP.qmd` (4), `pre-analysis_plan/PAP.tex` (2), and `Presentation_backup/conference_betsaka/presentation_BETSAKA.qmd` (1).
- **Recommended action:** Strip `file = {...}` lines from active `.bib` files and archive legacy `Presentation*` directories during E1/E5; leave historical `pre-analysis_plan/` text intact unless author wishes otherwise.

## 4. Other publication and submission blockers (for E1 / E4–E6)

| Category | Specific blocker verified at HEAD | Target assignment |
|---|---|---|
| **Unresolved citeproc keys (active book)** | Bare-year malformed keys: `@2002` (ch. 02bis), `@1993` (ch. 02bis), `@2010` (ch. 02bis, ch. 09). Missing/mismatched keys: `@mapme.biodiversity` (`index.qmd`, vs `@Gorgen2022` in ch. 02), `@ho2007`, `@austin2009` (ch. 05), `@chung2018`, `@deaton1985`, `@rosenbaum2002`, `@keele2010` (ch. 09). | E5 / E6 |
| **Stale manuscript & supplement** | `paper/manuscript_jde.{qmd,pdf,docx,html}` and `paper/supplementary_material_jde.{qmd,pdf,docx,html}` last committed `f225aa4` (2026-12-03, pre-A–D). Rendered PDFs/DOCXs are out of sync with D's refreshed `paper/tables/jde_key_results.csv` (`9.003` / `0.0165`). | E3–E6 |
| **Stale / withdrawn figures in `paper/`** | `manuscript_jde.qmd` still includes `figures/distr_wi.png` & `figures/distr_zs.png` (pre-revision / absolute-z era); `supplementary_material_jde.qmd` still includes withdrawn child-health plots (`fig-haz-2x2.png`, `fig-mort-2x2.png`) and pre-C5b-2 `fig-migrant-2x2.png`. Unused duplicate PNGs also remain in `paper/figures/`. | E4–E6 |
| **Paper table reconciliation** | `paper/tables/jde_design_robustness.csv` still includes exploratory `Common treated-PA support` and `Region-clustered inference` rows; needs explicit reconciliation/labelling against canonical `output/h1_*` exports. | E4 / E5 |
| **Residual stale book prose** | `09-sensitivity-checks.qmd` (line 1441) retains legacy 6-wave matching text ("six vagues", 2016 travel-time SMD `0.104`, "y parvient désormais dans toutes les vagues") inconsistent with finalized 7-wave B2 balance flags. | E1 / E5 |
| **Repository bloat / tracked artifacts** | `PA_creation.zip` (13.9 MB tracked zip), `paper/.quarto/typst/` cached packages, legacy root `.qmd`/`.csv`/`Rplot.jpeg`, and `Presentation*` folders (261 tracked files, including 2 non-ASCII/quoted paths). | E1 |

## 5. Summary of author approvals needed before any push

1. **Confirm no push** until privacy/data-release decisions are finalized (status: nothing pushed).
2. **Approve Option A** (no history rewrite for `76a7449`; keep HEAD clean and preserve E2 history).
3. **Decide handling of `Presentation/wcere_conference/` cluster geometry CSVs / RDS files** (remove in E1 tree, plus whether to sanitize `origin/main` history for DHS/MICS license compliance before public release).
