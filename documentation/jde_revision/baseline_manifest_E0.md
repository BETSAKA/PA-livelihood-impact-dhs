# Baseline Manifest — Assignment E0 (2026-12-07)

Read-only baseline record of the validated post-Assignment-D repository state prior to historical reconstruction (E2) or repository simplification (E1). No models were rerun, no files were moved, and no Git history or remote state was modified.

## 1. Live Git state and branch references

- **Active branch:** `jde-submission-revision` (no upstream remote-tracking branch configured)
- **Verified HEAD at E0 start:** `398edfa72951f0a27f3e0f46c95c4bd525df202d` (`docs(D): handover and provenance manifest for Assignment D`, 2026-12-06)
- **Final Assignment D render commit:** `51d048d` (`chore(render): regenerate public book outputs after child-health withdrawal`, 2026-12-06); diff `51d048d..398edfa` touches only `handover_D.md` (+171) and `provenance_D.md` (+96)
- **Working tree at E0 start:** Clean (`git status --short` empty)
- **Configured remote:** `origin` → `https://github.com/BETSAKA/PA-livelihood-impact-dhs`
- **Merge base with `origin/main`:** `6ceb3bd5bee56ed59e91dba9e4871e174ee71c69` (`paper: update extended abstract child-health sentence`, 2026-12-02)
- **Local commits ahead of `origin/main`:** 83
- **Local Git tags:** None

### Recoverable local and remote-tracking branch anchors

| Ref | Full commit hash | Latest subject |
|---|---|---|
| `jde-submission-revision` (HEAD) | `398edfa72951f0a27f3e0f46c95c4bd525df202d` | `docs(D): handover and provenance manifest for Assignment D` |
| `main` / `origin/main` | `6ceb3bd5bee56ed59e91dba9e4871e174ee71c69` | `paper: update extended abstract child-health sentence` |
| `archive/florent_review_v2-before-cleanup` | `4ec24dd457778df89492052b33679beb76644719` | `WIP: preserve local state before history cleanup` |
| `full_review_automated` | `9c5382afb1fc92d6fe4b7fad7b6c245e6b11d6b9` | `audited version` |
| `correct_mics2018` | `b1c0a275c35e9a6661d239815110f22346a82c09` | `fix(03): remove abs() from within-cluster wealth z-score...` |
| `add_MICS_data` / `origin/add_MICS_data` | `e81d7f5315711f64279c8280454e06e9ae4383eb` | `avoid reclassification of treatment years` |
| `assess_pretrends` | `cb6dbb43d1f211fbc1774b8f4a49c49e61450e68` | `full rerender` (behind `origin/assess_pretrends` `c780bd6f`) |
| `restore-cab928f` / `origin/restore-cab928f` | `eec66fa91495e1632c490c0135a5a0f226226d20` | `docs: search index and sitemap after chapter 09 rerender` |
| `review_kids` / `origin/review_kids` | `d551495d1ffb4acc5fba01611b7f00da9841c89c` | `children health outcomes` |
| `origin/presentation_latex` | `50357b0235278c3e6b29c211cbe4f2c1cc6ebaa2` | `mise a jour resultats et gitattributes` (2026-09-08) |
| `origin/estimation_wealth_index_echelonné` | `b1cab08ce21c744979fe948b7781344bf39fc65b` | `estimation avec les wealth index échelonnés` |
| `origin/outcome_household_deplacement` | `059e5b82f9ed8d432a361a2093eaf92e83c7f7e6` | `réorganisation des fichiers` |
| `Statistique-descriptive-wealth-index` | `13dfaa5101410af4d8ddca68f21f17595e54c4ac` | `rééchelonnage du wealth index pour un buffer zone de 5km et 15 km` |
| `colloques_review_Florent` | `f191cf5a949351eadb59022cbb0203e9d7f04c35` | `housekeeping` |
| `house_keeping` | `90098420119f0080d7c31710adfcc76194423717` | `rename paths` |
| `qte-with-wealth-index` | `c7fee3c65d211f1d834e2a72394945f136e594f7` | `checkout avant redirectoin vers autre chantier` |
| `review-icde` | `e497fa27c95a9fbfdeb1c7cf5cef2493224fa4a4` | `Include heterogenous treatment analysis` |
| `review_FB` / `soumission_articles_colloque` | `b4a6d8d51166df874c156fe84c4feff2a59c91c8` | `Fichier qmd du manuscript` |
| `review_format` | `6d5d56f4aa87d0bae7a3a7269231178a27a08b95` | `make readable statistics for the variables used in the model and the matching` |
| `soumission_FB` | `889068548464a3e92bda997bd36b7466db8ddfab` | `essais typst` |

### Historical September commit anchors (preserved for E2)

- **September 2026 cluster (on local history):** `00a1f14` (2026-09-07, PA data update) through `50357b0` (2026-09-08, `origin/presentation_latex`), `aad8b6f` (2026-09-08, merges into `main`), `0a151fa` (2026-09-09), and `abe65f8` (2026-09-12, PA variable updates), followed by the October 2026 redesign sequence (`4ec24dd` / `a513cb8`–`e13871e`, 2026-10-05 to 2026-10-09).
- **September–October 2025 cluster (earlier project phase):** `3074685` / `d5ae0da` (2025-10-02, MICS 2018 integration), `ea374a6` (2025-10-04, DHS-only render), `7639d53` (2025-10-05, render site).
- *Note for E2:* Exact September benchmark communicated to coauthors remains to be confirmed by the author before attribution begins.

## 2. Validated empirical baseline verification

### Aggregate outputs (`output/`) and D snapshot integrity
- **Tracked files in `output/`:** 72 total (66 `.csv` + 6 `.png`).
- **Pre-render validated C snapshot:** `documentation/jde_revision/private_D/baseline_snapshot/` intact (88 files, including `sha256_output_csv.txt` covering all 66 CSVs and copy of `specification_manifest_C.csv`). Reused as-is; no private datasets duplicated.
- **Live SHA-256 verification (66 `output/*.csv` vs D pre-render snapshot):**
  - **62 / 66 byte-for-byte SHA-256 identical.**
  - **4 / 66 differing (all previously verified and explained in Assignment D):**
    1. `obs_by_year.csv` — 2018 MICS row refreshed to validated corrected cache (`12889` rural completed; `10568` eligible; `996` treated; `1992` matched).
    2. `h3_c4_validation.csv` — 21x2 vs 26x2 (5 driver-only assertion rows appended by historical `run_assignment_C4.R`; core 22 checks identical).
    3. `table_demo_climate.csv` — CRLF→LF line-ending difference only.
    4. `table_geo.csv` — CRLF→LF line-ending difference only.

### Principal verified estimates (read directly from live exports)
- **Primary H1 endpoint DID (C01, `output/h1_primary_results_C1.csv`):** `treat_post = 13.0540` (SE `6.1660`, p = `0.0356`, 95% CI `[0.890, 25.218]`, n = `5,130`, `187` EA-wave clusters).
- **Endpoint placebo DID (C02):** `treat_post = -3.4093` (SE `9.7815`, p = `0.7281`, n = `2,742`, `107` clusters).
- **Staggered static `did2s` (C03):** `treat_on::1 = 9.0030` (SE `4.2278`, p = `0.0332`, 95% CI `[0.716, 17.290]`, n = `11,214`, `437` clusters).
- **Scripted paper export (`paper/tables/jde_key_results.csv`):** Exact numerical match to C01/C03 and C15 (`0.0339` SE `0.0171` endpoint signed-z; `0.0165` SE `0.0109` staggered signed-z).

### Matching cache validation (21 radius × wave combinations)
Verified directly from `documentation/jde_revision/private_B/matching_validation_B2.csv`:
- **18 / 21 `PASS`** (all 7 waves at 10 km; 6 of 7 at 5 km; 5 of 7 at 15 km), zero 2018 nonrespondents (`nonresp_2018 = 0`), unique keys, 100% treated retained, exact pair verification.
- **3 / 21 `PASS_BALANCE_FLAG`** (widened caliper `2.8477`, matching-only max |SMD| > 0.10):
  - `15km-1997`: max matching-only |SMD| = `0.1843` (combined `0.1753`)
  - `15km-2013`: max matching-only |SMD| = `0.1296` (combined `0.6420`)
  - `5km-2011`: max matching-only |SMD| = `0.1052` (combined `0.5352`)
- **Documentary discrepancy recorded:** `documentation/jde_revision/scientific_handover.md` (line 45) transposed these three values as `(15 km 1997 .1052, 15 km 2013 .1843, 5 km 2011 .1296)`. Authoritative values above come from `matching_validation_B2.csv` and agree with `specification_manifest_C.csv` (C11–C12).

### Active Quarto book and protocol status
- **Rendered book (`docs/`):** 14 HTML pages verified present (`index.html`, `01`–`07`, `08-household-deplacement-outcomes.html`, `09-sensitivity-checks.html`, `10-puissance-test.html`, `11-conclusion.html`, `12-references.html`), rendered 2026-12-06 under `_quarto.yml` (`execute: warning: true, error: false`).
- **Governing protocol & manifest:** `documentation/jde_revision/implementation_protocol_jde_v2.md` (including dated amendments of 2026-12-05 and 2026-12-06) and `documentation/jde_revision/specification_manifest_C.csv` (35 rows C01–C35, all marked `executed_*`).

## 3. Tracked and untracked repository inventory (summary)

| Location | Tracked files | Role / E0 baseline notes |
|---|---:|---|
| `docs/` | 201 | Published Quarto book (14 HTML pages + assets + `search.json`/`sitemap.xml`); leak-free at HEAD |
| `Presentation/` + `Presentation_backup/` | 261 | Conference slide decks, figures, tables, BibTeX, and legacy cluster CSVs/RDS (includes 2 quoted/non-ASCII paths; see Publication Decision Brief) |
| `paper/` | 136 | Manuscript/supplement QMDs & PDFs/DOCXs (stale, last committed 2026-12-03), figures, tables, Typst cache (`paper/.quarto/`), `export_key_results.R`, `jde_diagnostics.R` |
| `output/` | 72 | 66 canonical aggregate CSVs + 6 PNGs |
| `utils/` | 40 | Reusable utilities + assignment-specific drivers (`run_assignment_*`, `validate_*`) + `utils/wealth/` |
| `plots/` | 35 | QQ plots by wave (1997–2021) |
| `documentation/` | 22 | Tracked JDE revision protocol, manifest, A–D handovers, provenance, validation records |
| `pre-analysis_plan/` | 5 | Original PAP sources (`PAP.qmd`, `PAP.tex`, etc.) |
| Root files | 31 | 14 active book `.qmd`s, `_quarto.yml`, `README.md`, `references.bib`, `.gitignore`, `.gitattributes`, `.Rproj`, plus legacy root files (`PA_creation.zip`, `PA_creation.qmd`, `main.qmd`, `stat_desc_wealth_index.qmd`, `pa_sf.csv`, `balance_long_{1997,2008,2021}.csv`, `Rplot.jpeg`) |

**Notable untracked / gitignored items under `documentation/jde_revision/`** (ignored via `.gitignore:22:documentation/*`):
- Planning & synthesis docs not yet committed: `scientific_handover.md`, `remaining_implementation_plan.md`, `handover_C2b.md`.
- Private/audit folders (must remain untracked/private): `agent_progress/`, `private_A/`–`private_D/`, `child_health_audit/`, `migration_audit/`, `discussion_archive/`.
- Data directories (`data/*`) remain gitignored and untracked; verified zero tracked files under `data/`.
