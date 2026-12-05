# Assignment C5b-2 Handover — Exploratory Migration, Residential Separation, Household Demographic Proxies, MHT & H1 Residence-History Sensitivity

Date: 2026-12-05. Branch: `jde-submission-revision`. Starting HEAD: `be33ec3437a2fc096af91105f37db81f1f7c375b`.

**Status: C5b-2 complete and validated.** All seven approved nonregistered exploratory outcomes (`C26`–`C32`), the two H1 endpoint residence-history sensitivities (`C33`–`C34`) plus `C01` reproduction check, multiple-testing adjustments (`C35`), and the complete updated `09-household-deplacement-outcomes.qmd` have been executed, verified, and committed. No full book render was performed, no manuscript files were modified, no registered H2/H3 MHT families (`C21`) were altered, and no restricted microdata were committed. Stopping here before manuscript revision as instructed.

---

## 1. Commits (serial on `jde-submission-revision`)

| Commit | Purpose |
|---|---|
| `12b161a` | `docs: freeze C5b-2 exploratory migration specifications and MHT decision` — recorded dated 2026-12-05 MHT decision in `documentation/jde_revision/implementation_protocol_jde_v2.md` and froze `C26`–`C35` (`status = frozen_pre_C5b_2`) in `documentation/jde_revision/specification_manifest_C.csv` **prior to any estimation** |
| `c4a2ae6` | `feat: add C5b-2 estimation helper and individual-level migration estimates` — added reusable `utils/jde_migration_estimation.R`, `utils/run_c5b_2_individual.R`, and aggregate exports `output/c5b_2_individual_*.csv` (`C26`–`C28`) |
| `f51617a` | `feat: add household-level demographic and absence estimates (C5b-2)` — added `utils/run_c5b_2_household.R` and aggregate exports `output/c5b_2_household_*.csv` (`C29`–`C32`) |
| `d9d6ae5` | `feat: add H1 residence-history endpoint sensitivity (C5b-2)` — added `utils/run_c5b_2_h1_sensitivity.R` and aggregate exports `output/c5b_2_h1_stayer_*.csv` (`C01_recheck`, `C33`, `C34`) |
| `cd950fa` | `feat: add C5b-2 exploratory MHT adjustments and family ledger` — added `utils/run_c5b_2_mht.R` and exports `output/c5b_2_mht_families.csv`, `output/c5b_2_mht_membership.csv` (`C35`) |
| `901e201` | `feat: complete C5b-2 econometric sections and remove legacy chunks in ch. 09` — updated `09-household-deplacement-outcomes.qmd` with validated C5b-2 estimation, MHT, forest plot, and H1 sensitivity sections, removing the 36 superseded legacy chunks (preserved in Git history at `9f52abc`) |
| *(this commit)* | `docs: finalize C5b-2 manifest status and handover` — updates `C26`–`C35` status to `executed_C5b_2` in `documentation/jde_revision/specification_manifest_C.csv` and adds `documentation/jde_revision/handover_C5b_2.md` |

Local-only progress report (`documentation/jde_revision/agent_progress/assignment_C5b_2.md`) and validation scratch outputs (`documentation/jde_revision/private_C5b_2/`) remain gitignored and uncommitted.

---

## 2. Actual Specifications & Denominators

- **Inputs reused (no matching rerun, no C5b-1 helper reconstruction):** `utils/jde_migration_helpers.R` (`load_matched_spine_10km()`, `build_migration_women_15_49()`, `build_household_roster_outcomes()`, `build_household_stayer_indicators()`) on finalized `10km` `original` matching allocations (`11,214` HHs; `10,122` women 15–49).
- **Treatment, timing & clustering (identical to C1):** PAP `GROUP` (`treat = as.integer(GROUP == "Treatment")`), nominal survey-wave assignment, `g_eff` cohort with June-1 cutoff (`treatment_cohort`, `"never"` for controls), `treat_on`, and EA $\times$ survey-wave clustering (`cluster_uid = interaction(DHSYEAR, hv001)`).
- **Controls:**
  - *Household models (`C29`–`C32`, `C33`–`C34`):* `spei_wc_n_1 + hv219 + hv220 + treecover_area_2000 + slope_2000 + elevation_2000 + population_count_2000 + traveltime_2000_2000` (prior-year SPEI only).
  - *Individual women 15–49 models (`C26`–`C28`):* same PAP household controls `+ v012` (respondent age); **education excluded**; women only, no sex pooling.
- **Weights:** `w_ind = w_ind_svy * w_match` for `C26`–`C28` (no sex-specific renormalization); `w_all = w_svy * w_match` (`w_match == 1`) for `C29`–`C32` and `C33`–`C34`.
- **Estimators (for each of `C26`–`C32`):**
  - *Endpoint DID (2008–2021, principal exploratory):* `fixest::feols(y ~ treat + post + treat_post + <controls>, weights = ~<w>, cluster = ~cluster_uid)` with `post = (DHSYEAR == 2021)`.
  - *Placebo DID (1997–2008, diagnostic):* same `feols` with `post = (DHSYEAR == 2008)`.
  - *Staggered static `did2s` (supplementary):* `did2s::did2s(data, yname, first_stage = ~ <controls> | treatment_cohort + DHSYEAR, second_stage = ~ i(treat_on, ref = FALSE), treatment = "treat_on", cluster_var = "cluster_uid", weights = "<w>")` over all available comparable waves (4 waves `1997, 2008, 2018, 2021` for `C26`–`C27`; all 7 waves for `C28`–`C32`).
- **No unauthorized additions:** No event studies, H3 interactions, alternative radii, alternative weighting schemes, attrition bounds, or extra sub-outcome regressions were added.
- **Multiple testing (`C35`, `stats::p.adjust()`):**
  - `exploratory_migration_endpoint_BH`: BH across 7 Endpoint DID treatment-effect tests (`m = 7`, principal exploratory).
  - `exploratory_migration_staggered_BH`: separate BH across 7 Staggered static `did2s` treatment-effect tests (`m = 7`, supplementary).
  - `exploratory_migration_placebo_Holm`: Holm across 7 Placebo DID tests (`m = 7`, separate diagnostic family).
  - `C33`–`C34` H1 stayer sensitivities excluded from the migration MHT family; registered H2/H3 MHT families (`C21`, `output/secondary_endpoint_families_C4.csv`) strictly untouched.

---

## 3. Summary of Econometric Results (directly from fitted model objects)

### A. Seven-outcome nonregistered exploratory family (`C26`–`C32`)

| Spec | Outcome (tier, units) | Estimator | Ref. mean | Estimate | SE | 95% CI | Raw p | MHT | Adj. p | N | Clusters |
|---|---|---|---:|---:|---:|---|---:|---|---:|---:|---:|
| `C26` | Recent in-migration $\le 5$ yrs *(Direct migration; 0–1)* | Endpoint 08–21 | 0.154 | 0.017 | 0.034 | [-0.050, 0.085] | 0.610 | BH (7) | 0.711 | 4,592 | 185 |
| `C26` | Recent in-migration $\le 5$ yrs | Staggered (4w) | 0.167 | 0.006 | 0.031 | [-0.055, 0.068] | 0.837 | BH (7) | 0.908 | 7,012 | 311 |
| `C26` | Recent in-migration $\le 5$ yrs | Placebo 97–08 | 0.218 | -0.078 | 0.072 | [-0.221, 0.064] | 0.278 | Holm (7) | 1.000 | 2,534 | 105 |
| `C27` | Recent urban-origin migration *(Direct migration; 0–1)* | Endpoint 08–21 | 0.032 | -0.012 | 0.018 | [-0.047, 0.023] | 0.495 | BH (7) | 0.711 | 4,590 | 185 |
| `C27` | Recent urban-origin migration | Staggered (4w) | 0.047 | -0.024 | 0.020 | [-0.064, 0.015] | 0.224 | BH (7) | 0.908 | 7,008 | 311 |
| `C27` | Recent urban-origin migration | Placebo 97–08 | 0.039 | -0.060 | 0.058 | [-0.174, 0.055] | 0.302 | Holm (7) | 1.000 | 2,530 | 105 |
| `C28` | Surviving children elsewhere *(Res. separation; count)* | Endpoint 08–21 | 0.631 | 0.048 | 0.084 | [-0.118, 0.213] | 0.571 | BH (7) | 0.711 | 4,609 | 185 |
| `C28` | Surviving children elsewhere | Staggered (7w) | 0.645 | 0.047 | 0.062 | [-0.074, 0.168] | 0.450 | BH (7) | 0.908 | 10,122 | 434 |
| `C28` | Surviving children elsewhere | Placebo 97–08 | 0.560 | 0.123 | 0.140 | [-0.155, 0.400] | 0.382 | Holm (7) | 1.000 | 2,550 | 105 |
| `C29` | De jure household size *(HH demographic; count)* | Endpoint 08–21 | 4.980 | -0.202 | 0.233 | [-0.662, 0.258] | 0.388 | BH (7) | 0.711 | 5,130 | 187 |
| `C29` | De jure household size | Staggered (7w) | 4.685 | -0.042 | 0.156 | [-0.348, 0.264] | 0.787 | BH (7) | 0.908 | 11,214 | 437 |
| `C29` | De jure household size | Placebo 97–08 | 5.032 | -0.051 | 0.282 | [-0.610, 0.508] | 0.857 | Holm (7) | 1.000 | 2,742 | 107 |
| `C30` | Adults aged 15–49 *(HH demographic; count)* | Endpoint 08–21 | 2.008 | 0.008 | 0.091 | [-0.171, 0.187] | 0.930 | BH (7) | 0.930 | 5,130 | 187 |
| `C30` | Adults aged 15–49 | Staggered (7w) | 1.898 | 0.041 | 0.069 | [-0.095, 0.176] | 0.556 | BH (7) | 0.908 | 11,214 | 437 |
| `C30` | Adults aged 15–49 | Placebo 97–08 | 2.066 | -0.033 | 0.118 | [-0.267, 0.201] | 0.777 | Holm (7) | 1.000 | 2,742 | 107 |
| `C31` | Male share, adults 15–49 *(HH demographic; 0–1 share)* | Endpoint 08–21 | 0.470 | 0.016 | 0.019 | [-0.021, 0.054] | 0.398 | BH (7) | 0.711 | 4,604 | 186 |
| `C31` | Male share, adults 15–49 | Staggered (7w) | 0.466 | 0.002 | 0.014 | [-0.026, 0.029] | 0.908 | BH (7) | 0.908 | 9,985 | 435 |
| `C31` | Male share, adults 15–49 | Placebo 97–08 | 0.478 | -0.009 | 0.028 | [-0.064, 0.046] | 0.746 | Holm (7) | 1.000 | 2,481 | 105 |
| `C32` | Temporarily absent usual member *(Temp. absence; 0–1)* | Endpoint 08–21 | 0.122 | -0.026 | 0.033 | [-0.092, 0.039] | 0.430 | BH (7) | 0.711 | 5,129 | 187 |
| `C32` | Temporarily absent usual member | Staggered (7w) | 0.117 | -0.008 | 0.026 | [-0.059, 0.044] | 0.773 | BH (7) | 0.908 | 11,213 | 437 |
| `C32` | Temporarily absent usual member | Placebo 97–08 | 0.149 | -0.015 | 0.061 | [-0.136, 0.105] | 0.800 | Holm (7) | 1.000 | 2,741 | 107 |

*Ref. mean = weighted mean among Control observations in the pre-period (`2008` for Endpoint; `1997` for Placebo) or all untreated observations (`treat_on == 0` for Staggered). Full means (overall, control, pre-control, pre-treated) are exported in `output/c5b_2_*_results.csv` and `output/c5b_2_mht_families.csv`.*

### B. H1 endpoint residence-history sensitivity (`2008–2021`, `wealth_centile_rural_weighted`, `w_all`)

| Spec | Sample | 2008 Ctrl mean | Estimate | SE | 95% CI | Raw p | N HHs | Clusters |
|---|---|---:|---:|---:|---|---:|---:|---:|
| `C01_recheck` | Full matched endpoint (exact C01 benchmark) | 45.46 | 13.05 | 6.17 | [0.89, 25.22] | 0.0356 | 5,130 | 187 |
| `C33` | Complete residence history (`!is.na(hh_no_post2008)`) | 45.37 | 12.80 | 6.54 | [-0.10, 25.70] | 0.0518 | 3,857 | 185 |
| `C34` | No recorded post-2008 arrivals (`hh_no_post2008 == TRUE`) | 45.37 | 12.91 | 6.56 | [-0.02, 25.85] | 0.0503 | 3,316 | 185 |

- Survey coverage (`C01 -> C33`, dropping `1,268` HHs without an interviewed woman 15–49 and `5` HHs with only visitors/missing duration; `0` HHs have partial missing duration) shifts the estimate by `-0.26` centile points and widens SE from `6.17` to `6.54`.
- Excluding the `541` 2021 HHs with recorded post-2008 female arrivals (`C33 -> C34`, `265` Control, `276` Treatment) shifts the estimate by `+0.12` centile points (`12.80 -> 12.91`).

---

## 4. Validation Checks, Commands Executed & Diagnostics

All scripts ran in clean `Rscript --vanilla` processes (R 4.5.1, `fixest` 0.13.2, `did2s` 1.2.0, `dplyr` 1.2.1):

1. **Pre-estimation denominator & support audit** (`documentation/jde_revision/private_C5b_2/pre_estimation_checks.R`, exit 0):
   - Verified missing origin among recent movers (`2` in 1997, `2` in 2008, `0` in 2018/2021) is strictly `NA` in `migrant_recent_urban`, never `0`; verified `migrant_recent_urban` is defined over all eligible non-visitor women (`7,008` valid across 4 waves).
   - Verified `0` missing fertility records across all 7 waves (including MICS `CM1`/`CM5`); all `2,040` childless women (`ceb == 0`) have `n_ch_else == 0` and exact `CEB == home + elsewhere + dead`.
   - Verified `prop_male_15_49` is strictly `NA` for all `1,229` HHs with `n_prime_15_49 == 0`, with `0` sex missingness (`n_prime_15_49 == n_prime_m + n_prime_f` for 100% of HHs).
   - Verified `any_absent_dejure` is `NA` for the `1` visitor-only HH in 2008 (`n_dejure == 0`), with `0` missing `hv103`/`HL7` values among de jure members across all 7 waves.
   - Verified `0` missing values across all PAP controls (`+ v012`) in both `mig_women` and `hh_roster`.
   - Verified `0` households in 2008/2021 have partial missing duration (`!is.na(hh_no_post2008) & n_women_missing_dur > 0 == 0`).
2. **First-stage support check (`C26`–`C32`):** Every treated cohort (`2009, 2014, 2015, 2020`) has untreated first-stage observations on both 4-wave and 7-wave samples (`0` missing cohorts, `0` dropped FEs, `0` collinear controls). **Sparse support caveat:** cohort `2020` has `2` untreated clusters (`48` women in 4-wave models; `55` HHs in 7-wave models), and cohort `2014` has `5` untreated clusters in 4-wave models.
3. **Individual, household, H1 sensitivity, and MHT scripts** (`utils/run_c5b_2_individual.R`, `utils/run_c5b_2_household.R`, `utils/run_c5b_2_h1_sensitivity.R`, `utils/run_c5b_2_mht.R`, all exit 0):
   - Verified `n_obs == n_obs_model` and `n_clusters == n_clusters_model` for all 24 fitted models.
   - Verified `C01_recheck` matches `output/h1_primary_results_C1.csv` (`C01`) to `< 1e-10` on estimate, SE, p-value, `n_obs`, and `n_clusters`.
   - Verified R `p.adjust(..., "BH")` and `p.adjust(..., "holm")` against independent mathematical formulas to `< 1e-15`.
   - Verified `output/secondary_endpoint_families_C4.csv` (`C21`, `C15`–`C18`) is strictly untouched.
4. **`fixest` VCOV PSD warning diagnostic (`documentation/jde_revision/private_C5b_2/check_vcov.R`):**
   - Several 2×2 `feols` models on small-scale outcomes (`0–1` indicators/shares and small counts) emitted `"The VCOV matrix is not positive semi-definite and was 'fixed'"`.
   - Verified directly against `vcov(..., vcov_fix = FALSE)` and `sandwich::vcovCL(..., type = "HC1")`: all eigenvalues of the raw VCOV are strictly positive (`min = +9.56e-14`, `max = 2.28e-3` on `C26` endpoint due to unscaled `treecover_area_2000` in square meters), and the `treat_post` SE is **identical** (`0.03401044` fixed vs `0.03401044` unfixed; `0.03395727` with `sandwich::vcovCL`).
5. **Independent full Chapter 09 execution** (`Rscript --vanilla documentation/jde_revision/private_C5b_2/validate_ch09_full.R`, `knitr::knit()` with `error = FALSE`, 34s, exit 0):
   - Executed every descriptive and econometric chunk of `09-household-deplacement-outcomes.qmd` end-to-end.
   - Asserted `< 1e-12` exact reproduction of all 21 MHT rows and all 3 H1 stayer sensitivity rows against `output/c5b_2_*.csv`, with zero errors, zero unexpected warnings, and zero legacy objects.

---

## 5. Interpretation Limitations

- **Nonsignificance does not establish absence of migration or displacement:** Confidence intervals remain wide enough to include modest-to-moderate effects (e.g., `migrant_recent` endpoint 95% CI `[-5.0 pp, +8.5 pp]`; `n_dejure` endpoint 95% CI `[-0.66, +0.26]` persons).
- **Distinct epistemic constructs:** Direct female in-migration (`C26`–`C27`), maternal children living elsewhere (`C28`, reflecting schooling, fostering, marriage, and labor separation), household demographic counts/sex shares (`C29`–`C31`), and short-term overnight absence (`C32`, sensitive to fieldwork seasonality) measure distinct phenomena and must not be conflated.
- **Unobservable whole-household out-migration:** Repeated cross-sections cannot observe households that completely exited study clusters or measure the pre-departure wealth of displaced households.
- **H1 stayer sensitivity (`C33`–`C34`):** Conditioning on post-treatment residence history (`hh_no_post2008 == TRUE`) can induce collider/selection bias; `C33`–`C34` are strictly descriptive composition sensitivities, **not** causal effects on original residents.
- **Cross-wave comparability:** MICS 2018 `WB15` has no `96` visitor code and lower lifelong-residence shares than 2008/2021 DHS `v104`; 1997 DHS-III uses `s104` for previous residence type (`v105` is `NA`).

---

## 6. Output Locations

- Reusable estimation & MHT helpers: `utils/jde_migration_estimation.R`
- Execution drivers: `utils/run_c5b_2_individual.R`, `utils/run_c5b_2_household.R`, `utils/run_c5b_2_h1_sensitivity.R`, `utils/run_c5b_2_mht.R`
- Non-confidential aggregate exports:
  - `output/c5b_2_individual_results.csv`, `output/c5b_2_individual_full_coefs.csv`, `output/c5b_2_individual_fs_support.csv`
  - `output/c5b_2_household_results.csv`, `output/c5b_2_household_full_coefs.csv`, `output/c5b_2_household_fs_support.csv`
  - `output/c5b_2_h1_stayer_sensitivity.csv`, `output/c5b_2_h1_stayer_full_coefs.csv`, `output/c5b_2_h1_stayer_sample_counts.csv`
  - `output/c5b_2_mht_families.csv`, `output/c5b_2_mht_membership.csv`
- Updated reproduction-book chapter: `09-household-deplacement-outcomes.qmd`
- Updated protocol & manifest: `documentation/jde_revision/implementation_protocol_jde_v2.md`, `documentation/jde_revision/specification_manifest_C.csv` (`C26`–`C35` = `executed_C5b_2`).
