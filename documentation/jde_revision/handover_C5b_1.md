# Assignment C5b-1 Handover — Migration, Residential Separation & Household Roster Outcome Construction and Validation

Date: 2026-12-05. Branch: `jde-submission-revision`. Starting HEAD: `7772327842a9c67ad38e88e2c24056bc4661541b`.

**Status: C5b-1 complete.** Outcome construction, validation, descriptive diagnostics, and targeted integration into `09-household-deplacement-outcomes.qmd` are complete and validated. No treatment effects were estimated, no matching was rerun, no full book render was performed, and no manuscript files were modified. Stopping here as instructed before C5b-2.

---

## 1. Commits

- `c4a5be4`: `feat: add validated migration and roster outcome helpers (C5b-1)` — adds `utils/jde_migration_helpers.R`, `utils/validate_migration_C5b_1.R`, and seven non-confidential aggregate diagnostic exports (`output/c5b_1_*.csv`).
- `9f52abc`: `feat: integrate validated migration outcomes and disable legacy chunks in ch. 09 (C5b-1)` — targeted edits to `09-household-deplacement-outcomes.qmd` integrating `utils/jde_migration_helpers.R`, documenting outcome definitions, denominators, weights, and comparability limits, integrating validated descriptive diagnostic tables, and disabling all 36 obsolete legacy data-prep, descriptive, and estimation chunks (`#| eval: false`) pending replacement in C5b-2.
- Handover commit: `documentation/jde_revision/handover_C5b_1.md` (committed separately).

All work stayed serially on `jde-submission-revision`. No raw or derived household microdata, identifiers, coordinates, or private paths were committed. Local progress record (`documentation/jde_revision/agent_progress/assignment_C5b_1.md`) and knit scratch output (`documentation/jde_revision/private_C5b_1/ch09_knit_check.md`) remain git-ignored.

---

## 2. Reusable Production Interface (`utils/jde_migration_helpers.R`)

| Function | Inputs | Unit & Waves | Weights | Key Outputs |
|---|---|---|---|---|
| `load_matched_spine_10km(waves)` | `utils/jde_matched_weights.R` (`10km`, `original`) | HH (`11,214` rows; all 7 waves) | `w_all = w_svy * w_match` (`w_match == 1`) | PAP controls (`spei_wc_n_1`, `hv219`, `hv220`, 5 static 2000 covariates), staggered timing (`treat_on`, `g_eff`, `treatment_cohort`, `rel_year_2yr2`), `cluster_uid`, `wealth_centile_rural_weighted` |
| `build_migration_women_15_49(spine)` | `IR` (1997–2021) + MICS `wm.sav` (`WM17 == 1`) | Women 15–49 (`10,122` rows; all 7 waves) | `w_ind = w_ind_svy * w_match` (`v005/1e6` DHS; `wmweight` MICS; no sex renorm) | Direct (4 waves): `migrant_recent`, `migrant_recent_urban`, `migrant_recent_urban_alt97`, `migrant_ever`, `arrived_post_2008`, `res_status`, `is_visitor`, `origin_region_cat` (2018/2021). Birth-summary (7 waves): `ceb`, `n_ch_else`, `any_ch_else`, `share_ch_else`, `has_surv_child`. Controls: `v012` (respondent age); education excluded. |
| `build_descriptive_birth_history(spine)` | `BR` (1997, 2008, 2021) + `bh.sav` (2018) | Surviving children (`19,604` rows; 4 waves) | `w_ind = w_ind_svy * w_match` (verified `max |diff| = 0` vs `IR`/`wm`) | `child_age`, `child_age_grp` (`0-4`, `5-14`, `15-17`, `18+`), `lives_elsewhere`, `b9_detail` (descriptive only) |
| `build_household_roster_outcomes(spine)` | `PR` (1997–2021) + `hl.sav` (2018) | HH (`11,214` rows; 100% matched HHs, all 7 waves) | `w_all = w_svy * w_match` | `n_dejure`, `n_prime_15_49`, `n_prime_m`, `n_prime_f`, `prop_male_15_49`, `any_absent_dejure`, `n_absent_dejure`, `share_absent_dejure`, `female_head` |
| `build_descriptive_mics_parental(spine)` | `hl.sav` (2018, `HL11 == 1`) | Children 0–17 (`5,300` rows; 2018) | `w_all` (HH) | `mother_alive`/`mother_in_hh`/`mother_loc` (`HL15`), `father_alive`/`father_in_hh`/`father_loc` (`HL19`), `neither_parent_in_hh` (`HL20A`), `reason_parent_migration` (`HL20BB == "B"`) |
| `build_household_stayer_indicators(spine, mig_women)` | `spine` + `mig_women` | HH (`11,214` rows; all 7 waves) | `w_all = w_svy * w_match` | `has_mig_module`, `has_ir`, `n_women_ir`, `n_women_mig_known`, `hh_res_status`, `hh_all_always`, `hh_all_always_strict`, `hh_no_recent5`, `hh_no_post2008` |

---

## 3. Validated Diagnostics and Chapter 09 Execution Check

### Helper suite validation (`Rscript --vanilla utils/validate_migration_C5b_1.R`, exit 0)

All assertions passed on finalized `10km` `original` matched inputs (`output/c5b_1_*.csv`):

1. **Sample & Household Coverage (`output/c5b_1_sample_coverage.csv`):**
   - Matched spine: `11,214` HHs (`5,607` Treatment, `5,607` Control across 7 waves: `616`, `2,126`, `818`, `1,448`, `1,210`, `1,992`, `3,004`).
   - Household roster (`PR`/`hl.sav`): **100% coverage** (`11,214 / 11,214` HHs; `0` anti-join misses). One matched HH in 2008 has `n_dejure == 0` (visitor-only HH; `any_absent_dejure`, `share_absent_dejure`, and `prop_male_15_49` cleanly coded `NA`).
   - Women 15–49 (`IR`/`wm`): `10,122` records (`541`, `2,009`, `785`, `1,255`, `1,047`, `1,885`, `2,600`), strictly aged `[15, 49]`, all `w_ind` finite and positive. **21.7% to 27.0%** of matched HHs contain no interviewed woman aged 15–49.
   - MICS 2018 completeness: filtering `WM17 == 1` retains `12,204` completed rural women (`1,885` matched), excluding 1 partially completed interview (`WM17 == 4`) that had a populated `WB15`.
2. **Direct Migration & MICS Comparability (`output/c5b_1_women_outcomes_by_wave.csv`):**
   - Weighted recent 5-year in-migration (`migrant_recent`): **24.6%** (1997), **14.6%** (2008), **17.2%** (2018), **14.7%** (2021); `NA` in MIS 2011/2013/2016.
   - Weighted lifelong residence (`always_here` among non-visitors): **52.6%** (1997), **70.8%** (2008), **59.5%** (2018), **70.5%** (2021). MICS 2018 `WB15` has zero `96` visitors (`0.0%` vs `0.24%–1.20%` in DHS) and higher mover shares than 2008/2021 DHS—C5b-2 should include a staggered sensitivity excluding 2018 MICS.
   - Weighted recent urban-origin migration (`migrant_recent_urban`): **7.2%** (1997 via `s104`), **3.6%** (2008), **4.7%** (2018 via `WB16A`+`WB17`), **5.0%** (2021). Only 4 of 1,143 recent movers lack `prev_type` (2 in 1997, 2 in 2008, 0 in 2018/2021).
3. **Residential Separation & Household Proxies (`output/c5b_1_women_outcomes_by_wave.csv`, `output/c5b_1_household_outcomes_by_wave.csv`):**
   - `ceb == n_ch_home + n_ch_else + n_ch_dead` holds for **100%** of women across all 7 waves. Weighted `pct_any_ch_else` ranges `26.5%–33.3%`; `mean_n_ch_else` ranges `0.591–0.760`.
   - Weighted *de jure* HH size (`n_dejure`): `4.22–5.03`; working-age adults (`n_prime_15_49`): `1.69–2.03`; adult male share (`prop_male_15_49`): `0.449–0.477`; temporary absence (`any_absent_dejure`): `6.4%–16.4%` (lower in MIS 2013/2016 Mar–Jul fieldwork vs DHS/MICS).
4. **Descriptive Extensions (`output/c5b_1_descriptive_*.csv`):**
   - `BR`/`bh` surviving children living elsewhere rises sharply by age: `2.9%–3.7%` (0–4), `13.4%–16.8%` (5–14), `31.2%–41.3%` (15–17), and `59.6%–71.0%` (18+). `BR`/`bh` weights match `IR`/`wm` with `0` discrepancy.
   - Previous region among movers: `85.0%` same-region / `14.9%` other-region in 2018; `77.5%` same-region / `20.6%` other-region / `1.9%` Antananarivo (`v105a == 10`) in 2021.
   - MICS 2018 children 0–17 (`n = 5,300`): `851` mother alive & away (`78` other region, `8` abroad), `1,313` father alive & away (`177` other region, `8` abroad), `564` living with neither parent, `97` citing parental migration (`HL20BB == "B"`).
5. **Household Residence-History Indicators (`output/c5b_1_stayer_status_counts.csv`):**
   - `hh_all_always`, `hh_no_recent5`, and `hh_no_post2008` are strictly `NA` whenever `!has_mig_module | !has_ir | n_women_mig_known == 0L` (zero conflation of missingness with lifelong residence).
   - Counts of `all_always_here`: `216` (1997), `1,110` (2008, 52.2%), `809` (2018, 40.6%), `1,481` (2021, 49.3%). Counts of `has_post_2008_migrant`: `447` (2018, 22.4%), `541` (2021, 18.0%).

### Chapter 09 active chunk execution validation

Executed all active chunks directly from `09-household-deplacement-outcomes.qmd` via `Rscript --vanilla` + `knitr::knit(..., output = "documentation/jde_revision/private_C5b_1/ch09_knit_check.md")` (27s, exit 0):
- Executed active chunks: `setup`, `load-and-build-outcomes`, `validate-outcomes`, `tbl-sample-coverage`, `tbl-women-outcomes`, `tbl-household-outcomes`, `tbl-descriptive-extensions`, `tbl-stayer-status`.
- Verified resulting knit environment contains exactly the C5b-1 objects (`br_desc`, `coverage_tbl`, `hh_roster`, `hh_stayer`, `matched_spine`, `mics_parental`, `mig_women`, `w_mean`) and **none** of the obsolete legacy objects or regressions (`dat_migrant`, `migrant_pre`, `migrant_main`, `did2s_static_migration`, `iucn_strict_main`).

---

## 4. Instructions for Subsequent Estimation Assignment (C5b-2)

1. **Freeze a compact C5b-2 specification manifest** before estimating treatment effects.
2. **Replace the 36 disabled (`#| eval: false`) legacy chunks** in `09-household-deplacement-outcomes.qmd` (retiring legacy inline loaders, pre-MICS-correction descriptive prose/plots, lifetime `migrant` pooled-sex regressions, and dropped H3 migration heterogeneity chunks) with the frozen C5b-2 estimation suite:
   - **Direct in-migration (`mig_women`, 4 waves, weight `w_ind`, cluster `cluster_uid`):** `migrant_recent` and `migrant_recent_urban` (2×2 endpoint `2008–2021`, 2×2 placebo `1997–2008`, staggered `did2s` static; sensitivities: `migrant_recent_urban_alt97`, staggered excluding MICS 2018). Controls: `v012 + spei_wc_n_1 + hv219 + hv220 + treecover_area_2000 + slope_2000 + elevation_2000 + population_count_2000 + traveltime_2000_2000` (no education).
   - **Residential separation (`mig_women`, all 7 waves, weight `w_ind`, cluster `cluster_uid`):** `n_ch_else`, `any_ch_else`, and conditional `share_ch_else` (`has_surv_child == 1`) in 2×2 endpoint, 2×2 placebo, and staggered `did2s` static + event study (with `+ ceb` sensitivity).
   - **Household demographic & absence proxies (`hh_roster`, all 7 waves, weight `w_all`, cluster `cluster_uid`):** `n_dejure`, `n_prime_15_49`, `prop_male_15_49`, and `any_absent_dejure` / `share_absent_dejure` in 2×2 endpoint, 2×2 placebo, and staggered `did2s` static + event study with PAP household controls.
   - **H1 stayer-subsample sensitivity (`hh_stayer`, weight `w_all`, cluster `cluster_uid`):** `wealth_centile_rural_weighted` 2×2 endpoint (`2008–2021`) & placebo (`1997–2008`) on `has_ir == TRUE` benchmark, `hh_no_post2008 == TRUE`, and `hh_all_always == TRUE` — labeled explicitly as a composition sensitivity, **not** a causal effect on stayers.
   - **Dropped per author decision:** H3 migration heterogeneity and attrition bounds; do not pool men and women.
