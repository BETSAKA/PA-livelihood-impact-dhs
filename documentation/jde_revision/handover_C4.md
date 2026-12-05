# Assignment C4 handover — C18–C21

Date: 2026-12-05. Branch: `jde-submission-revision`. Starting HEAD: `a4995dc0018735ec0c6bac8e87b4ff699ac15aff`; clean initial working tree.

**Status: C18–C21 complete.** On 2026-12-05 the user explicitly authorized the prepared chapter 10 multiple-testing replacement. It was applied as a targeted section edit and committed separately as `395e223`. Only the modified section was validated; no further analysis, estimation rerun or book rendering was performed.

## Commits

- `01e4c92`: activate the already-frozen C18–C21 manifest before estimation.
- `9ed4883`: pooled endpoint/placebo implementation; chapter 07 H3 replaces separate regressions.
- `75e27e0`: pooled staggered static/dynamic implementation and independent two-stage inference verification.
- `3d8392c`: exact BH families, membership/exclusion exports, chapter 07 integration and reviewable chapter 10 replacement.
- `86c8dbd`: targeted C3 covariance-repair diagnostic and final C4 export validation.
- `701a0a1`: validated aggregate outputs, model-generated tables/figures and provenance.
- `bc935c5`: initial handover and manifest, with chapter 10 integration then blocked.
- `395e223`: explicitly approved chapter 10 multiple-testing replacement, validated and committed separately.
- Completion documentation commit: manifest C18–C21 all `executed_C4`; handover and local progress updated.

All work stayed serially on the revision branch, with private intermediates/logs isolated in the ignored `documentation/jde_revision/private_C4/`. Nothing was pushed. No raw or derived household records, household/EA/PA identifiers, coordinates, private logs, credentials or private absolute paths are committed.

## Frozen classification and estimation population

The existing `utils/iucn_sets.R` definitions are unchanged: strict = Ia, Ib, II, III, IV; multiple-use = V, VI. Actually observed strict codes are II, III and IV; Ia/Ib are absent. Every treated household is classified; there are **zero unclassified treated cases** and **zero complete-case exclusions**. Controls have no IUCN category and no treatment date; their missing IUCN values never cause exclusion. Only `GROUP == "Control"` enters the reference category. The implementation explicitly excludes unclassified treated records rather than recoding them as controls should such records occur.

PA category is invariant across observed waves, and category is constant within each EA × wave. Eventual category membership is preserved in the 1997–2008 placebo, when all households are untreated.

Use of finalized original 10 km matched inputs was verified through `jde_matched_weights(..., radius="10km", weighting="original")`; `w_all = (hv005/1e6) * weights`, with original matching weights equal to 1. No category-specific matching, new matching, upstream preparation, calibration or geographical restriction was introduced.

Counts below are **households / EA × wave clusters / distinct treated PAs within wave**. Controls have no PA count. Wave counts are not counts of units followed longitudinally.

| Wave | Strict | Multiple-use | Never-treated controls |
|---|---:|---:|---:|
| 1997 | 25 / 1 / 1 | 283 / 9 / 7 | 308 / 14 / — |
| 2008 | 59 / 2 / 1 | 1,004 / 33 / 26 | 1,063 / 48 / — |
| 2011 | 0 / 0 / 0 | 409 / 14 / 10 | 409 / 17 / — |
| 2013 | 60 / 2 / 2 | 664 / 21 / 14 | 724 / 28 / — |
| 2016 | 64 / 2 / 1 | 541 / 17 / 13 | 605 / 22 / — |
| 2018 | 22 / 1 / 1 | 974 / 41 / 24 | 996 / 61 / — |
| 2021 | 94 / 3 / 2 | 1,408 / 46 / 31 | 1,502 / 55 / — |

Across all waves: **11,214 households / 437 EA × wave clusters**; strict = 324 / 11, multiple-use = 5,283 / 181, controls = 5,607 / 245. There are only **four distinct strict PAs**, all in effective cohort 2015. Endpoint: 5,130 households, 187 clusters (5 strict, 79 multiple-use, 103 controls). Placebo: 2,742 households, 107 clusters (3 strict, 42 multiple-use, 62 controls). The strict placebo is supported by only one distinct PA.

Exports give zero-count categories explicitly, code-level membership, per-specification wave/category counts, original weight sums and complete-case counts.

## Actual formulas and inference

Outcome everywhere in H3: `wealth_centile_rural_weighted`, primary rural wealth centiles.

Controls (unchanged approved set):
`spei_wc_n_1 + hv219 + hv220 + treecover_area_2000 + slope_2000 + elevation_2000 + population_count_2000 + traveltime_2000_2000`.

Endpoint and placebo:

```r
wealth_centile_rural_weighted ~ category * post +
  spei_wc_n_1 + hv219 + hv220 + treecover_area_2000 +
  slope_2000 + elevation_2000 + population_count_2000 +
  traveltime_2000_2000
# category levels: Control (reference), Strict, Multi
# post: 2021 for 2008/2021; 2008 for 1997/2008
# weights = ~w_all; cluster = ~cluster_uid
# cluster_uid = interaction(DHSYEAR, hv001)
```

All group main effects, post and both interactions are present. No other treated category is folded into the reference. The contrast is `categoryStrict:post - categoryMulti:post`, with variance `Vss + Vmm - 2*Vsm`.

Staggered:

```r
first_stage = ~ spei_wc_n_1 + hv219 + hv220 +
  treecover_area_2000 + slope_2000 + elevation_2000 +
  population_count_2000 + traveltime_2000_2000 + strict_base |
  treatment_cohort + DHSYEAR
second_stage = ~ on_strict + on_multi
treatment = "treat_on"
cluster_var = "cluster_uid"
weights = "w_all"
```

`on_strict = 1(category == Strict & treat_on == 1)` and likewise for multiple-use. Both equal zero for never-treated and not-yet-treated households; their sum equals the unchanged nominal `treat_on`. First-stage observations include never-treated and not-yet-treated households, retaining their eventual baseline category. Cohort effects already span eventual-treated versus never-treated membership; `strict_base` identifies the strict/multiple-use baseline difference within cohort 2015. Together these span the identified category + cohort + wave effects. No fixed effect was silently removed, no unsupported category pooled.

The starting point was chapter 10's pooled treatment × IUCN interaction. Inspection revealed it removed never-treated controls via missing IUCN codes and put category differences in the second stage. The C4 correction preserves controls, adjusts baseline category in the untreated first stage and uses two mutually exclusive active-treatment indicators.

First-stage full dummy/covariate matrix rank = **20/20** on **7,948 untreated households / 322 EA × wave clusters**. All observed category, cohort and wave levels have untreated support, no regressors dropped, all **11,214 predictions finite**. Multi-use cohorts: 2009, 2014, 2015, 2020; strict: 2015 only. Thin 2020 support remains documented; nothing was trimmed.

Inference uses the fitted models' covariance and default reference distribution. Endpoint/placebo use fixest default EA × wave cluster SSC, t df 186/106. did2s uses its **two-stage-adjusted clustered covariance**, with no added or second-stage-only covariance. For a supplied covariance, installed fixest falls back to `nobs - df.K` for t inference when `df.t` is absent (static df 11,212; dynamic df 11,199); C4 matches the model coefficient tables and confidence intervals exactly. No alternative inference convention was introduced.

## Main H3 results

All values below come from model-object exports. Units: rural wealth-centile points.

| Specification | Effect | Estimate | SE | 95% CI | Raw p | Applicable BH p |
|---|---|---:|---:|---|---:|---:|
| C18 endpoint | Strict vs controls | 22.174 | 13.872 | [−5.193, 49.542] | 0.11164 | — |
| C18 endpoint | Multiple-use vs controls | 11.985 | 6.395 | [−0.631, 24.600] | 0.06248 | — |
| C18 endpoint | Strict − multiple-use | 10.190 | 14.103 | [−17.633, 38.012] | 0.47089 | 0.47089 |
| C19 placebo | Strict vs controls | **−20.219** | **7.329** | **[−34.749, −5.689]** | **0.00683** | — |
| C19 placebo | Multiple-use vs controls | −1.726 | 10.338 | [−22.222, 18.771] | 0.86774 | — |
| C19 placebo | Strict − multiple-use | **−18.493** | **9.269** | **[−36.869, −0.117]** | **0.04858** | — |
| C20 staggered static | Strict | 15.848 | 9.575 | [−2.920, 34.616] | 0.09791 | — |
| C20 staggered static | Multiple-use | 8.613 | 4.320 | [0.145, 17.082] | 0.04621 | — |
| C20 staggered static | Strict − multiple-use | 7.235 | 9.780 | [−11.935, 26.404] | 0.45945 | — |

The strict placebo is retained regardless of significance. The common-control correction does **not** resolve the few strict clusters or guarantee parallel trends. The placebo remains evidence against an unqualified H3 causal interpretation; sparse support does not prove it spurious. Endpoint contrast imprecision is not evidence that the category effects are equal. No strict PA was dropped, category recoded or specification selected because of these results. IUCN restrictiveness is distinct from actual governance and participation arrangements.

## Existing dynamic H3 analysis

Retained as supplementary using the same pooled first stage and original two-year bins, clipped at ±10 years. Never-treated households have all event interactions zero; both category-specific −1 reference cells (−2 to −1 years) are omitted. Unlike static on/off treatment, event-study lead indicators intentionally describe pre-treatment bins.

Strict reference support: 60 households / 2 EA × wave clusters / 2 PAs; multiple-use reference: 869 / 28 / 18. Strict observed estimated bins: −5 (25/1/1), −4 (59/2/1), 0 (64/2/1), 1 (22/1/1), 3 (94/3/2). **Strict bins −3, −2, 2, 4, 5 are unestimable: no observations.** Every strict observed bin is sparse (1–3 clusters). Multiple-use bin −3 is also sparse (60 households, 2 clusters, 2 PAs). The descriptive sparse flag is <5 EA × wave clusters, not an exclusion rule.

The supported second-stage design has 15/15 rank. Export: 15 category-specific coefficients and five strict-minus-multiple-use contrasts, plus explicit NA rows for unsupported cells and references. No artificial zero estimates/intervals are inserted. All coefficients, CIs, raw p-values, actual formulas and support are in `output/h3_c4_dynamic_results.csv` and `output/h3_c4_dynamic_support.csv`. No dynamic test belongs to an endpoint BH family.

## C21 multiple testing

| Family | Exact member | Raw p | BH p |
|---|---|---:|---:|
| Registered secondary endpoint | C15 signed-z H2 endpoint | 0.0490972788 | 0.0981945576 |
| Registered secondary endpoint | C18 H3 endpoint strict-minus-multiple-use contrast | 0.4708885754 | 0.4708885754 |
| Corrective H2 endpoint (revision-stage, separate) | C16 SD of rural wealth centiles endpoint | 0.1926992672 | 0.3853985345 |
| Corrective H2 endpoint (revision-stage, separate) | C17 SD of pooled Index A endpoint | 0.7917679180 | 0.7917679180 |

C3 model-object exports are reused; the corrective adjustment reproduces C3 exactly. No H2 specification or production output was changed. Raw/adjusted p-values, family size, exact test names, outcome, units and inference are exported. The 48-row membership ledger includes exactly four endpoint-family members; placebos, all staggered/dynamic estimates and individual H3 category effects are explicitly excluded.

The pre-existing exploratory eleven-test H2 static/dynamic family was regenerated from C3 exports, separately labelled `exploratory_H2_static_plus_dynamic_11_tests`. No new exploratory models were fitted. The proposed chapter 10 correction removes duplicate model estimation and stale numerical prose, reads the frozen families and separately labelled existing exploratory table, and replaces the old H3 four-test subgroup/placebo FDR presentation. **Applied in `395e223`: the live chapter now presents the frozen endpoint families and the separate exploratory H2 table.**

## Validation and C3 covariance warning

26 final checks pass (`output/h3_c4_validation.csv`), in addition to in-function assertions:

- Exact original controls retained in both endpoint and placebo, verified using private row identities; no other treated group included as reference.
- Endpoint independent weighted QR coefficients and full EA-cluster sandwich reproduce fixest: maximum coefficient discrepancy 2.64×10⁻¹¹; covariance discrepancy 6.38×10⁻¹¹.
- Independent dense two-stage influence-function covariance reproduces did2s, including estimation error from the untreated first stage: static max coefficient/covariance differences 4.68×10⁻⁸ / 2.68×10⁻⁸; dynamic 6.70×10⁻⁸ / 4.45×10⁻⁸.
- Every reported linear contrast uses the full covariance and agrees with the independent scalar variance identity. All 33 endpoint/static export rows reproduce fitted coefficients, SEs, CIs and p-values exactly.
- All unsupported dynamic/reference entries are NA, not zero; 20 dynamic estimates/contrasts are finite.
- BH independently reproduced with ordered reverse cumulative minima; exact four-member inclusion ledger verified.
- Chapter 07 source before H3 is identical to starting HEAD; H1/H2 outputs, upstream inputs and manuscript/supplementary sources unchanged. At the initial validation checkpoint, chapter 10 was still unchanged after its rejected write; the subsequent authorized section-only validation is recorded below.
- Final CSV/manifest parsing, reviewed Git diff, aggregate-only output content and figure visual inspection completed. No full book render.

**C3 warning attribution corrected:** targeted checks of the identical existing 16 endpoint/placebo fits identify repairs in **C15 endpoint/placebo, C17 endpoint/placebo, and supplementary Gini endpoint/placebo**. **C16 endpoint/placebo are unaffected**, as are the other eight supplementary dispersion fits. C15–C17 treatment estimates/SEs reproduce the prior export. Repeated warning messages can arise when the same model covariance is recomputed for printing.

The unrepaired smallest eigenvalues are positive: approximately 1.34×10⁻¹⁴ to 6.14×10⁻¹³ for the affected models. These fall below fixest's numerical positive-definiteness floor of 10⁻¹²; the warning does not here establish a materially indefinite matrix. Maximum absolute covariance-entry repair: **9.86×10⁻¹³**; relative Frobenius change at most **3.53×10⁻¹⁰**. Treatment-effect SE changes are at most **4.17×10⁻¹⁷**, leaving reported inference unchanged.

Relative SE changes can nevertheless be sizeable for tiny nuisance coefficients because of units: the largest is `treecover_area_2000` in C15 endpoint, from **6.51×10⁻⁷ to 1.19×10⁻⁶** (82.5%); C15 placebo rises 52.8%, C17 endpoint/placebo 1.37%/0.80%, supplementary Gini endpoint/placebo 16.7%/10.6%. This is documented, not repaired differently. No change to inference and no broader covariance investigation was made. Full per-model raw/repaired eigenvalues, matrix changes, target SEs and p-values: `output/c3_covariance_repair_C4.csv`.

Other warnings: package-built-under-later-R notices, inherited Windows locale settings, haven value-label conflicts on unused hv015/hv025 fields, and Unicode conversion warnings from table generation. The **H3 pooled placebo also triggers the numerical covariance-floor warning**: raw minimum eigenvalue 6.16×10⁻¹⁷, maximum covariance-entry change 9.99×10⁻¹³; strict/multiple-use treatment SE changes 0 / −3.55×10⁻¹⁵. The H3 endpoint needs no repair. No H3 estimation failures or dropped observations remain. Earlier development runs halted on missing custom-covariance df metadata and diagnostic printing/data-mask issues; corrected runs passed. Private logs preserve failures and successful reruns.

## Reproducibility and outputs

Versioned execution paths, from project root:

```text
Rscript --vanilla utils/run_assignment_C4.R
Rscript --vanilla utils/check_C3_covariance_C4.R
Rscript --vanilla utils/validate_assignment_C4.R
```

The driver executes only the exact existing chapter data-setup expressions, then the H3 helpers; it does not refit H1/H2 or regenerate upstream files. The targeted covariance diagnostic refits the existing H2 endpoint models solely to quantify their repair, without changing any specification or writing H2 production artifacts. It uses the private C4 fitted bundle. The original full C4 validation script records the pre-integration chapter 10 state and was not rerun during the final section-only edit. The completion check used only `documentation/jde_revision/private_C4/validate_chapter10_section.R`; its successful log is `chapter10_section_validation.log`.

Principal nonconfidential exports:

- `output/h3_c4_results.csv`: all endpoint/placebo coefficients, static coefficients, three contrasts, actual formulas, weights, sample and category cluster/PA totals, SE/CI/raw p and applicable BH.
- `output/h3_c4_category_counts.csv`, `h3_c4_category_membership.csv`, `h3_c4_estimation_sample_counts.csv`: wave/category/code membership, zero categories, exclusions, counts and weight totals.
- `output/h3_c4_first_stage_support.csv`, `h3_c4_first_stage_rank.csv`: category/cohort/wave/onset support, rank and predictions.
- `output/h3_c4_dynamic_results.csv`, `h3_c4_dynamic_support.csv`: all dynamic results, contrasts, reference and unsupported/sparse-bin status.
- `output/secondary_endpoint_families_C4.csv`, `secondary_test_membership_C4.csv`, `exploratory_h2_fdr_C4.csv`.
- `output/c3_covariance_repair_C4.csv`.
- `output/h3_c4_endpoint_validation.csv`, `h3_c4_staggered_validation.csv`, `h3_c4_validation.csv`.
- `output/h3_c4_input_provenance.csv`: relative input paths and MD5 identities; `h3_c4_versions.csv`: package versions.
- Standalone figures: `output/h3_c4_endpoint_placebo.png`, `output/h3_c4_event_study.png`.
- Existing figure consumers preserved: `paper/figures/h3_2x2_plot.rds`, `paper/figures/h3_event_study_plot.rds`.
- Existing static table consumer preserved: `paper/tables/h3_staggered_static_tb.rds` (now pooled effects and contrast).
- New tables: `paper/tables/h3_2x2_table.rds`, `h3_event_study_table.rds`, `secondary_endpoint_BH_C4.rds`.

Private bundle/logs (ignored): `private_C4/models.rds`, `c3_covariance_models.rds`, `endpoint.log/.err`, `staggered_v2.log/.err`, `bh.log`, `covariance_final.log`, `repair_terms.log`, `h3_cov_warning_v2.log`, `validation_v2.log`. No running model process remains.

Versions: R 4.5.1, fixest 0.13.2, did2s 1.2.0, dplyr 1.2.1, readr 2.1.5, ggplot2 4.0.0, sf 1.0.21, gt 1.1.0. At most two numerical threads, no interactive-session mutation, package upgrade or remote delegation.

## Final chapter 10 integration — complete

The initial automatic review blocked a whole-file write. Following the user's explicit authorization on 2026-12-05, the edit was applied as a targeted replacement from **“## Test pour l'hypothèse multiple”** to immediately before **“## Pseudo Panel”**. The replacement exactly matches `chapter10_C4_multiple_testing_proposed.qmd`; that file is retained as the approved source text.

Section-only validation passed in an independent Rscript process:

- Exact match to the prepared replacement.
- All chapter content before and after the section unchanged from `bc935c5`.
- Both modified R chunks execute successfully and return `gt_tbl` objects.
- Endpoint table: four rows, two members per family. Separate exploratory table: eleven rows.
- No estimation, recalculation of results, further analysis or book render. The only process warnings were inherited Windows locale startup notices.

Validation command: `Rscript --vanilla documentation/jde_revision/private_C4/validate_chapter10_section.R`.
Private log: `documentation/jde_revision/private_C4/chapter10_section_validation.log` (exit 0).
Separate chapter commit: **`395e223`**.

C21 is now `executed_C4` in the manifest. All C4 work is complete; no approval blocker remains. Existing results and scientific limitations above are unchanged. Historical H3 radius blocks and all other chapter sections were left untouched under the user's section-only instruction. No subsequent assignment has begun.
