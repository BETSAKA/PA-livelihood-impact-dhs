# Assignment C5a handover — Rosenbaum bounds and changes-in-changes consistency corrections

Date: 2026-12-05. Branch: `jde-submission-revision`. Starting HEAD: `747d98a4c3bdc4993bba4cd54d0e89065518deb0`; clean initial working tree.

**Status: C5a complete.** Only the ancillary-sensitivity provisions of `implementation_protocol_jde_v2.md` (Assignment C, "Multiple testing and existing sensitivities", lines 178–183) were executed. Child health, migration and full rendering were **not** touched; no assignment has begun after C5a.

## C4 closure check (performed before starting)

- `395e223` = the approved chapter 10 multiple-testing replacement (targeted section edit, validated section-only per `handover_C4.md`). Verified in the log.
- The subsequent handover/manifest commit succeeded: `747d98a` updates `handover_C4.md` and sets manifest rows C18–C21 to `executed_C4` (read back from `specification_manifest_C.csv`).
- No outstanding documentation commit; C4 required nothing further. No C4 validation or estimation was repeated.

## Commits

- `dd4f10e`: Rosenbaum correction — actual B2 matched pairs, primary weighted outcome, paired signed-rank p-value, updated prose, limitation paragraph, driver and Rosenbaum exports.
- `076197b`: CiC correction — placebo outcome harmonized to `wealth_centile_rural_weighted` (5 km and 15 km), all four CiC fits rerun and exported, stale prose rewritten from generated outputs, weighting-convention documentation added.

Work stayed on the revision branch; progress report (local-only, git-ignored) at `documentation/jde_revision/agent_progress/assignment_C5a.md`; logs in the ignored `documentation/jde_revision/private_C5a/`. Nothing was pushed.

## Rosenbaum bounds — what was wrong and what changed

The pre-C5a chunk fed `rbounds::psens` with treated/control outcome vectors in `data_matched` storage order. The `psens` help page specifies a **paired** signed-rank sensitivity ("x: Treatment group outcomes in same order as treatment group; y: Control group outcomes in same order as treatment group"), and per `handover_B2.md` the `data_matched` control block is stored sorted by frame position and does **not** encode the pairing — the chunk therefore formed arbitrary pseudo-pairs.

Correction (preserving the existing method — `psens`, Γ = 3, ΓInc = 0.5 — and the chunk structure):

- The actual original genetic-matching pair allocation preserved in B2 (`matching_result_<yr>.rds`, `pair_index_treated[i]` ↔ `pair_index_control[i]`) is mapped to household identifiers (wave/EA/household) via the production eligible frame rebuilt from the finalized `hr_<yr>_final.rds` with the unchanged production `build_eligible` recipe (five static 2000 covariates, complete cases).
- In-chunk assertions verify, for all seven 10 km waves: eligible-frame counts equal cached meta counts; `n_matched = 2 × n_treated`; pair indices hit Treatment/Control rows respectively; the matched-file treated and control keys equal the allocation keys; matching weights are identically 1; the weighted outcome has no missing values.
- Outcomes are aligned by household identifier within each pair; the reported Wilcoxon p-value is now the **paired** signed-rank test, coherent with the psens statistic (the old table paired an unpaired rank-sum p with a paired sensitivity bound).
- Outcome switched from the unweighted `wealth_centile_rural_simple` variant to the primary production `wealth_centile_rural_weighted` (all four occurrences).

Results (weighted outcome, actual pairs, 308–1,502 pairs per wave):

| Year | Paired Wilcoxon p | psens bounds at Γ = 1 | Bounds at Γ = 1.5 | Bounds at Γ = 2 |
|---|---:|---:|---:|---:|
| 1997 | 0.899 | [0.5505, 0.5505] | [0.0016, 0.9993] | [0, 1] |
| 2008 | 0.00013 | [0.9999, 0.9999] (strongly negative difference) | [0.0342, 1] | [0, 1] |
| 2011 | 7.6×10⁻⁸ | [0, 0] (positive difference) | [0, 0.0261] | [0, 0.6701] |
| 2013 | 0.749 | [0.6255, 0.6255] | [0, 1] | [0, 1] |
| 2016 | 0.506 | [0.2530, 0.2530] | [0, 0.9999] | [0, 1] |
| 2018 | 0.461 | [0.7696, 0.7696] | [0, 1] | [0, 1] |
| 2021 | 4.4×10⁻¹⁵ | [0, 0] (positive difference) | [0, 0.1161] | [0, 1] |

psens bounds are one-sided p-value intervals for the positive-effect direction; significance at Γ = 1 with an upper bound near 1 (2008) reflects a strongly negative paired difference. Conclusion unchanged in substance: significant paired differences at Γ = 1 in 2008, 2011, 2021, and very low robustness to hidden bias (2011 fails by Γ = 2; 2021 by Γ = 1.5; 2008's interval straddles 0.05 already at Γ = 1.5). The limitation paragraph added to the chapter states explicitly that this is an **unweighted pair-based** sensitivity: it ignores survey weights (`hv005`), examines within-wave paired levels rather than the DID double difference, and its Γ concerns treatment assignment within pairs, not the EA × wave clustered design — it is therefore not a sensitivity of the weighted DID estimate itself. `hlsens` remains outside the frozen reporting convention (chunk note updated; the old "unequal groups" justification is obsolete since the reconstructed pairs are 1:1 by construction).

## Changes-in-changes — what was wrong and what changed

- The placebo CiC chunks (5 km line 1893, 15 km line 3630) used `wealth_centile_rural_simple` while the main chunks used `wealth_centile_rural_weighted` — inconsistent definitions of the primary wealth outcome within each analysis. Both placebo chunks now use `wealth_centile_rural_weighted`; the main chunks were already correct and are untouched.
- The estimator is preserved exactly (`qte::CiC`, repeated cross-sections, `panel = FALSE`, the approved controls in `xformla`, iters 200/100, `probs = seq(0.05, 0.95, 0.05)`, `set.seed(123)`, matching weights identically 1). Its **actual weighting convention is now documented in the chapter**: `qte::CiC` has no weights argument, so the QTETs are unweighted and the survey weights used by the DID estimator are not taken into account; bootstrap SEs (200 main / 100 placebo).
- All four fits were rerun by executing the exact edited chapter chunk code (extracted from the qmd at run time, with the exact frame-build slices for `dat_5km`/`dat_15km`, guarded against any H1/H2/H3 refitting). Results:

| Arm | Period | ATE | SE | 95% CI |
|---|---|---:|---:|---|
| 5 km | main 2008–2021 | 12.44 | 3.32 | [5.92; 18.95] |
| 5 km | placebo 1997–2008 | 3.15 | 10.31 | [−17.06; 23.36] |
| 15 km | main 2008–2021 | 6.73 | 1.31 | [4.17; 9.30] |
| 15 km | placebo 1997–2008 | 19.47 | 1.88 | [15.79; 23.15] |

- 5 km: QTETs positive and significant Q5–Q70 (≈11–18 points), non-significant Q75–Q95; placebo entirely non-significant. 15 km: positive and significant Q5–Q65, non-significant beyond Q70; **placebo positive and significant across the whole distribution** — reported in the chapter as an unfavourable diagnostic for this unweighted complementary analysis, without reinterpretation.
- The stale hard-coded CiC prose (5 km main "ATE = −36.03", 15 km main "ATE = −16.36", 5 km placebo "ATE = 7.68") predates the Assignment A wealth reconstruction and B2 matched-input regeneration; it was rewritten strictly from the generated outputs, with no scientific reinterpretation. Direction is consistent with the validated C2b radius endpoint DIDs (C11 5 km `treat_post` +1.38, SE 8.12; C12 15 km +7.60, SE 5.01).
- Change attribution: placebo recomputations on the current data with the previous `_simple` outcome give 5 km 1.36 (SE 10.4) and 15 km 19.84 (SE 2.09) — the outcome-definition change shifts the placebo ATE only modestly; the difference from the historical prose values comes mainly from the regenerated upstream inputs. These previous-variant rows are exported for documentation only and are not part of the analysis.

## Validation

- Final full driver run (`Rscript --vanilla utils/run_assignment_C5a.R all`, log `private_C5a/final_all.log`, exit 0) executed against the committed chapter state: all pair-verification assertions pass for the seven waves, both chapter chunk bodies execute unmodified, and the working tree is **clean afterwards** — every exported CSV reproduces bit-identically (deterministic seeds).
- The driver executes the exact chapter chunk text (extracted from the qmd at run time with uniqueness assertions; the frame-build slices are guarded to contain the `dat_5km`/`dat_15km` pipelines and no `feols(`/`did2s(` call), so the exported results cannot drift from the chapter source.
- No H1–H3 re-estimation, no genetic matching rerun, no wealth reconstruction, no new methodological investigation, no book render. Driver dependencies discovered and fixed during the run: `sf` must be attached for `bind_rows` over the sfc geometry columns carried by the matched files (renders have sf loaded); `ggplot2` for the chunk `labs()`; the haven `hv015`/`hv025` label conflicts remain non-fatal warnings, as in handover_C4.

## Outputs

- `output/c5a_rosenbaum_pair_verification.csv` — per-wave pair-correspondence verification by household identifiers (all TRUE).
- `output/c5a_rosenbaum_results.csv` — executed specification (weighted outcome, actual pairs, paired signed-rank) and previous-specification variant (`_simple`, storage order, unpaired) for change documentation only.
- `output/c5a_rosenbaum_bounds_by_gamma.csv` — full Γ grid bounds (1 to 3 by 0.5) per wave, executed specification.
- `output/c5a_cic_results.csv` — all four CiC fits (ATE + 19 quantiles, estimates, SEs, CIs) with estimator and weighting-convention columns, plus previous-variant placebo rows.
- `output/c5a_versions.csv`, `output/c5a_input_provenance.csv` — package versions and MD5 identities of all 35 consumed input files.
- Private logs (ignored): `private_C5a/{rosenbaum,cic,final_all}.log`.
- No figures or tables were regenerated; the existing gt table is produced by the (now corrected) chapter chunk as before.

## Limitations and blockers

- The Rosenbaum analysis remains an unweighted, within-wave, pair-level diagnostic; it is not a sensitivity analysis of the survey-weighted DID estimand (now stated in the chapter).
- The 15 km CiC placebo is significantly positive across the distribution — a design diagnostic that should be weighed at author review; no trimming, reweighting or respecification was performed.
- The driver's line-based extraction of chapter slices is tied to the current chapter source; future chapter edits above those lines would shift the markers (uniqueness assertions will fail loudly rather than silently mis-extract).

## Versions

R 4.5.1; dplyr 1.2.1, tidyr/purrr/tibble/readr per installed versions; gt 1.1.0; qte and rbounds built under R 4.5.2; sf 1.0.21; ggplot2 4.0.0. Executed with `Rscript --vanilla`; no interactive-session mutation, no remote delegation.

C5a is complete. Stopping here as instructed: no child health, no migration, no full rendering.
