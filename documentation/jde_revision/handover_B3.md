# Assignment B3 handover: weighting-variant integration (fractional matching and approximate entropy calibration)

Scope executed (only): the remaining weighting components of Assignment B
(protocol §"Fractional matching and approximate calibration") — production
integration of the validated fractional-matching and approximate-calibration
utilities, their application to all applicable radius-wave combinations, the
consolidated validation table, the matching/weighting section of the QMD
reproduction book, and the B2 wording correction. No method redesign, no
effect estimation, no genetic-matching reruns, no renders, no manuscript
changes, no Assignment C work. B2's matching outputs (21 `data_matched_*` +
`matching_result_*` caches, original pair allocations) are untouched.

## Production files

| File | Status | Content |
|---|---|---|
| `utils/fractional_matching_weights.R` | new (commit `68e9cb8`) | Validated fractional redistribution adopted **verbatim** from `documentation/check_naresp_matching/fractional_matching_weights.R` (validated logic unchanged; header adapted to production status). |
| `utils/entropy_calibration_functions.R` | new (commit `59757b5`) | Validated solver suite adopted **verbatim** from `documentation/check_combined_balance/entropy_calibration_functions.R`: `entropy_balance_approx()` (nloptr SLSQP on the concave dual, CCSAQ fallback), `dual_bound_approx()` (independent duality-gap certificate), `entropy_balance_exact()` (kept for validation comparisons only — exact calibration is **not** a production specification), ESS/concentration helpers. |
| `utils/jde_matched_weights.R` | new (commits `68e9cb8`, `59757b5`; corrected in the final B3 commit) | Common weighted loader, `jde_matched_weights(year, radius, weighting, ...)` with explicit `weighting` argument (`"original"` default / `"fractional"` / `"approx_calibrated"`) and `radius` (`"10km"`/`"15km"`/`"5km"`); plus `jde_smd_denominator(year, radius)` (production treated-eligible-SD denominator, fixed across specifications) and the constants `JDE_MATCHING_VARIABLES`, `JDE_WAVES`, `JDE_SVY_SCALE`. Final correction: the calibrated control weights are assigned **positionally** (`out$w_all[!tr] <- as.numeric(w_cal)`) instead of through `ifelse()`, whose recycling/length semantics were fragile. |
| `utils/jde_validate_weighting.R` | new (commit `7fe2682`; strengthened in the final B3 commit) | Read-only validation of all applicable combinations + consolidated diagnostic table. Final addition: an elementwise correspondence check of the returned control weights against an independent solver run on the same inputs (diff must be exactly 0 for solved waves; ≤ 1e-6 where the original weights were kept exactly), folded into `solver_ok`. |
| `utils/jde_test_matched_weights.R` | new (final B3 commit) | Lightweight regression test (`Rscript --vanilla utils/jde_test_matched_weights.R`): sources the loader into a private environment, overrides `jde_matching_arms()` to point at synthetic data in a temp directory (no production data read/written), and exercises `approx_calibrated` with **interleaved treated and control rows** — solver path (band violated) and exact-keep path. Verifies, recomputed from the returned dataset: elementwise correspondence of returned control weights with an independent solver run (by household key), `w_all == w_svy × weights` exactly, treated weights unchanged, total control weight preserved, \|SMD\| ≤ 0.1, and ESS agreement. |
| `05-matching.qmd` | appended section (docs commit) | New section "Variantes de pondération du matching (spécifications alternatives)": the three specifications, loader usage, weight-column conventions, double-multiplication warning, pair-based caveat, and two rendered consolidated diagnostic tables (fractional ×21, calibration ×7; chunk code tested standalone, ~8 s total). No other chapter or section touched. |
| `documentation/jde_revision/handover_B2.md` | wording correction (docs commit) | Survey-weight explanation fixed: survey weights are **constant within** survey clusters in the validated inputs and vary **between** clusters (previously implied the opposite); the residual combined-weight imbalance arises because combined weighting reweights clusters relative to each other. |

## Interface and weight-column conventions (for Assignment C)

`source("utils/jde_matched_weights.R")` then
`jde_matched_weights(year, radius = "10km", weighting = "original")`.

- Same convention for every specification: `w_svy = hv005/1e6` (plain
  numeric; `hv005` itself may carry haven labels), `w_match` = matching-side
  weight, mirrored in `weights`, and `w_all = w_svy × w_match` = **the
  estimation weight**. Regressions must use `w_all` (or the `w_svy * weights`
  identity) and must never multiply `w_all` by the survey weight a second
  time; the existing chapter identity `w_all = w_svy * weights` therefore
  keeps working unchanged for all three specifications.
- `"original"` (default): the cached `data_matched_<yr><suffix>.rds`
  unchanged (`weights` = production matching-weight column, verified == 1).
- `"fractional"`: all eligible interviewed households of every retained
  cluster; `weights` carries the fractional matching weight; treated
  households keep weight exactly 1. Same schema as `data_matched` (plus
  `matching_weight_frac`).
- `"approx_calibrated"`: original matched rows; `w_all` = original combined
  weight for treated, entropy-calibrated combined weight for controls;
  `w_match`/`weights` = `w_all / w_svy` (the calibration acts on combined
  weights — the survey × matching decomposition of the factor is a
  convention, the product is the entropy solution); `cal_factor` =
  `w_all / w_all_orig`. Rejected with a clear error for non-10 km arms.
  Diagnostics (solver status, constraint violation, KL, dual bound/gap,
  treated-weights check) returned in `attr(d, "cal_diagnostics")`.
- Weights are generated **deterministically on load** from the finalized
  upstream (`hr_<yr>_final[<_15km|_5km>].rds`) and matching inputs — no
  separate cached datasets, no dependence on the private diagnostic caches
  (`c1`–`c3` are used only as reproduction cross-checks in validation).
- Pair-based analyses (Rosenbaum `psens` in chapter 10, matching-quality
  diagnostics in 05/10) must keep using the original pair allocation
  (`matching_result_<yr><suffix>.rds`, `$pair_index_treated/control`) —
  never the fractional or calibrated datasets. No global switches were
  introduced; nothing downstream changes behavior unless it calls the loader
  with a non-default `weighting`.
- 5 km covariate names (`*_1999`) are harmonized to `*_2000` inside the
  loader, as in the production matching code.

## Application and validation results

Run: `Rscript --vanilla utils/jde_validate_weighting.R` (read-only; log and
full CSVs in `documentation/jde_revision/private_B/`:
`validate_weighting_B3.log`, `weighting_validation_B3.csv`,
`calib_validation_B3.csv`, `consolidated_B3.csv`). After the final
positional-assignment correction the validator was rerun against the
pre-correction CSVs: the fractional and consolidated results are
byte-identical, and the calibration results are identical except for the two
new elementwise-correspondence columns (`elementwise_solver_diff` = 0 and
`elementwise_ok` = TRUE in all seven waves). The regression test
(`utils/jde_test_matched_weights.R`) passes in both of its cases.

**Fractional matching — 21/21 combinations PASS.** Independent checks: the
retained-cluster set is identical to the matched-cluster set in every
combination; every eligible treated household is retained with matching
weight exactly 1 and unchanged survey weight; matched keys ⊂ fractional keys;
per-cluster aggregate matching and combined weights preserved (max relative
error 0 and 2.2e-16); covariate SMDs identical under both weighting
conventions (max abs difference 3.6e-16 — exact, because matching covariates
are constant within clusters and cluster weight totals are preserved);
survey weights and GROUP verified constant within clusters in every
combination. Control **household** ESS rises with the enlarged sample,
control **cluster** ESS is unchanged (cluster totals preserved), treated ESS
is unchanged by construction:

| combo | matched → fractional households | retained clusters | ESS hh ctrl orig → frac | ESS cl ctrl (orig = frac) |
|---|---|---|---|---|
| 10km-1997 | 616 → 796 | 24 | 274.7 → 339.4 | 9.69 |
| 10km-2008 | 2,126 → 2,476 | 83 | 849.0 → 923.7 | 30.33 |
| 10km-2011 | 818 → 918 | 31 | 193.8 → 200.1 | 6.65 |
| 10km-2013 | 1,448 → 1,600 | 51 | 419.0 → 439.1 | 13.76 |
| 10km-2016 | 1,210 → 1,303 | 41 | 406.6 → 412.7 | 12.95 |
| 10km-2018 | 1,992 → 2,409 | 103 | 821.9 → 874.2 | 36.86 |
| 10km-2021 | 3,004 → 3,241 | 104 | 1,132.8 → 1,206.4 | 37.50 |
| 15km-1997 | 998 → 1,287 | 39 | 462.2 → 578.5 | 19.48 |
| 15km-2008 | 3,256 → 3,692 | 123 | 1,137.7 → 1,182.2 | 38.91 |
| 15km-2011 | 1,292 → 1,511 | 50 | 301.6 → 340.2 | 11.14 |
| 15km-2013 | 1,764 → 1,938 | 62 | 486.8 → 500.7 | 15.80 |
| 15km-2016 | 1,532 → 1,680 | 53 | 531.6 → 536.8 | 16.86 |
| 15km-2018 | 2,494 → 2,874 | 123 | 1,023.6 → 1,090.5 | 45.76 |
| 15km-2021 | 3,514 → 3,748 | 119 | 1,306.9 → 1,386.2 | 42.64 |
| 5km-1997 | 356 → 478 | 14 | 166.8 → 221.8 | 6.22 |
| 5km-2008 | 1,092 → 1,279 | 42 | 387.0 → 412.6 | 13.45 |
| 5km-2011 | 566 → 656 | 21 | 133.6 → 135.8 | 4.37 |
| 5km-2013 | 758 → 820 | 26 | 240.3 → 246.2 | 7.70 |
| 5km-2016 | 828 → 859 | 27 | 350.9 → 353.0 | 11.11 |
| 5km-2018 | 1,478 → 1,794 | 77 | 602.9 → 639.7 | 27.52 |
| 5km-2021 | 1,576 → 1,730 | 56 | 629.9 → 683.1 | 21.50 |

**Approximate entropy calibration — 7/7 (10 km) PASS.** Weights recomputed
from finalized inputs; 2018's original weights already satisfy the band and
are kept exactly (KL = 0, factor 1.000 — reproducing the audit). All other
waves solved (SLSQP status 3, FTOL reached) with max |SMD| ≤ 0.1, total
control combined weight preserved (max relative deviation 1.7e-16), treated
combined weights identical (exact), all weights finite and positive, cluster
support unchanged, and duality gaps ≤ 4.385e-06 (criterion 5e-6, consistent
with the audit's ≤ 4.4e-6). After the final positional-assignment correction,
the returned control weights correspond **elementwise** to an independent
solver run on the same inputs (max |difference| = 0 in every wave, including
2018 on the kept-exact path), and all SMDs, total weights and ESS values
reported below are recomputed from the returned datasets, not from the solver
diagnostics. The recomputed diagnostics **reproduce the audit
results (`c1`/`c3`) exactly** to floating-point precision (reproduction
errors ≤ 1.2e-16 on max|SMD|, ESS, factor max, cluster share; KL and duality
gaps identical):

| wave | orig feasible | max\|SMD\| orig → cal | ESS hh ctrl orig → cal | ESS cl ctrl orig → cal | factor max | max ctrl-cluster share | KL | dual gap |
|---|---|---|---|---|---|---|---|---|
| 1997 | no | 0.108 → 0.100 | 274.7 → 275.7 | 9.69 → 9.72 | 1.007 | 0.168 | 0.007 | −1.6e-10 |
| 2008 | no | 0.194 → 0.100 | 849.0 → 830.4 | 30.33 → 29.33 | 1.195 | 0.083 | 4.30 | 7.3e-09 |
| 2011 | no | 0.335 → 0.100 | 193.8 → 116.2 | 6.65 → 5.69 | 6.551 | 0.339 | 116.6 | 4.4e-06 |
| 2013 | no | 0.326 → 0.100 | 419.0 → 374.6 | 13.76 → 12.16 | 1.555 | 0.165 | 29.1 | −2.8e-08 |
| 2016 | no | 0.348 → 0.100 | 406.6 → 396.7 | 12.95 → 12.53 | 1.464 | 0.180 | 31.0 | 6.9e-08 |
| 2018 | **yes** | 0.085 → 0.085 | 821.9 → 821.9 | 36.86 → 36.86 | 1.000 | 0.046 | 0 | n/a (kept exactly) |
| 2021 | no | 0.234 → 0.100 | 1,132.8 → 1,112.4 | 37.49 → 36.31 | 1.558 | 0.056 | 23.6 | −1.3e-08 |

The 2011 concentration is documented as instructed and left untouched:
~34 % of control weight in one cluster, four of five band constraints active,
household ESS −40 % (treated-side ESS unchanged; not interpreted as power).
Tolerance unchanged, no trimming, no excluded waves.

**Consolidated diagnostic table** (all 21 radius-wave combinations ×
{original, fractional} plus the seven 10 km × approx_calibrated):
household/cluster counts, treated retention, max |SMD| under the final
estimation weights (production denominator), household and cluster ESS by
treatment group, total weights by treatment group, and maximum household and
cluster weight shares — full CSV `private_B/consolidated_B3.csv`; rendered
compact versions in 05-matching.qmd. No discrepancies to report: every
invariant passed at machine precision.

## Generated outputs and provenance

- No new derived datasets: alternative weights are generated on load.
- `documentation/jde_revision/private_B/` (gitignored): validator log and
  the three CSVs above (aggregate diagnostics only, no household identifiers
  or microdata).
- `05-matching.qmd` gains the weighting-variant section with two tables
  computed on the fly from the loader (self-contained, no private-cache
  dependence). **Not rendered** in this assignment (Assignment D renders);
  the chunk code was executed and verified via standalone `Rscript` probes
  first.

## Commits (branch `jde-submission-revision`, base `96539e7`)

- `68e9cb8` feat: fractional matching weight utility and common weighted loader (B3)
- `59757b5` feat: approximate entropy calibration utility (B3)
- `7fe2682` test: consolidated weighting validation across all radius-wave-specification combinations (B3)
- `727c4df` docs: weighting-variant section in the matching chapter, B2 wording fix, B3 handover
- final correction commit(s): positional assignment of the calibrated control weights + interleaved regression test + validator elementwise check; handover update — see `git log` (exact hashes recorded in the progress file when created)

No household data, identifiers, private logs or diagnostic caches committed
(`data/*`, `documentation/*` and `*.md` are ignored; the only force-added
tracked files are this handover and the already-tracked handover_B2.md
edit; the 05-matching.qmd edit is tracked normally).

## Remaining limitations / notes for Assignment C and D

- The QMD weighting section is edited but **not rendered**; chapter-5 prose
  counts elsewhere still describe the pre-B2 six-wave results (B2 note
  stands; refresh at Assignment D).
- The fractional household count in retained treated clusters includes
  eligible treated households only (all retained, weight 1); control-side
  fractional weights absorb the within-cluster redistribution. Treated
  clusters contribute no matched controls in these data (GROUP is constant
  within clusters — verified in every combination), which is why the
  validated function's treated-cluster check passes exactly.
- `approx_calibrated` recomputes the SLSQP solution on each load
  (deterministic; ~1 s per wave). Assignment C should load once per
  specification/wave and reuse the frame, and use `check_dual = FALSE` in
  bulk loads if the certificate is already on record.
- Exact post-matching entropy calibration remains archived only
  (`entropy_balance_exact()` present in the utility for validation
  comparisons; not a production specification).
- `private_A/artifact_manifest.csv` intentionally not updated (B1 note
  stands). The superseded 15 km consolidated cache can be deleted once the
  author confirms the new matching set (B2 note stands).
