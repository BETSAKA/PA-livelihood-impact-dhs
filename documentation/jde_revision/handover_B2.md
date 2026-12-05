# Assignment B2 handover: genetic matching regeneration and radius harmonization

Scope executed (only): the genetic-matching and radius-harmonization component of Assignment B
(protocol §"Existing genetic matching and radius harmonization"). All 21 radius-wave combinations
(10/5/15 km × 1997/2008/2011/2013/2016/2018/2021) now have finalized matching inputs built on
Assignment A's finalized upstream data. No fractional weighting, no entropy calibration, no
treatment-effect estimation, no renders, no manuscript content changes. MICS 2018 enters all
three arms for the first time, filtered to completed interviews upstream (A/B1).

## Cache decisions (per arm/wave)

Compatibility of every existing cache was verified against the finalized upstream inputs
(`utils/jde_matching_refresh.R`, stage `verify`; log/CSV
`documentation/jde_revision/private_B/verify_cache_B2.{log,csv}`). For each cache the eligible
frame was rebuilt from the finalized hr file (arm-specific production recipe) and checked against:
(a) cached meta counts (n_total/n_eligible/n_treated/n_control); (b) frozen algorithm parameters
(`genetic_optimized_v2`, seed 20260301+year, pop.size 200, max.generations 50, wait.generations 5,
five static 2000 covariates, caliper 0.25 with the preregistered ×1.5 widening remedies);
(c) cached covariate weights positive and finite; (d) **exact greedy re-derivation** — running
the untouched production step 2 with the cached weights at the recorded final caliper factor
reproduces `matching_result$pair_index_treated`/`pair_index_control` elementwise; (e) every
cached matched household's covariates, GROUP and survey weight equal the finalized hr rows by
key (max absolute difference 0); (f) re-derived SMDs identical to the cached meta (diff 0).

- **18 present caches** (10 km × 6 ex-2018 waves; 15 km × 6; 5 km × 6): all COMPATIBLE —
  allocations reused unchanged, no genetic optimization rerun. (All caches predate A's final
  regeneration chronologically, but the finalized inputs proved identical for these waves, so
  reuse is exact, not approximate.)
- **10 km 2018**: the production cache was contaminated (11,821 eligible incl. 1,253
  non-interviewed). The validated corrected cache
  (`documentation/check_naresp_matching/cache_2018_corrected/`, findings_matching_02 §E) was
  verified against the finalized `hr_2018_final.rds` (eligible frame key- and order-identical;
  all checks above pass) and **adopted** into `data/derived/` under standard names: 10,568
  eligible, 996 treated, 1,992 matched, caliper factor 0.375 (one preregistered widening step),
  max |SMD| 0.0184, seed 20262319, zero non-interviewed/zero-weight households — reproducing the
  audit reference exactly.
- **15 km 2018 and 5 km 2018**: no cache existed (the robustness arms previously stopped at
  2016) — genetic matching run once each with the production algorithm, covariates, tuning, seed
  20262319 and all-treated retention:
  - 15 km: 9,626 eligible, 1,247 treated, **2,494 matched**; genoud 26.5 min, converged at
    generation 3 (wait.generations limit); final caliper factor 0.25 — **no widening needed**;
    max |SMD| 0.0893 (≤ 0.1).
  - 5 km: 11,778 eligible, 739 treated, **1,478 matched**; genoud 26 min, converged at
    generation 6 (12 run); final caliper factor 0.25 — no widening; max |SMD| 0.0703 (≤ 0.1).

All `data_matched_<yr><suffix>.rds` (21 files) were rebuilt from the finalized hr inputs at the
cached/verified pair indices (full current hr schema + `treatment` + `weights = 1`), so outcome
and metadata columns are current everywhere — no stale household records. Original household
pair allocations are preserved untouched in the `matching_result_*` files
(`pair_index_treated[i]` ↔ `pair_index_control[i]`; note the `data_matched` control block is
stored sorted by frame position and does not itself encode the pairing — the pair indices are
the pair identifiers for pair-based analyses, and they were verified against the finalized
frames household by household).

## Production-code updates

- `10-sensitivity-checks.qmd` (both matching chunks): wave loop extended to all seven waves,
  5 km and 15 km arms (author-approved; the automatic scope guard had initially blocked the
  edit). With the finalized caches in place the chunks reuse them unchanged (`need_overwrite`).
- `05-matching.qmd` (10 km): unchanged — already iterates seven waves and reuses caches; the
  2018 products it reads are now the adopted corrected ones.

## Validation (21/21 combinations)

`utils/jde_validate_matching.R` (read-only; full CSV
`documentation/jde_revision/private_B/matching_validation_B2.csv`, log `validate_B2_final.log`):

- Unique household keys (wave/EA/household), valid positive survey weights, matching weights
  exactly 1 (the production matching-weight column, confirmed not assumed).
- MICS 2018: zero non-interviewed households in every matched sample (2018 checked explicitly).
- All eligible treated households retained in every combination (n_matched = 2 × n_treated).
- Matched rows consistent with the finalized upstream outcomes, covariates and treatment
  classifications by key (max diff 0 on matching covariates, hv005, GROUP; wealth columns
  current by construction of the rebuild).
- Balance, matching-only weights, production SMD denominator (SD of the treated group in the
  eligible sample, fixed within wave/arm): 18/21 within the registered 0.1 criterion; three
  pre-existing widened-caliper combinations exceed it and are **flagged, not retuned** (the
  preregistered widening remedy was already exhausted at cache time): 15 km-1997 (0.184),
  15 km-2013 (0.130), 5 km-2011 (0.105).
- Balance, combined survey × matching weights, same denominator: residual combined-weight
  imbalance is material in several combinations (table below) — reported honestly as
  instructed; NOT corrected here. This is a property of survey weighting across
  clusters — in the validated inputs survey weights are constant within survey
  clusters but vary between clusters — so combined weighting reweights clusters
  relative to each other; it is not a matching failure, and is the input to the
  later approximate-calibration component of Assignment B.
- Household and cluster ESS under both weightings (table below). Cluster ESS falls under
  combined weights because survey weights vary between clusters (they are constant within
  clusters); not interpreted as power.

| combo | eligible | treated | matched | max\|SMD\| match | max\|SMD\| comb. | ESS hh match | ESS hh comb. | ESS cl match | ESS cl comb. |
|---|---|---|---|---|---|---|---|---|---|
| 10km-1997 | 4,007 | 308 | 616 | 0.039 | 0.108 | 616 | 560 | 19.5 | 18.6 |
| 10km-2008 | 10,760 | 1,063 | 2,126 | 0.049 | 0.194 | 2,126 | 1,578 | 72.1 | 53.7 |
| 10km-2011 | 5,026 | 409 | 818 | 0.046 | 0.335 | 818 | 371 | 28.0 | 12.3 |
| 10km-2013 | 5,179 | 724 | 1,448 | 0.014 | 0.326 | 1,448 | 872 | 46.7 | 28.0 |
| 10km-2016 | 7,775 | 605 | 1,210 | 0.062 | 0.348 | 1,210 | 795 | 38.3 | 25.2 |
| 10km-2018 | 10,568 | 996 | 1,992 | 0.018 | 0.085 | 1,992 | 1,536 | 87.2 | 66.5 |
| 10km-2021 | 12,239 | 1,502 | 3,004 | 0.076 | 0.234 | 3,004 | 2,261 | 98.6 | 74.0 |
| 15km-1997 | 3,454 | 499 | 998 | 0.184* | 0.175 | 998 | 921 | 31.6 | 30.5 |
| 15km-2008 | 9,867 | 1,628 | 3,256 | 0.065 | 0.134 | 3,256 | 2,299 | 110.3 | 77.2 |
| 15km-2011 | 4,773 | 646 | 1,292 | 0.058 | 0.267 | 1,292 | 590 | 43.2 | 19.9 |
| 15km-2013 | 4,734 | 882 | 1,764 | 0.130* | 0.642 | 1,764 | 988 | 57.3 | 31.5 |
| 15km-2016 | 7,079 | 766 | 1,532 | 0.071 | 0.175 | 1,532 | 1,054 | 48.5 | 33.3 |
| 15km-2018 | 9,626 | 1,247 | 2,494 | 0.089 | 0.210 | 2,494 | 1,933 | 108.8 | 83.3 |
| 15km-2021 | 10,941 | 1,757 | 3,514 | 0.052 | 0.252 | 3,514 | 2,599 | 114.4 | 84.1 |
| 5km-1997 | 4,393 | 178 | 356 | 0.085 | 0.150 | 356 | 333 | 10.4 | 10.1 |
| 5km-2008 | 11,982 | 546 | 1,092 | 0.047 | 0.486 | 1,092 | 741 | 36.9 | 25.0 |
| 5km-2011 | 5,546 | 283 | 566 | 0.105* | 0.535 | 566 | 304 | 18.5 | 9.8 |
| 5km-2013 | 5,685 | 379 | 758 | 0.055 | 0.497 | 758 | 448 | 24.2 | 14.2 |
| 5km-2016 | 8,592 | 414 | 828 | 0.038 | 0.329 | 828 | 561 | 26.1 | 17.7 |
| 5km-2018 | 11,778 | 739 | 1,478 | 0.070 | 0.136 | 1,478 | 1,123 | 64.5 | 49.0 |
| 5km-2021 | 13,807 | 788 | 1,576 | 0.077 | 0.512 | 1,576 | 1,105 | 52.6 | 36.9 |

\* pre-existing widened-caliper combinations, flagged not retuned.

## Commits (branch `jde-submission-revision`, base `812eb0e`)

- `796d4cf` feat: verify and adopt matching caches against finalized upstream inputs (B2)
  (`utils/jde_matching_refresh.R`).
- `4d2bf40` feat: run 5 km and 15 km matching over all seven survey waves (B2)
  (`10-sensitivity-checks.qmd`, two `yrs` vectors only).
- `59f4693` test: matching validation across all 21 radius-wave combinations (B2)
  (`utils/jde_validate_matching.R`).

No household data, identifiers or private logs committed (`data/*` and `documentation/*`
ignored; progress file not staged).

## Commands

- `Rscript --vanilla utils/jde_matching_refresh.R verify` — cache compatibility verification.
- `Rscript --vanilla utils/jde_matching_refresh.R adopt2018` — adopt the corrected 2018 10 km cache.
- `Rscript --vanilla utils/jde_matching_refresh.R refresh` — rebuild data_matched from finalized
  inputs at cached pair indices.
- `Rscript --vanilla utils/jde_matching_refresh.R match 15km` / `match 5km` — the two new genetic
  runs (each independently resumable: completed combos are skipped).
- `Rscript --vanilla utils/jde_validate_matching.R` — full validation.
- Logs: `documentation/jde_revision/private_B/{verify_cache_B2,refresh_B2,match_15km_2018,
  match_5km_2018,validate_B2_pass1,validate_B2_final}.log`.

## Remaining items / notes

- Residual combined-weight imbalance (table) is documented and deliberately not corrected; the
  approximate post-matching calibration component of Assignment B addresses it at 10 km only.
- Chapter-10 prose counts after each matching chunk still describe the old six-wave results;
  stale rendered text to be refreshed at Assignment D. Same for any rendered tables/figures
  derived from the matching caches.
- The `data_matched` schema now carries the full finalized hr column set (A's added wealth and
  timing metadata columns included); downstream chapters use name-based selection, verified for
  06/07/08/09 usage patterns.
- `private_A/artifact_manifest.csv` intentionally not updated (B1 note stands).
- The superseded six-wave 15 km consolidated cache
  (`hr_consolidated_15km_..._.superseded_by_7wave`) can now be deleted once the author confirms
  the new matching set (B1 deferred this to B's matching work).
