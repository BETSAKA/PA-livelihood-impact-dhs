# Why Our Main Wealth Estimates Changed Between September and December 2026

**Note to coauthors (draft for author review before distribution)**  
**Project:** BETSAKA — Socioeconomic Impacts of Terrestrial Protected Areas in Madagascar  
**Date:** 7 December 2026  
**Technical backing:** `change_ledger.csv`, `historical_results.csv`, and `findings_history_01.md` (archived in the internal revision audit folder)

---

## 1. The Shift in Plain Numbers

In **September 2026** (the BETSAKA conference slides and the September 12 manuscript draft), our headline finding was no detectable average wealth effect of protected areas (PAs) within 10 km, alongside an apparent negative effect at horizons beyond 10 years:

- **Primary 2×2 DID (2008–2021, 10 km):** **+1.74 rural wealth centiles** (SE 5.72, n = 6,960; reported as +1.7; 95% CI spanning zero); 1997–2008 placebo **+3.30** (SE 8.78, n = 3,672).
- **Staggered static `did2s`:** **+4.52 centiles** (SE 4.23, n = 4,246), with a dynamic bin beyond 10 years of **−50.21** (SE 18.00, p < 0.01).

In our **final December 2026 production results** (same 0–100 rural wealth centile outcome, 10 km exposure domain, EA × survey-wave clustering), both headline estimators are positive and their 95% confidence intervals exclude zero, though uncertainty remains wide:

- **Primary 2×2 DID (2008–2021, 10 km):** **+13.05 centiles** (SE 6.17, 95% CI [0.89, 25.22], p = 0.036, n = 5,130 across 187 clusters); 1997–2008 placebo **−3.41** (SE 9.78, 95% CI [−22.80, 15.98], p = 0.728, n = 2,742).
- **Staggered static `did2s` (7 waves):** **+9.00 centiles** (SE 4.23, 95% CI [0.72, 17.29], p = 0.033, n = 11,214 across 437 clusters); no negative long-horizon collapse (bin +5 is +17.40, SE 9.56).

These numbers measure **relative rank in Madagascar's rural wealth distribution**, not household income, consumption, or absolute poverty reduction. The change was not produced by selecting specifications after inspecting results, nor by the December audit's robustness checks. It resulted from three chronological stages of bug fixes, data updates, and design realignments between October and early December.

---

## 2. Chronological Summary of What Changed

| Stage (Date) | 2×2 Endpoint (2008–2021) | 2×2 Placebo (1997–2008) | Staggered Static (`did2s`) | Main change introduced |
|---|---:|---:|---:|---|
| **Sept 2026 baseline** | +1.74 (5.72), n = 6,960 | +3.30 (8.78) | +4.52 (4.23), n = 4,246* | Old WDPA snapshot; broken matching; 3 SPEI & no static controls; *controls dropped in static `did2s`* |
| **Early Oct 2026** (Oct 3–5) | +7.85 (5.65), n = 5,512 | −3.93 (9.35) | +1.84 (2.24), n = 11,919 | **Coding/data fixes + PAP controls + curated WDPA update** (removed 15 old parks from Treatment; fixed `did2s` NA bug & MICS join) |
| **Mid-Oct – Nov 2026** (Oct 8 – Nov 19) | +4.40 (4.87), n = 15,001 | −4.50 (7.32) | +0.31 (3.88), n = 36,519 | **Empirical strategy detour:** ATT cardinality matching (large control pool) + canonical Gardner cohort+year FE |
| **Nov 25–27** (audit under cardinality) | +6.10 (5.11), n = 15,652 | −4.70 (7.79) | +5.45 (3.63), n = 38,348 | **PA legal-date audit** (individual legal acts vs. blanket 2008 proxy) + Nosivolo corridor exclusion (held under cardinality) |
| **Dec 1–2 AM** (genetic v2, old dates) | +9.56 (5.87), n = 5,512 | −0.48 (8.99) | +3.67 (4.59), n = 11,890 | **Empirical strategy realignment:** return to PAP 1:1 genetic matching v2 (isolated from legal dates) |
| **Dec 2 PM – Dec 3** (combined) | **+13.05 (6.17)**, n = 5,130 | −3.41 (9.78) | **+10.31 (4.23)**, n = 11,177 | **Ported PA legal-date audit + Nosivolo exclusion onto genetic matching v2** (first crossing of 5% threshold) |
| **Dec 4–6 Final** (post-MICS fix) | **+13.05 (6.17)**, n = 5,130 | −3.41 (9.78) | **+9.00 (4.23)**, n = 11,214 | **Data correction:** removed 1,532 non-interviewed MICS 2018 records & cleanly rematched 2018 (staggered only: −1.31) |

*Detailed commit hashes, formulas, and diagnostics are archived in `change_ledger.csv` and `historical_results.csv`.*

### What demonstrably explains the shift — and what remains bundled

1. **Early-October coding and data corrections (`+1.74 → +7.85` on 2×2; `−50.21` long-run artifact eliminated — bundled attribution):**
   - *Coding corrections:* In September, static `did2s` silently dropped **all control households** (`n = 4,246` vs. `8,493` in the event study) because `STATUS_YR` was `NA` for controls, turning the treatment indicator `NA`. In addition, the event study clustered on cluster ID alone (pooling across waves), chapter 04 accidentally joined MICS 2018 to the 2021 wealth file, and `MatchIt` silently discarded `GenMatch` weights. Fixing these bugs restored controls (`n = 11,919`) and eliminated the spurious `−50.21` tail.
   - *Control harmonization to the pre-analysis plan (PAP):* September regressions controlled for three annual drought terms (`t−2, t−1, t`) and omitted the five static 2000 matching covariates. On October 4, controls were aligned with the PAP (**prior-year SPEI `t−1` only plus the five static matching covariates**).
   - *PA data correction:* Replacing the partial September WDPA snapshot with the curated dynamic PA database removed **15 spurious sites** from the treatment universe — notably real pre-2008 parks misdated as 2011–2017 creations (Bemaraha, Zahamena, Manongarivo, Analamerana, Andohahela, Ankarana, Marotandrano, plus superseded polygons) — reducing the 2008–2021 matched sample from 6,960 to 5,512.
   - *Honest limit on attribution:* These early-October fixes landed together, so we do not claim a clean single-factor decomposition of the `+6.11`-centile 2×2 jump. However, an accidental one-day error in December (temporarily re-adding SPEI `t−2` and `t` on the finalized sample) lowered the 2×2 estimate by `−8.38` centiles (`+13.05 → +4.68`) while barely moving staggered `did2s` (`+9.00 → +8.72`). This indicates that aligning SPEI controls to the PAP is a highly plausible major contributor inside the October bundle, alongside removing misclassified pre-2008 parks.

2. **Matching design: cardinality detour vs. PAP 1:1 genetic matching (`+5.16` to `+6.95` on 2×2; `+3.37` to `+4.86` on staggered — directly isolated):**
   - In October, we temporarily replaced broken legacy genetic matching with **ATT cardinality profile matching**, which kept a much larger control pool (`n = 15,001` in 2×2; `36,519` across 7 waves) and shrank estimates to `+4.40` (2×2) and `+0.31` (staggered).
   - On December 1–2, we returned to the PAP's **1:1 genetic matching** design via a custom two-step implementation (`matching_v2.R`, fixing `MatchIt`'s weight-discard bug and retaining 100% of treated households). Holding October PA dates and controls completely fixed, switching from cardinality to 1:1 genetic matching raised the 2×2 estimate by **+5.16 centiles** (`+4.40 → +9.56`, still crossing zero) and staggered static by **+3.37** (`+0.31 → +3.67`, still null). Under the later legal-date audit, the same matching switch shifted estimates by **+6.95** (2×2) and **+4.86** (staggered).

3. **PA legal-date audit and Rivière Nosivolo exclusion (`+1.70` to `+3.49` on 2×2; `+5.14` to `+6.64` on staggered — directly isolated):**
   - The updated October dynamic WDPA assigned 26 new-generation PAs to the blanket temporary-protection order `18633/2008` (17 Oct 2008). A November legal/archival review found that this order's annexes are map-only and do not allow verifiable site-by-site attribution (and corrected CNLEGIS metadata errors on several decrees). We therefore adopted each PA's **first individually attributable legal act** (nominative temporary order, management delegation, or permanent decree), shifting most treated sites from cohort 2009 (`35 → 5` PAs) to cohort 2015 (`4 → 31` PAs), while keeping the blanket chronology as a documented historical reference and permanent decrees as an institutional sensitivity.
   - We also excluded the linear river corridor **Rivière Nosivolo** (average width ~140 m, incompatible with a 10 km area buffer), which had single-handedly created a 1-cluster, 32-household pre-trend spike (`+23.58` / `+29.33`) in event-time bin `−4/−3`. A dedicated counterfactual confirmed that excluding Nosivolo itself changed headline estimates by only ~0.3–0.4 centiles; **the legal-date re-timing of blanket-2008 PAs drove almost all of the `+5.14` to `+6.64` staggered increase**, while Nosivolo removal removed the single-cluster pre-trend artifact.
   - Crucially, **neither returning to 1:1 genetic matching alone (`+9.56` / `+3.67`) nor the legal-date audit alone under cardinality matching (`+6.10` / `+5.45`) crossed the 5% threshold**; only their combination on December 2 produced `+13.05` (2×2) and `+10.31` (staggered).

---

## 3. What the December Revision Added — and What Remains Uncertain

The final December audit (cleaning MICS 2018 and adding robustness suites) **did not generate the positive wealth finding**:
- **MICS 2018 completion fix:** Removing 1,532 non-interviewed listed rural households (`HH46 != 1`, zero weights) and cleanly rematching 2018 left the 2008–2021 endpoint **completely unchanged** (`+13.05`, since MICS is not in the 2×2) and **slightly lowered** the staggered estimate from `+10.31` to **`+9.00`** (SE 4.23).
- **Stability across measurement, weighting, and controls:** Alternative rural-specific centiles (`+11.83` / `+8.43`), fractional cluster weights (`+12.59` / `+8.80`), approximate post-match calibration (`+13.31` / `+9.34`), and dropping all regression covariates (`+12.19` / `+8.88`) all remain close to the main estimates.
- **Genuine uncertainties we must report transparently:**
  - *Fixed-scale assets vs. relative ranks:* Pooled asset scores on a fixed scale are positive but imprecise — Index A (34 items, 7 waves): `+0.22` SD (SE 0.15, p = 0.155) endpoint / `+0.14` SD (SE 0.10) staggered; Index B (72 items, 6 waves): `+0.16` SD (SE 0.16) / `+0.12` SD (SE 0.11).
  - *Sensitivity to exposure radius and counterfactual:* Estimates vary meaningfully across radii — **5 km** gives `+1.38` (SE 8.12) endpoint and **−4.20** (SE 5.93) staggered; **15 km** gives `+7.60` (SE 5.01) endpoint and `+6.10` (SE 3.34) staggered — and are smaller/imprecise under unmatched adjustment (`+9.28`, SE 5.36), entropy balancing without matching (`+9.47`, SE 4.93), default `GenMatch` (`+5.80`, SE 4.35), and permanent-decree dating (`+7.83`, SE 4.21).
  - *Identification caveats:* Wide confidence intervals, low placebo power (SE 9.78), nominal 2008 baseline timing (276 matched households interviewed shortly after Dec 2008 orders), EA-level clustering (broader spatial dependence deferred), and legal onset not equating to observed operational management.

---

## 4. Consequential Updates to Secondary Analyses

- **H2 (Local dispersion, not elite capture):** The preregistered signed within-cluster z-score (`+0.034`, SE 0.017, BH p = 0.098) has mechanical zero mean and unit SD within clusters and **cannot measure inequality**. Corrective full-cluster SD models (187 / 437 EA-wave clusters) are imprecise and statistically indistinguishable from zero (rural centile SD: `−2.12`, SE 1.63, BH p = 0.385 endpoint; `−1.88`, SE 1.11 staggered; Index A SD: `−0.024`, SE 0.092 endpoint). This neither demonstrates rising inequality nor rules out elite capture.
- **H3 (Strict vs. multiple-use PAs):** Re-estimated in a single pooled model against common controls. The strict-minus-multiple-use contrast is imprecise (`+10.19`, SE 14.10, p = 0.471 endpoint; `+7.23`, SE 9.78 staggered). Only four strict PAs exist in the analytical sample (one in the placebo), and the strict-PA placebo is strongly negative (`−20.22`, SE 7.33, p = 0.007; contrast `−18.49`, p = 0.049). H3 is therefore **inconclusive** and cannot support causal governance claims.
- **Migration and household composition (exploratory):** Across seven newly added outcomes (recent in-migration, urban-origin in-migration, children living elsewhere, household size, adults 15–49, male share, temporary absence), **none is statistically significant** (all MHT-adjusted p-values large). Restricting the 2×2 wealth endpoint to households with complete female residence histories (`+12.80`, SE 6.54, n = 3,857) or no recorded post-2008 arrivals (`+12.91`, SE 6.56, n = 3,316) yields nearly identical point estimates. This weakens the hypothesis that recorded recent in-migration drives the wealth shift, though repeated cross-sections still cannot observe whole-household out-migration or departed households' baseline wealth.
- **Child health (withdrawn):** The exploratory child-health chapter was **withdrawn before running any new models** due to scope, cross-survey measurement comparability, subsampling, and identification limitations — not because of statistical significance.
