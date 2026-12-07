# Why Our Main Results Changed Between September and December 2026

**Plain-language note to coauthors (draft for review before sharing)**  
**Project:** BETSAKA — Socioeconomic Impacts of Terrestrial Protected Areas in Madagascar  
**Date:** 7 December 2026

---

## 1. The Bottom Line

In **September 2026** (our BETSAKA conference presentation and manuscript draft), we reported **no detectable average wealth effect** of protected areas (PAs) within 10 km, combined with an apparent sharp drop in wealth more than ten years after creation.

In our **final December 2026 results**, both main models point to a **positive shift in relative rural wealth rank** near new protected areas — with wide uncertainty and no long-term decline:

| Headline analysis (10 km, rural wealth centiles 0–100) | September 2026 version | December 2026 final version |
|---|---|---|
| **Main 2008–2021 comparison (2×2 DID)** | **+1.7 centiles** (SE 5.7, n = 6,960; CI spans zero) | **+13.1 centiles** (SE 6.2, 95% CI [0.9, 25.2], p = 0.036, n = 5,130) |
| **Pre-treatment placebo (1997–2008)** | +3.3 centiles (SE 8.8, n = 3,672) | −3.4 centiles (SE 9.8, p = 0.728, n = 2,742) |
| **Multi-year staggered model (7 waves)** | **+4.5 centiles** (SE 4.2, n = 4,246*) | **+9.0 centiles** (SE 4.2, 95% CI [0.7, 17.3], p = 0.033, n = 11,214) |
| **Long-term dynamic estimate (≥10 years)** | **−50.2 centiles** (SE 18.0, p < 0.01) | **+17.4 centiles** (SE 9.6, p = 0.069) |

*\*In September, a coding bug silently excluded all control households from the static multi-year model.*

This shift did **not** come from searching for favorable specifications. It happened because a full audit uncovered **five substantive problems in the September version** — involving which parks were counted as "new," how creation dates were assigned, how matched control households were built, how the regressions and 2018 survey were coded, and how secondary outcomes were constructed.

---

## 2. What Was Wrong in the September Version

### 1. Longstanding pre-2008 parks were mistakenly treated as "new" protected areas
The September analysis relied on an incomplete protected-area file that misdated **15 sites**, including major longstanding parks created well before 2008 (such as Bemaraha, Zahamena, Manongarivo, Analamerana, Andohahela, Ankarana, and Marotandrano), plus superseded polygons. Counting households living near decades-old parks as "newly protected after 2008" diluted the treatment group and blurred the before-and-after comparison. Moving to the curated dynamic protected-area database removed those misclassified parks (reducing the 2008–2021 matched sample from 6,960 to 5,512 households).

### 2. Protected-area creation dates were inconsistent — and one river corridor distorted the timeline
In September, creation dates came from inconsistent database entries. An intermediate October update temporarily assigned 26 new-generation parks to a single blanket temporary-protection order from October 2008, but our archival legal review showed that this order's annexes contain only rough maps and cannot reliably identify individual parks (and also uncovered metadata errors on several official decrees). We therefore standardized the primary rule to each park's **first individually verifiable legal act** (nominative temporary order, management delegation, or permanent decree), shifting most new parks from an assumed 2009 onset to their verified 2015 decrees while retaining permanent-decree-only dating as a sensitivity check.

We also excluded **Rivière Nosivolo** — a narrow river corridor averaging ~140 meters wide for which a 10 km land buffer makes no geographic sense. That single site had produced an extreme pre-treatment anomaly from one village cluster (32 households). Excluding it barely moved average estimates (~0.3–0.4 centiles), whereas fixing the legal creation dates substantially lifted the multi-year estimate.

### 3. The matching procedure was silently failing to apply its own weights
Our pre-analysis plan (PAP) specifies 1:1 genetic matching to make treated and control households comparable on forest cover, slope, elevation, population density, and travel time. During the audit, we discovered that the standard R matching wrapper had been **silently discarding the optimized genetic weights** when forming pairs, undermining covariate balance. After briefly testing an alternative broad-pool matching design in October (which yielded smaller, insignificant estimates of +4.4 in 2×2 and +0.3 in staggered models), we built a clean, transparent implementation of the PAP's 1:1 genetic matching that actually applies the optimized weights and retains every eligible treated household.

### 4. Coding bugs broke the multi-year model, mis-aligned controls, and left un-interviewed records in 2018
Four concrete implementation errors distorted the September estimates:
- **Controls silently dropped from the multi-year model:** Because control households had no park creation year (`NA`), the treatment variable evaluated to `NA` instead of `0`, silently removing **every control household** from the static multi-year regression (`n = 4,246` instead of `~11,200`) and helping produce the spurious `−50.2` long-term tail. Standard errors in the event study were also clustered across survey waves rather than within wave-specific villages.
- **Regression controls deviated from the PAP:** September models included three overlapping annual drought indicators (including contemporaneous weather) and omitted the five baseline geographic covariates. Aligning the regressions with the PAP (prior-year drought only plus the five baseline geographic controls) removes contemporaneous-weather distortion. *(When the three-drought specification was briefly reintroduced by mistake during our December checks, the 2×2 estimate dropped from +13.1 to +4.7, showing how sensitive the 2-wave comparison is to extra drought controls.)*
- **Broken 2018 MICS survey integration:** In September, the 2018 MICS survey was mistakenly linked to the 2021 wealth file. Once fixed, a second audit found **1,532 un-interviewed listed households** (zero survey weights, placeholder scores) still inside the 2018 file. Removing them and cleanly rematching 2018 had **zero effect** on the 2008–2021 endpoint (+13.1 unchanged) and **slightly reduced** the multi-year estimate from +10.3 to **+9.0**.

### 5. Secondary analyses had structural design flaws
- **Local inequality (H2):** The pre-registered outcome (a household's standardized wealth deviation from its village average) has a mechanical mean of zero and variance of one in every village, so it cannot measure local inequality. Adding proper village-level wealth dispersion measures shows no convincing evidence of rising inequality (centile SD: −2.1, SE 1.6; fixed-scale asset SD: −0.02, SE 0.09), though wide intervals do not rule out distributional effects or elite capture.
- **Strict vs. multiple-use parks (H3):** Earlier subgroup regressions used inappropriate comparison pools. Re-estimating both park types together against common never-treated controls shows an imprecise difference (+10.2 centiles, SE 14.1, p = 0.47), only four strict parks in the entire sample (one in the placebo), and a strong adverse pre-treatment placebo for strict parks (−20.2, p = 0.007). **H3 is therefore inconclusive.**
- **Child health (withdrawn):** The exploratory child-health chapter was withdrawn **before running any new models** due to scope, survey comparability, subsampling, and identification limitations — not because of statistical results.

---

## 3. Clarification: What About the Positive Estimate Seen Right After the September PA Update?

Some coauthors may remember seeing a **statistically significant positive estimate** right after our September protected-area updates, and wonder whether that earlier result was the same positive effect we report in December (which briefly vanished in October before returning). **It was not — the numerical resemblance is a coincidence caused by two compounding bugs in the September code.**

Tracing the exact sequence clarifies what happened:

1. **Two different September snapshots existed.** The tables committed to the repository through 9 September (and shown in the BETSAKA conference slides) had not yet been re-estimated on the updated protected-area layer; they still carried the older January–May 2026 estimates (`+1.7` in 2×2; `+4.5` staggered; `−50.2` at ≥10 years). The updated protected-area pipeline (now including MICS 2018) finished generating matched datasets on **21 September**. When the unchanged September estimation script was run on those newly matched files on **4 October**, it produced a large, statistically significant positive staggered estimate: **`+11.6` centiles (SE `4.2`, `p = 0.006`)**, with strongly positive late event-study bins (`+21.7` at years 6–7 and `+24.9` at ≥10 years).

2. **Why that `+11.6` estimate was a coding artifact — not a genuine treatment effect.** Two errors interacted inside that run:
   - **All matched control households were silently dropped.** In the September script, treatment activation was defined as `survey year ≥ park creation year`. Because control households have no park creation year (`NA`), that formula evaluated to `NA` instead of `0` for every single control household. Out of `11,896` complete observations (`5,949` treated and `5,947` control — after the broken 2018 join had already dropped 85% of MICS 2018 households), the multi-year estimator silently discarded **all `5,947` control households**, leaving only the `5,949` treated-group households in the static regression (and estimating the event-study first-stage year fixed effects without any controls either).
   - **"Proposed" parks coded with placeholder year `2026` became the sole 2021 benchmark.** In the September protected-area update, sites listed as *"Proposed"* were assigned a placeholder creation year of `2026` and kept inside the treatment group (`936` households across all waves, including `241` in 2021). Because all real controls had been dropped and every actual 2008–2020 park was already active by 2021, those **`241` households near `2026` proposed sites** were the *only* "untreated" observations left in 2021 to pin down the 2021 time trend. Comparing established protected areas solely against that small group of proposed sites mechanically pushed the staggered estimate up to `+11.6` — and simultaneously created a large spurious pre-treatment jump (`+10.7` centiles, `p = 0.009`) 3–4 years *before* park creation.

3. **Direct proof from the very same run.** Inside that exact same 4 October output, the **2×2 comparison (2008–2021)** — which *did* retain the matched control group (`n = 6,538`) — showed **no positive effect at all (`−1.8` centiles, SE `5.7`)**. And the moment the `NA` treatment-coding bug was fixed one day later (5 October), bringing the control households back into the multi-year regression (`n = 11,919`), the staggered estimate immediately collapsed from `+11.6` to **`+1.8` centiles (SE `2.2`)**.

In short, the late-September/early-October `+11.6` figure was a treated-only artifact driven by missing controls and `2026` placeholder parks, directly contradicted by its own `−1.8` 2×2 comparison. By contrast, our final December results (`+13.1` in 2×2; `+9.0` staggered) retain the full matched control sample (`n = 11,214`), agree across both estimators, show a clean pre-treatment placebo (`−3.4`), and reflect the substantive legal-date audit and properly weighted 1:1 genetic matching described in Section 2.

---

## 4. Honest Assessment: What Is Solid and What Remains Uncertain

**Transparency on how the shift adds up:** No single fix accounts for the entire move from +1.7 to +13.1. The early-October bug fixes, removal of old parks, and PAP control alignment arrived together (moving the 2×2 estimate from +1.7 to +7.9), so we cannot claim an exact single-factor split for that first step. Between October and December, however, we can cleanly separate the two main design choices: **neither** returning to 1:1 genetic matching alone (+9.6 in 2×2; +3.7 staggered) **nor** updating legal creation dates alone under broad-pool matching (+6.1 in 2×2; +5.5 staggered) crossed conventional 5% significance. Only combining both produced the +13.1 / +9.0 results.

**What strengthens credibility — and where we must remain cautious:**
- **Stable across measurement, weighting, and adjustment checks:** Reconstructed rural-specific wealth centiles (+11.8 / +8.4), fractional cluster weights (+12.6 / +8.8), post-match balance calibration (+13.3 / +9.3), and dropping all regression covariates (+12.2 / +8.9) all remain close to the main estimates.
- **New migration checks (exploratory):** Across seven newly constructed migration and household-composition outcomes, none shows a detectable effect, and restricting the 2008–2021 wealth model to households with no recorded post-2008 female arrivals yields nearly the same estimate (+12.9, SE 6.6). This weakens the hypothesis that recent in-migration drives the gain, though repeated cross-sections cannot observe whole households that moved away.
- **Important limits on what we can claim:**
  1. Our main outcome measures **relative rank** in the rural wealth distribution, not income or absolute poverty. Fixed-scale pooled asset indices are positive (+0.22 SD and +0.16 SD in 2×2) but statistically imprecise.
  2. Estimates are sensitive to the **distance buffer and counterfactual**: at 5 km, estimates are small or negative (+1.4 in 2×2; −4.2 staggered); at 15 km, they are smaller (+7.6 in 2×2; +6.1 staggered); unmatched (+9.3), entropy-balanced (+9.5), default `GenMatch` (+5.8 staggered), and permanent-decree (+7.8 staggered) variants are smaller and less precise.
  3. Confidence intervals remain wide, placebo precision is limited, and legal protection dates do not directly measure on-the-ground park enforcement or management.

*Full technical audit trail (commit-by-commit change ledger, intermediate model tables, and exact verification scripts) is archived internally alongside this note.*
