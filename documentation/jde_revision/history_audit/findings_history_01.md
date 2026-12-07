# Historical Reconstruction Findings — Assignment E2a (2026-12-07)

**Question:** Why did a study reporting null average wealth effects in September 2026 yield positive, statistically significant main wealth effects by December 2026 (`+13.05` centiles, SE `6.17`, p = `0.036` for 2×2 endpoint; `+9.00` centiles, SE `4.23`, p = `0.033` for staggered `did2s`)?

This synthesis triangulates Git commit history, committed rendered Quarto outputs (`docs/07-estimation_staggered.html`), archived manuscripts/presentations (`abe65f8:paper/manuscript.qmd`, BETSAKA conference slides), contemporaneous October–November diagnostics/handoffs (`documentation/`), and validated Assignment A–D exports. No new treatment-effect models were run. It also serves as a **persistent synthesis** so subsequent assignments (E2c, E3, E5, E6) do not need to re-excavate Git history.

---

## 1. Executive Answer (Persistent Synthesis)

1. **The September 2026 benchmark (`abe65f8` / `b5ba6ce`, directly documented):** Both the September 4–7 BETSAKA Conference slides and the September 12 manuscript (`paper/manuscript.qmd`) reported **null average wealth effects** backed by `docs/07-estimation_staggered.html` (unchanged since July 2 `9750d4a`):
   - **2×2 Endpoint DID (2008–2021):** `+1.74` centiles (SE `5.72`, `n = 6,960`, reported as `+1.7`; CI wide across zero).
   - **2×2 Placebo (1997–2008):** `+3.30` centiles (SE `8.78`, `n = 3,672`).
   - **Staggered static `did2s`:** `+4.52` centiles (SE `4.23`, `n = 4,246`) — **compromised by a silent coding bug** in which `STATUS_YR = NA` for controls made `treat_on = NA`, dropping **all control households** from the static regression.
   - **Staggered event study:** bin `+5` (≥10 years) = **`−50.21**` (SE `18.00`)** (`n = 8,493`, clustered by `hv001` ignoring wave), which drove the September narrative of delayed long-term impoverishment.

2. **The transition from September's null (`+1.74` / `+4.52`) to December's positive estimates (`+13.05` / `+9.00`) was NOT caused by a single edit and NOT caused by the December 4–6 JDE revision (Assignments A–D).** Instead, it occurred across **three distinct, verifiable shifts** between October 3 and December 2, 2026:
   - **Shift A — Early-October bugfix & PAP-alignment bundle (Oct 3–5, `abe65f8 → e278c68`, directly documented):** Fixing severe upstream/estimation bugs moved the 2×2 endpoint from **`+1.74 (5.72)` to `+7.85 (5.65)` (`+6.11` centiles, still crossing zero)** and fixed the staggered control-drop bug (`n = 4,246 → 11,919`, static `+4.52 → +1.84 (2.24)`, eliminating the spurious `−50.21**` bin `+5` artifact). This bundle combined:
     1. *Coding corrections:* aligning regression controls to the PAP (**prior-year `spei_wc_n_1` only + the 5 static 2000 matching covariates**, replacing `spei_wc_n_2 + spei_wc_n_1 + spei_wc_n` without static covariates, `5b09051`); fixing the `treat_on = NA` control-drop bug and `hv001` clustering; fixing the `04` MICS 2018 join to `hh_2021` (`cac66af`); fixing broken legacy `GenMatch`+`matchit` (`b2b8f05`/`8b02041`).
     2. *Data enrichment & geometry correction:* moving to updated `dynamic_wdpa.gpkg` (preserving MULTIPOINT geometries, restoring Mandrozo/Tsimembo PHP, separating eventual `GROUP` from `treated_now`, and re-dating 26 PAs from 2015/2017 to blanket 2008-10-17 temporary protection; `2×2 n` fell `6,960 → 5,512`).
     *(Clue on mechanism, inferred from Dec 5 C1 reproduction: on the finalized sample, adding `spei_wc_n_2 + spei_wc_n` on top of `spei_wc_n_1` alone lowered the 2×2 endpoint by `−8.38` centiles (`13.05 → 4.68`), indicating the Oct 4 SPEI/control alignment was likely a major contributor within the Oct 3–5 bundle, though path-dependent with the PA-universe change.)*
   - **Shift B — Matching-method transition (Oct 8–9 cardinality detour `cf96bf0` → Dec 1–2 return to PAP 1:1 genetic matching v2 `1aeee4a`, directly documented & 100% isolated):**
     - On Oct 8–9 (`e13871e`), adopting **ATT cardinality profile matching** (`ratio = NA`, `n = 15,001` in 2×2 / `36,519` in 7-wave) alongside canonical Gardner `cohort + year` FE shrank estimates back to null: **2×2 `+4.40 (4.87)`**, **staggered `+0.31 (3.88)`**.
     - On Dec 1–2 (`1aeee4a → cb6dbb4`), returning to **PAP-aligned 1:1 genetic matching v2** (`utils/matching_v2.R`, fixing MatchIt 4.7.2's silent weight-discard bug; `n = 5,512` / `11,890`) — with **zero other 10 km H1 code changes** — raised **2×2 by `+5.16` centiles (`+4.40 → +9.56`, SE `5.87`, still spanning zero)** and **staggered by `+3.37` centiles (`+0.31 → +3.67`, SE `4.59`, still null)**.
   - **Shift C — PA legal-date audit (`utils/pa_legal_dates.R`) + Nosivolo geometry exclusion (Nov 25–27 audit ported onto genetic v2 on Dec 2 PM, `88e6528 → 9696db1`, directly documented & cross-checked):**
     - Replacing the unverifiable blanket `2008-10-17` proxy (`arrêté 18633/2008`, whose annexes were maps without verifiable site lists) with each PA's **first individually attributable legal act** + CNLEGIS decree corrections + geometry-based exclusion of linear river corridor Rivière Nosivolo (`555697874`, G1) shifted most treated PAs from cohort 2009 (`35 → 5` PAs) to cohort 2015 (`4 → 31` PAs) and reduced 2×2 `n` from `5,512` to `5,130` (`−191` treated hh).
     - On top of genetic matching v2 (`cb6dbb4 → 9696db1`), this raised **2×2 by `+3.49` centiles (`+9.56 → +13.05`, SE `6.17`, p = `0.036`)** and **staggered by `+6.64` centiles (`+3.67 → +10.31`, SE `4.23`, p = `0.015`)**, while eliminating the single-cluster Nosivolo pre-trend spike at bin `−2` (`+29.33** → +6.18`, SE `5.13`).
     - Crucially, **neither Shift B alone nor Shift C alone pushed estimates past the 5% significance threshold** — only their combination did (see 2×2 factorial table below).

3. **What the December 4–6 JDE Revision (Assignments A–D) did and did NOT do (reproduced):**
   - **Clean MICS 2018 filtering (`HH46 == 1`) and B2 rematching** lowered staggered static `did2s` by `−1.31` centiles (**`10.310 → 9.003`**, SE `4.228`, p = `0.033`, clusters `419 → 437`) and **had zero effect on the 2008–2021 endpoint (`13.054` reproduced identically)** because MICS 2018 is not in the 2×2 endpoint.
   - **Alternative wealth indices, weighting variants, and no-covariate sensitivity (C2a)** improved credibility without driving the main shift: PAP rural centiles (`11.84 / 8.43`), fractional weights (`12.59 / 8.80`), approximate calibration (`13.31 / 9.34`), and no-covariate H1 (`12.20 / 8.88`) closely track the primary estimates, whereas fixed-scale pooled assets are positive but imprecise (Index A `+0.218`, SE `0.153`; Index B `+0.162`, SE `0.159`), and alternative radii/counterfactuals remain sensitive (`5 km` staggered `−4.20`, SE `5.93`; `15 km` `+6.10`, SE `3.34`; unmatched 2×2 `+9.28`, SE `5.36`; entropy-balanced 2×2 `+9.47`, SE `4.93`; permanent-decree staggered `+7.83`, SE `4.21`).
   - **H2, H3, migration, and child health:** H2 moved from invalid unsigned `abs(z)` (Sept) to transparent signed-z reporting + corrective full-cluster SD outcomes (imprecise/null: `−2.12` SE `1.63` centile SD; `−0.024` SE `0.092` Index A SD). H3 was repaired to a pooled common-control contrast (`+10.19` SE `14.10`, p = `0.471`) that remains inconclusive with an adverse strict-PA placebo (`−20.22**`, SE `7.33`, 1 strict PA). Seven exploratory migration/demographic outcomes (C26–C32) were null; residence-history sensitivity (`12.80`–`12.91`) did not overturn H1. Child health (old ch. 08) was withdrawn before any new estimation on scope, measurement, and identification grounds, not significance.

---

## 2. Natural 2×2 Factorial Decomposition (Oct 9 → Dec 2, No New Reruns Needed)

Because the repository preserves archived estimates for all four cells of **(Matching Design) × (PA Legal-Date Regime)** on identical PAP controls and canonical Gardner `did2s` cohort+year FE, the post-October transition is already cleanly decomposed:

| Matching design | Blanket 2008-10-17 dates + Nosivolo included | Individual verifiable legal dates (`pa_legal_dates.R`) + Nosivolo excluded (G1) | Legal-date + G1 shift (row Δ) |
|---|---|---|---|
| **Cardinality ATT Profile Matching (`cf96bf0`)** | **2×2:** `+4.40 (4.87)` (`e13871e`)<br>**Stag:** `+0.31 (3.88)` | **2×2:** `+6.10 (5.11)` (Nov 27 prod)<br>**Stag:** `+5.45 (3.63)` | **2×2:** `+1.70`<br>**Stag:** `+5.14` |
| **PAP 1:1 Genetic Matching v2 (`1aeee4a`)** | **2×2:** `+9.56 (5.87)` (`cb6dbb4`)<br>**Stag:** `+3.67 (4.59)` | **2×2:** **`+13.05 (6.17)`** (`9696db1` / `51d048d`)<br>**Stag:** **`+10.31 (4.23)`** *(→ `+9.00` after clean MICS)* | **2×2:** `+3.49`<br>**Stag:** `+6.64` |
| **Cardinality → Genetic v2 shift (col Δ)** | **2×2:** `+5.16`<br>**Stag:** `+3.37` | **2×2:** `+6.95`<br>**Stag:** `+4.86` | **Combined Oct 9 → Dec 2:**<br>**2×2:** `+8.66` (`+4.40 → +13.05`)<br>**Stag:** `+10.00` (`+0.31 → +10.31`) |

*Evidence level:* All four cells **directly documented / reproduced** from committed HTML outputs (`e13871e`, `cb6dbb4`, `9696db1`, `51d048d`) and the Nov 27 diagnostic (`documentation/nosivolo_as_control_counterfactual.md`). Additionally, the Nov 27 Nosivolo-as-control counterfactual isolated the G1 Nosivolo exclusion under cardinality matching to only `−0.40` centiles on 2×2 (`+6.50` vs `+6.10`) and `−0.36` on staggered (`+5.82` vs `+5.45`), showing that **re-dating blanket-2008 PAs to individually verifiable legal acts (moving 30+ PAs from cohort 2009 to 2015) — not dropping Nosivolo — drove the large staggered increase (`+5.14` to `+6.64`)**, while Nosivolo removal eliminated the single-cluster `−4/−3` pre-trend spike (`+23.58** → +6.60` / `+29.33** → +6.18`).

---

## 3. Required Analytical Distinctions

| Dimension | Clear separation established by E2a |
|---|---|
| **Coding corrections vs. empirical strategy changes** | *Coding corrections:* fixing `treat_on = NA` control-drop bug in `did2s`, fixing `04` MICS 2018 join to `hh_2021`, removing `abs()` from H2 z-score, fixing `hv001`→`cluster_uid` clustering, fixing MatchIt 4.7.2 weight-discard bug, filtering 1,532 non-interviewed MICS 2018 records (`HH46 == 1`), correcting CNLEGIS decree date/link errors, restoring PAP `spei_wc_n_1` after the 1-day Dec 5 C1 error.<br>*Empirical strategy / design changes:* switching matching from broken legacy GenMatch → ATT cardinality profile matching (`cf96bf0`) → PAP 1:1 genetic matching v2 (`1aeee4a`); adding cohort FE to Gardner `did2s` (`3bbc16a`); replacing unverifiable blanket `2008-10-17` PA dates with individually attributable legal acts (`pa_legal_dates.R`); excluding linear river corridor Nosivolo (G1); withdrawing exploratory child health (ch. 08). |
| **Credibility improvements vs. demonstrated estimate drivers** | *Demonstrated drivers of higher H1 estimates:* (1) Oct 3–5 bugfix/PAP-control/dynamic-WDPA bundle (`+6.11` on 2×2), (2) Cardinality → PAP genetic matching v2 (`+5.16` to `+6.95` on 2×2; `+3.37` to `+4.86` on staggered), (3) Blanket-2008 → individual verifiable legal dates + G1 (`+1.70` to `+3.49` on 2×2; `+5.14` to `+6.64` on staggered).<br>*Credibility improvements that did NOT drive the upward shift:* clean MICS 2018 (`0.00` on 2×2; `−1.31` on staggered), PAP rural centiles, pooled A/B indices, fractional weights, approximate entropy calibration, no-covariate H1, migration/stayer checks, corrective H2 SDs, pooled H3. |
| **Proposed vs. implemented / provisional vs. final decisions** | *Implemented then superseded:* ATT cardinality profile matching (`cf96bf0` Oct 8, superseded by PAP genetic v2 `1aeee4a` Dec 1); 1-day Dec 5 three-SPEI C1 run (`b25deea`, superseded by author decision `902b614`).<br>*Proposed in earlier audits/notes and explicitly rejected by author:* interview-date treatment reclassification, dropping the 276 post-Dec-2008-order interviews, mandatory common-PA support restriction, excluding earliest cohort, Conley/PA/district clustering (deferred to R&R), exact post-matching calibration, new child-health models. |

---

## 4. Documented Source Discrepancies

1. **`abe65f8:paper/manuscript.qmd` internal prose contradiction (line 261):** Text states "positive but statistically insignificant (+1.7 wealth percentiles)" immediately followed by "appear to have slightly lower living standards" — a copy-paste remnant from an earlier negative draft (e.g., `_compare_iriana/07.html`: `−1.837`).
2. **`abe65f8:docs/07-estimation_staggered.html` static vs. event-study sample mismatch:** Static `did2s` used `n = 4,246` (controls silently dropped via `treat_on = NA`) while the event study on the same page used `n = 8,493` (controls converted to `"never"` in `rel_year_2yr2`).
3. **`documentation/nosivolo_as_control_counterfactual.md` (line 87):** Prose says reinstating Nosivolo would "slightly strengthen the estimated negative livelihood effect" even though the table on lines 58–59 shows **positive** `+6.10 → +6.50` (2×2) and `+5.45 → +5.82` (staggered) — a sign-wording slip in the diagnostic memo.
4. **`documentation/jde_revision/scientific_handover.md` (line 45):** Transposed the three widened-caliper max matching-only SMDs (documented in E0; authoritative values in `matching_validation_B2.csv`: `15km-1997 = 0.1843`, `15km-2013 = 0.1296`, `5km-2011 = 0.1052`).
5. **"Sept. 2027" typo:** Confirmed from Git commit dates (`2026-09-04` to `2026-09-12`) to refer to **September 2026**.

---

## 5. Gaps & Candidate E2b Proposal (For Author Review Before Any Rerun)

- **Gap 1 (Author confirmation):** Confirm that the September 2026 BETSAKA conference / `abe65f8` manuscript (`+1.74` 2×2, `+4.52` static `did2s`, `−50.21**` bin `+5`) is the exact benchmark communicated to coauthors.
- **Gap 2 (`discussion_archive/`):** Not inspected in E2a because directory listing was denied in Turn 1. If specific decision dates or coauthor exchanges need citation from `discussion_archive/`, author can authorize targeted searches or name specific files.
- **Gap 3 (Sept 12 → Oct 5 bundle `abe65f8 → e278c68`):** The `+6.11` centile 2×2 jump (`+1.74 → +7.85`) bundles PAP control alignment (`5b09051`: dropping `spei_wc_n`/`spei_wc_n_2`, adding 5 static covariates), dynamic-WDPA PA reclassification (`n = 6,960 → 5,512`), and genetic matching/caliper repair (`8b02041`).

### Recommendation on E2b vs. proceeding directly to E2c
- **Recommended Option 1 — Skip E2b reruns and proceed directly to E2c (coauthor brief) after author confirmation of Gap 1:** The existing documentary & Git record already provides a transparent, quantitatively grounded explanation of the entire trajectory, including an exact 2×2 factorial attribution for the decisive Oct→Dec shifts (`+4.40 → +13.05` and `+0.31 → +10.31 → +9.00`) and honest disclosure of the bundled Sept→Oct bugfix/PAP-control transition (`+1.74 → +7.85`, with the Dec 5 SPEI sensitivity noted as a path-dependent clue).
- **Optional Option 2 — Minimal read-only E2b control-sensitivity bridge (~1–2 min, zero rematching):** Only if coauthors specifically request isolating the `3-SPEI` vs. `PAP 1-SPEI + 5 static covariates` shift inside the Sept→Oct bundle, run one small scratch script on archived `data/derived.zip` (if `data_matched_{2008,2021}.rds` are present and readable) comparing `3-SPEI` vs. `PAP controls` on the fixed September matched sample. Requires explicit author authorization before execution.
