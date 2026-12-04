# Assignment A specification manifest

Decision freeze: 4 December 2026. Authority: implementation_protocol_jde_v2.md. Starting commit: 2c387f1e01437a4916954609818bd57c626cd115 on jde-submission-revision; clean working tree.

Scope is chapters 03/04 and necessary upstream utilities only. Preserve primary survey-weighted national-score rural centiles, survey weights, nominal waves, legal/spatial classifications and controls. Filter MICS HH46 == 1 before statistics and household-characteristic joins. Assert DHS/MIS completion without silently dropping records. Validate common-key invariance against private baseline snapshots.

Integrate corrected historical WI_02 reconstruction and final WI_03 (34/72 indicators), retaining a versioned minimal executable generation chain. No exploratory historical audits or treatment-effect calculations. One PAP-oriented rural-specific centile; pooled A/B on their fixed scales, B unavailable in 1997. Preserve full precision, missingness and weight conventions.

Prepare full rural interviewed wave-EA dispersion before spatial eligibility/matching: sample SD for primary centiles and Index A, valid counts, undefined SD as NA, registered signed z-score retained. Carry verified interview metadata where straightforward; do not change treatment status.

Execute only explicit upstream R chunks in independent Rscript --vanilla processes with numerical threads limited to two. No full render, matching, estimation, paper writes, package/environment changes or live-session access. Reuse existing radius-specific spatial inputs to regenerate household inputs for seven waves and 5/10/15 km; chapter 10 specification integration belongs to B.

Validation checkpoints: MICS 14421/1532/12889 counts; unique keys and positive finite weights; no noninterview re-entry; primary and non-MICS values/eligibility invariant; alternative score reproduction and coverage/NA checks; final PCA assertions; full-cluster dispersion recomputation; seven-wave/three-arm control and classification checks. Restricted data/logs remain ignored. Commit each validated logical change and finish handover_A.md.
