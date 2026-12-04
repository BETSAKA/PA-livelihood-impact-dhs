# Assignment A wealth checkpoint

Commands completed with exit 0: `Rscript --vanilla utils/jde_generate_wealth.R`; `Rscript --vanilla utils/jde_validate_wealth.R`; `Rscript --vanilla utils/jde_run_upstream.R wealth`.

PASS: minimal raw-input chain regenerated corrected historical scores and final WI_03 export; unique keys and identical NA patterns; numeric score agreement with validated WI_02/WI_03 exports within 1e-8; 34/72 indicators; all 16 boolean PCA assertions. The 68,436-row export joins one-to-one to all seven full rural interviewed populations. Primary fields remain identical, including key storage/labels; weights agree under documented MICS scale/truncation. PAP centiles are available everywhere. A scored count 68,324; B 63,156.

| Wave | Rural households | Missing A | Missing B |
|---|---:|---:|---:|
| 1997 | 5124 | 13 | 5124 (structural) |
| 2008 | 13364 | 89 | 140 |
| 2011 | 6025 | 0 | 0 |
| 2013 | 6375 | 0 | 0 |
| 2016 | 9295 | 0 | 0 |
| 2018 | 12889 | 10 | 16 |
| 2021 | 15364 | 0 | 0 |

An extraction boundary omitted one closing brace, caught by parsing before any generation; fixed. Join validation caught data-mask ambiguity and numeric CSV key coercion; fixed using explicit environment lookup and restoration of production key storage. Rerunning the alternative integration replaces only its five named columns, allowing recovery from partial writes. No change to recodes, PCA or methodological choices.

Generation emitted historical PCA/package warnings (14) and a survey package build-version warning; numerical reproduction and final PCA assertions passed. Logs and exports remain private/ignored. Full warning capture and final downstream propagation are tracked in the final A checkpoint.

15 km prerequisite inspection: current spatial covariates include 2018 but the current legal/spatial classification CSV has only six waves. The old 2018 cache is incomplete and lacks current treatment-date fields; its older common-wave classifications disagree with current production. It is not a valid substitute. No new classification is generated in A.
