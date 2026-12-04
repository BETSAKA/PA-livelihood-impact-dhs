# Assignment A completion checkpoint

`Rscript --vanilla utils/jde_run_upstream.R completion` regenerated seven rural household outputs, full-cluster dispersion and chapter 04 primary household/consolidated inputs. `Rscript --vanilla utils/jde_run_upstream.R validate-completion` independently rechecked the written outputs and exited 0.

PASS: rural MICS 14,421 before, 1,532 removed, 12,889 completed; no duplicate keys or nonpositive/nonfinite weights; completion asserted in every wave; household joins cannot multiply rows or reintroduce noninterviews. Primary weighted centiles and survey weights agree exactly for common interviewed keys. All existing non-MICS wealth fields agree; all existing primary-arm controls/classification fields agree in seven waves. MICS unweighted centiles and signed z-scores were recomputed and agree with the existing corrected cache, which was read only as a cross-check.

Rural counts: 1997 5,124; 2008 13,364; 2011 6,025; 2013 6,375; 2016 9,295; 2018 12,889; 2021 15,364. Immutable private baseline and validation CSV/logs are in ignored `documentation/jde_revision/private_A/`.

Warnings: locale C.UTF-8 initialization on Windows and packages built under later R 4.5 patch releases. Consolidation reported 50+ warnings; the final runner will print and classify them explicitly. Initial shell redirection reported failure despite the R PASS marker; explicit exit-code validation passed after loading the same haven/sf class methods used by generation. No data/code change was needed for that validation-environment correction.

No matching, estimation, paper output, package/environment change or live-session access.
