# Assignment A handover: upstream data corrections and wealth indices

## Assignment and commits

Assignment A (upstream integration only; no matching, estimation or paper changes) on branch `jde-submission-revision`, start `2c387f1`, end `8da6f73`:

- `befceaa` docs: freeze Assignment A implementation scope (protocol and specification manifest committed before production work).
- `940a9f8` fix: exclude incomplete MICS households upstream (completion restriction before any wealth statistics, with key/weight/completion assertions).
- `762b985` feat: integrate validated rural and pooled wealth outcomes (WI_03 generation path, reconstructed/published PAP centile, Index A/B, validation).
- `4967dcf` feat: attach interview metadata and full-cluster dispersion outcomes (timing-metadata helper through 03; principal `wealth_sd_cluster`, complementary `wealth_index_A_sd_cluster`, valid/missing counts, signed z-score preserved).
- `ace7b6b` feat: consolidate radius-arm household inputs upstream (04 radius chunk, arm-aware consolidator, runner extension to the final stage).
- `8da6f73` test: add final upstream validation and provenance record (read-only validator, artifact manifest, `validation_A_final.md` force-added past the `documentation/*` ignore rule).

## Files and commands

Changed: `03-wealth-index-simplified.qmd`, `04-variable-consolidation.qmd`, `utils/jde_run_upstream.R`; new `utils/jde_household_metadata.R`, `utils/jde_consolidate_radii.R`, `utils/jde_validate_upstream.R`, `utils/jde_record_upstream_provenance.R`. Commands executed: `Rscript --vanilla utils/jde_run_upstream.R completion`, `... validate-completion`, `... wealth`, `... final` (log `documentation/jde_revision/private_A/final_upstream.log`), `Rscript --vanilla utils/jde_record_upstream_provenance.R`. All runs used independent `Rscript --vanilla` processes with at most two workers; the live R session was never touched.

## Inputs and outputs

Restricted raw DHS/MICS household files and the existing unchanged spatial/covariate/SPEI caches and treatment-classification CSVs were read in place; the corrected WI_02 historical scores were regenerated from raw inputs (old audit exports used only as cross-checks, never as substitutes). Regenerated outputs (all gitignored): `data/derived/hh_<year>_rural_simpler.rds` (7 waves), `wealth_dispersion_clusters.rds`, `wealth_indices/` exports, `hr_<year>_final{,_5km,_15km}.rds`, consolidated per radius, `radius_upstream_status.csv`. SHA-256 of the three extracted wealth sources verified against `assignment_A_dependencies.md` at finalization.

## Validation results

- MICS completion: 14,421 rural records before, 1,532 removed, 12,889 completed (`validation_A_completion.md`); completion asserted in every wave; no duplicate keys, no reintroduced non-interviews.
- Wealth integration: exact joins within 1e-12, PAP centile = reconstructed (1997/2008/2011/2013) or published (2016/2018/2021), primary weighted centiles unchanged for common interviewed keys (`validation_A_wealth.md`).
- Final run: PASS on completion/primary invariance/controls-classification/corrected-cache and on generated outcomes/dispersion/dates/controls/classifications (`validation_A_final.md`). Radius arms are field- and geometry-invariant against the pre-A baseline; all existing fields preserved in 20 of 21 radius-waves. Timing retention 276 households / 9 EAs / 5 PA catchments, 18–196 days, retained under the frozen wave-level design. Full tables and `sessionInfo.txt` in ignored `documentation/jde_revision/private_A/`.
- Warnings: bind_rows value-label conflicts (`hv015`, `hv219`, `hv220`, `hv025`) are label-only, values verified preserved; locale/package-build notices only otherwise. Optional `capture_historical_warnings.R` rerun skipped to avoid re-executing the generator.

## Blockers and Assignment B prerequisites

1. The current 15 km treatment classification lacks wave 2018 although spatial covariates cover it. Resolving this classification is the first dependency to resolve at the beginning of Assignment B; until then the 15 km arm has six waves (`hr_consolidated_15km_1997_2008_2011_2013_2016_2021.rds`) and the blocker is recorded in `data/derived/radius_upstream_status.csv`. The old 555-row `data/covars_available/hr_2018_final_15km.rds` is not a substitute.
2. Regenerated household inputs make downstream matching caches stale; B must apply its cache/rematching requirements before estimating anything.
3. Author decision recorded, not changed: interviews after the 2 December 2008 temporary orders remain in nominal wave 2008 (frozen wave-level design; documented, not restricted).

No unrelated files, restricted microdata, identifiers or private logs were committed; `documentation/*` files were added individually after review (`assignment_A_dependencies.md`, `handover_A.md` force-added alongside the already-tracked validation summaries). Production changes stayed within 03/04 and upstream utilities; no treatment effects were estimated.
