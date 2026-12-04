# Wealth generation for Assignment A

Run from the project root using independent Rscript --vanilla processes. Raw DHS/MICS files and household score exports are restricted and must remain ignored. No matched data or treatment-effect models are used by this chain.

1. `Rscript --vanilla utils/jde_generate_wealth.R` reads authorized survey files and writes corrected historical scores and final WI_03 outputs to `data/derived/wealth_indices/`.
2. `Rscript --vanilla utils/jde_validate_wealth.R` compares the regenerated values with the existing validated local WI_02/WI_03 exports (development validation only; the generator does not require these exports).
3. `Rscript --vanilla utils/jde_run_upstream.R final` executes the bounded 03/04 upstream pipeline. No full book render or matching/estimation is performed.

The generator sources `utils/wealth/historical_corrected.R`, then `utils/wealth/pooled_WI03.R`. The first file preserves the corrected WI_01 recodes and scoring functions, with the WI_02 rural 2011/2013 extension and corrected 2016 recode. It excludes historical BEFORE variants, external coefficient comparisons, and exploratory diagnostics. The second preserves final WI_03 harmonization rules, centile construction, weighted pooled PCA, exports and numerical assertions; it excludes treatment-group/matched comparisons and no-TV/fridge sensitivity fits.

Extraction provenance (source versions present at Assignment A start):

- `03-wealth-index-corrected.R`: lines 53–150, 166–468, 510–529, 639–803, 918–931, 994–1079, 1123–1139, 1193–1293, 1817–1981. These are imports/helpers, corrected recodes/PCA and variable lists. Published 1997 coefficients remain only because their variable order defines the validated construction.
- `WI_02_pooled_indices.R`: corrected portion of lines 66–106 (obsolete BEFORE fit removed), 158–313 and 376–388. Export retains only corrected fields consumed by WI_03; historical comparison columns are omitted.
- `WI_03/WI_03_final_validation.R`: imports, paths and centile helpers; rural/MICS reference construction from A.1/A.2 without production comparisons; C.1–C.5b and PCA assertions, without alternative no-TV/fridge fits. Recodes and PCA numerical operations are unchanged.

Required raw inputs: DHS HR files for 1997/2008/2011/2013/2016/2021 at the existing `data/raw/dhs/DHS_<year>/MDHR*/` paths; 1997 MDWI31FL and MDIR31FL; 2021 MDIR81FL and MDMR81FL; `data/raw/dhs/DHS_wealth_index/Madagascar DHS 2021.sps.txt` (variable lists); MICS `data/raw/mics/2018/SPSS datasets/hh.sav` and `hl.sav`. No obsolete exploratory notebook or private CSV is a generation dependency.

The primary outcome remains the existing national official-score rural weighted centile, a relative rank. The PAP-oriented alternative uses reconstructed rural centiles in 1997/2008/2011/2013 and published rural-specific centiles in 2016/2018/2021. Rank agreement does not establish identical asset definitions. Historical reconstruction is approximate, particularly MIS 2011, and is a robustness outcome.

Pooled A uses 34 indicators across seven waves; B uses 72 across six waves and is structurally unavailable in 1997. Complete cases receive survey weights normalized to total one within each wave. Indicators use pooled weighted means and population SDs; PC1 is the leading eigenvector of the weighted correlation matrix, oriented with positive electricity loading. Its projection is centered and divided by one pooled weighted score SD. Final pooled mean is zero and SD one; wave-specific levels remain unchanged. No within-wave reranking or standardization is applied. Continuous persons per sleeping room is included. Raw coefficients already include score normalization: raw scoring also needs the centering/intercept term, and must not divide by the score SD again. Production uses the validated eigenvector projection directly.

The WI_03 export stores MICS hv005 on the original hhweight scale, whereas production retains truncation of hhweight × 1e6 to integer. Joins must check this documented scaling and <1 unit rounding without replacing production weights. DHS weights agree directly.

MICS comparability caveats remain: electricity includes off-network sources, pit-latrine categories differ, TV/fridge structural skips are treated as nonownership, and electric/gas cooking uses stove type where actual fuel categories are unavailable. Boat is excluded; bank account enters B only. Pooled item nonresponse remains NA and is reported by wave; it is never filled with zero.
