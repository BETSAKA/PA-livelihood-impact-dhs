# Socioeconomic Impacts of Terrestrial Protected Areas in Madagascar (2008–2021)

Replication package for the BETSAKA study of the effects of protected area (PA) expansion on rural households in Madagascar. The analysis uses seven national household surveys conducted between 1997 and 2021.

- [Online replication book](https://betsaka.github.io/PA-livelihood-impact-dhs/)
- [Pre-analysis plan](pre-analysis_plan/PAP.pdf) ([OSF registration](https://osf.io/bgu5n/))
- [Specification registry](output/specification_manifest.csv)

## Data availability and provenance

The package provides the analysis code, documentation and aggregate results. Household survey microdata and survey cluster coordinates must be obtained directly from the data providers under their respective data-use agreements. These restricted data, and derived files containing them, are not distributed in the repository. The analyses use authorized survey releases.

### Household surveys

Request access to the Madagascar surveys through the [DHS Program](https://dhsprogram.com/) and [UNICEF MICS](https://mics.unicef.org/). Download the corresponding geographical data separately where required.

| Survey | Data files (release identifiers or filenames) | Local directory |
|---|---|---|
| DHS 1997 | `MDHR31DT`, `MDIR31DT`, `MDBR31DT`, `MDPR31DT`, GPS | `data/raw/dhs/` |
| DHS 2008–2009 | `MDHR51DT`, `MDIR51DT`, `MDBR51DT`, `MDPR51DT`, GPS | `data/raw/dhs/` |
| MIS 2011 | `MDHR61DT`, GPS | `data/raw/dhs/` |
| MIS 2013 | `MDHR6ADT`, GPS | `data/raw/dhs/` |
| MIS 2016 | `MDHR71DT`, GPS | `data/raw/dhs/` |
| MICS 2018 | `hh.sav`, `hl.sav`, `wm.sav`, `bh.sav`, GPS shapefile (`MadagascarMICS2018GPS.shp`) | `data/raw/mics/2018/` |
| DHS 2021 | `MDHR81DT`, `MDIR81DT`, `MDBR81DT`, `MDPR81DT`, GPS | `data/raw/dhs/` |

The DHS/MIS file prefixes HR, IR, BR and PR refer to household, individual (women), birth and household member recodes, respectively. The migration and household composition analyses also require individual and household member recodes for the MIS waves. See chapter 09 for their use.

### Geographical and environmental data

| Data | Source | Location or preparation |
|---|---|---|
| Historical PA boundaries and legal chronology | [DataSuds, version 3](https://doi.org/10.23708/VN2TWC), WDPA, SAPM and Malagasy legal instruments | `data/PA_creation/`; chapter 01 |
| Administrative boundaries | GADM | `data/raw/gadm/` |
| Forest cover, elevation, slope, population and accessibility | Global Forest Change, NASA SRTM, WorldPop and Nelson travel time | Chapter 02 |
| Monthly climate data | WorldClim | Chapter 03 and SPEI scripts |

The PA inputs include `data/PA_creation/dynamic_wdpa.gpkg` and `data/PA_creation/wdpa_data/dynamic_wdpa_metadata.csv`. Spatial and climate data preparation uses `mapme.biodiversity`. The relevant chapters document extraction and processing procedures. Consult the original providers for applicable data licences.

## Repository contents

| Path | Contents |
|---|---|
| `_quarto.yml`, `index.qmd`, chapters `01`–`13` | Sequential data preparation, analysis and documentation |
| `utils/` | R functions and scripts used by the chapters |
| `data/` | Local raw inputs and derived data (excluded from Git) |
| `output/` | Aggregate results, diagnostics and specification registry |
| `paper/` | Manuscript, supplementary material, bibliography and display inputs |
| `documentation/` | Additional methodological documentation and robustness analyses |
| `pre-analysis_plan/` | Registered analysis plan |
| `docs/` | Rendered online replication book |

## Computational requirements

The reference environment is R 4.5.1 (Windows x64) and Quarto 1.9.37. R package versions are recorded in:

- [`output/diagnostics/r_package_versions_h3.csv`](output/diagnostics/r_package_versions_h3.csv)
- [`output/diagnostics/r_package_versions_sensitivity.csv`](output/diagnostics/r_package_versions_sensitivity.csv)

Install the required packages before running the code. The analysis uses `didimputation` 0.6.0 at GitHub commit `e378dc1`:

```r
remotes::install_github("kylebutts/didimputation@e378dc1", upgrade = "never")
```

Random seeds are fixed for genetic matching. Full spatial data extraction and matching can take several hours; subsequent renders reuse locally saved intermediate files. Internet access is needed to obtain the data and software dependencies.

## Instructions for reproduction

Run commands from the repository root. Preserve the directory structure above. The Quarto chapters document the workflow in execution order.

### Reproduce the analysis from raw inputs

1. Obtain the survey, GPS and geographical inputs described above and place them in the specified directories.
2. Render `01-treatment-assignment.qmd` to construct the treatment assignments and legal chronology.
3. Follow `02-spatial-covariates.qmd` to generate the geographical covariates and `03` to prepare climate inputs. Generate the SPEI caches for 10 km and 15 km:

   ```bash
   Rscript --vanilla utils/spatial_compute_spei_10km.R
   Rscript --vanilla utils/spatial_compute_spei_15km.R
   ```

   The 5 km SPEI procedure is documented in `10-sensitivity-checks.qmd`.
4. Construct the alternative wealth indices:

   ```bash
   Rscript --vanilla utils/wealth_generate_all.R
   ```

   Render `04-wealth-indices.qmd` and `05-variable-consolidation.qmd`.
5. Generate genetic matching caches for all seven surveys at 5, 10 and 15 km using `utils/matching_refresh_caches.R`. The script supports `status`, `verify` and `match <arm>` operations. Check the available matching arms before running the matching operation.
6. Render the complete analytical book:

   ```bash
   quarto render
   ```

   The render produces aggregate results in `output/` and HTML documentation in `docs/`. The project is configured to stop on execution errors.

### Reproduce using existing intermediate files

If the authorized raw inputs and compatible local caches in `data/derived/`, `data/derived_robustness/` and `data/PA_creation/` are already available, run:

```bash
quarto render
```

The relevant chapters validate and reuse these caches. This is the standard workflow for rerunning the analysis; it does not regenerate every intermediate input from scratch.

### Inspect results without restricted data

The published book and aggregate files in `output/` can be inspected without access to the household microdata. A synthetic test of the matching weights loader can also be run without restricted data:

```bash
Rscript --vanilla utils/test_weights_load_matched.R
```

## Reproducing the manuscript and supplementary material

The main publication files are `paper/manuscript.qmd` and `paper/supplementary_material.qmd`. Their aggregate display inputs are stored in `paper/tables/` and `paper/figures/`.

Refresh the paper's key summary results from the analytical outputs:

```bash
Rscript --vanilla paper/export_key_results.R
```

The following table links the main analytical stages to their outputs. The specification registry identifies the individual estimation specifications.

| Results | Main analytical code | Output location |
|---|---|---|
| Treatment assignment and legal chronology | Chapter 01 | `output/descriptive/` |
| Wealth measurement | Chapter 04, wealth scripts in `utils/` | `output/descriptive/` |
| Matching and overlap diagnostics | Chapter 06 | `output/diagnostics/` |
| Descriptive statistics | Chapter 07 | `output/descriptive/` |
| Main effects and secondary hypotheses | Chapter 08 | `output/main_results/` |
| Migration and household composition | Chapter 09 | `output/migration/` |
| Sensitivity analyses | Chapter 10; `documentation/h1_staggered_did_robustness/` | `output/sensitivity/`; robustness tables under `documentation/` |
| Power analysis | Chapter 11 | Replication book |
| Publication tables and figures | `paper/` | `paper/tables/`, `paper/figures/` |

Render the manuscript and supplementary material after refreshing all required display inputs. Compare the resulting exhibits with the supplied aggregate results.
