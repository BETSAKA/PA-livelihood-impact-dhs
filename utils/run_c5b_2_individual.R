# Run Assignment C5b-2 — Step 1: Individual-level women 15-49 regressions (C26-C28)
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

source("utils/jde_migration_helpers.R")
source("utils/jde_migration_estimation.R")

spine <- load_matched_spine_10km()
mig_women <- build_migration_women_15_49(spine)

ind <- estimate_c5b2_outcome_block(mig_women, unit_level = "women_15_49")

readr::write_csv(ind$results, "output/c5b_2_individual_results.csv")
readr::write_csv(ind$full_coefs, "output/c5b_2_individual_full_coefs.csv")
readr::write_csv(ind$first_stage_support, "output/c5b_2_individual_fs_support.csv")

cat("=== C5b-2 INDIVIDUAL-LEVEL RESULTS (WOMEN 15-49, w_ind) ===\n")
print(
  ind$results |>
    select(spec_id, outcome, analysis, estimate, std.error, conf.low, conf.high,
           p.value, outcome_mean_pre_ctrl, n_obs, n_clusters, estimable),
  n = 20, width = 200
)
cat("\nWarnings check:\n")
print(ind$results |> select(spec_id, analysis, model_warnings, support_note), n = 20, width = 200)
