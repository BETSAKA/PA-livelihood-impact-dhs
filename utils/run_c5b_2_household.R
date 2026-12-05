# Run Assignment C5b-2 — Step 2: Household-level demographic & absence regressions (C29-C32)
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

source("utils/jde_migration_helpers.R")
source("utils/jde_migration_estimation.R")

spine <- load_matched_spine_10km()
hh_roster <- build_household_roster_outcomes(spine)

hh <- estimate_c5b2_outcome_block(hh_roster, unit_level = "household")

readr::write_csv(hh$results, "output/c5b_2_household_results.csv")
readr::write_csv(hh$full_coefs, "output/c5b_2_household_full_coefs.csv")
readr::write_csv(hh$first_stage_support, "output/c5b_2_household_fs_support.csv")

cat("=== C5b-2 HOUSEHOLD-LEVEL RESULTS (MATCHED HHs, w_all) ===\n")
print(
  hh$results |>
    select(spec_id, outcome, analysis, estimate, std.error, conf.low, conf.high,
           p.value, outcome_mean_pre_ctrl, n_obs, n_clusters, estimable),
  n = 20, width = 200
)
cat("\nWarnings check:\n")
print(hh$results |> select(spec_id, analysis, model_warnings, support_note), n = 20, width = 200)
