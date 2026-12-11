# =====================================================================
# migration_export_all.R — Rebuild and export all C5b-2 migration,
# household composition, H1 stayer sensitivity, and MHT CSV outputs
# from the current matched 10 km spine.
# =====================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(sf)
  library(fixest)
  library(broom)
})

source("utils/bjs_imputation.R")
source("utils/migration_build_outcomes.R")
source("utils/migration_estimate_models.R")

cat("=== 1. Building migration & household composition datasets ===\n"); flush.console()
spine <- load_matched_spine_10km()
mig_women <- build_migration_women_15_49(spine)
hh_roster <- build_household_roster_outcomes(spine)
hh_stayer <- build_household_stayer_indicators(spine, mig_women)

cat("=== 2. Estimating C26-C34 models & C35 MHT families ===\n"); flush.console()
ind_est <- estimate_c5b2_outcome_block(mig_women, unit_level = "women_15_49")
hh_est  <- estimate_c5b2_outcome_block(hh_roster, unit_level = "household")
h1_est  <- estimate_c5b2_h1_stayer_sensitivity(hh_stayer)
mht_res <- compute_c5b2_mht(ind_est$results, hh_est$results, h1_est$results)

dir.create("output/migration", recursive = TRUE, showWarnings = FALSE)
write_csv(ind_est$results,             "output/migration/women_migration_estimates.csv")
write_csv(ind_est$full_coefs,          "output/migration/women_migration_full_coefs.csv")
write_csv(ind_est$first_stage_support, "output/migration/women_migration_first_stage_support.csv")

write_csv(hh_est$results,              "output/migration/household_composition_estimates.csv")
write_csv(hh_est$full_coefs,           "output/migration/household_composition_full_coefs.csv")
write_csv(hh_est$first_stage_support,  "output/migration/household_composition_first_stage_support.csv")

write_csv(h1_est$results,              "output/migration/h1_stayer_sensitivity_estimates.csv")
write_csv(h1_est$full_coefs,           "output/migration/h1_stayer_sensitivity_full_coefs.csv")

write_csv(mht_res$families,            "output/migration/mht_exploratory_families.csv")
write_csv(mht_res$membership,          "output/migration/mht_exploratory_membership.csv")

cat("Exported all 11 estimation/MHT CSV files in output/migration/.\n")
