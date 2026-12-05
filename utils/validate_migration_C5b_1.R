# =====================================================================
# validate_migration_C5b_1.R — Validation & non-confidential aggregate
# diagnostics for Assignment C5b-1 (outcome construction ONLY; no
# treatment-effect estimation, no matching rerun, no microdata export).
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(purrr)
})

source("utils/jde_migration_helpers.R")

dir.create("output", showWarnings = FALSE)

cat("1. Loading matched 10 km spine...\n")
spine <- load_matched_spine_10km()
stopifnot(nrow(spine) == 11214L)

cat("2. Building individual women (15-49) direct & birth-summary outcomes...\n")
mig_women <- build_migration_women_15_49(spine)

cat("3. Building descriptive birth-history (BR/bh) separation table...\n")
br_desc <- build_descriptive_birth_history(spine)

cat("4. Building household roster (PR/hl) demographic & absence outcomes...\n")
hh_roster <- build_household_roster_outcomes(spine)

cat("5. Building descriptive MICS 2018 parental migration table...\n")
mics_par <- build_descriptive_mics_parental(spine)

cat("6. Building household residence-history indicators for H1 stayer sensitivity...\n")
hh_stayer <- build_household_residence_indicators_check <- build_household_stayer_indicators(spine, mig_women)

# --- Strict cross-checks ---
# A. Spine counts by wave & group
spine_counts <- spine |>
  count(DHSYEAR, GROUP, name = "n_hh_matched") |>
  pivot_wider(names_from = GROUP, values_from = n_hh_matched)
stopifnot(
  all(spine_counts$Control == spine_counts$Treatment),
  sum(spine_counts$Control) == 5607L
)

# B. Individual women checks: age 15-49, weights, missingness vs 95
stopifnot(
  all(mig_women$v012 >= 15 & mig_women$v012 <= 49),
  all(is.finite(mig_women$w_ind) & mig_women$w_ind > 0),
  all(mig_women$ceb == mig_women$n_ch_home + mig_women$n_ch_else + mig_women$n_ch_dead),
  all(!is.na(mig_women$any_ch_else)),
  all(is.na(mig_women$migrant_recent[!(mig_women$DHSYEAR %in% JDE_MIGRATION_DIRECT_WAVES)]))
)

# Check migrant_recent == 1 vs migrant_recent_urban missingness
rec_na_check <- mig_women |>
  filter(DHSYEAR %in% JDE_MIGRATION_DIRECT_WAVES, migrant_recent == 1L) |>
  summarise(
    n_recent = n(),
    n_prev_type_na = sum(is.na(prev_type)),
    n_urban = sum(migrant_recent_urban == 1L, na.rm = TRUE),
    n_rural_abroad = sum(migrant_recent_urban == 0L, na.rm = TRUE)
  )
cat("Recent mover prev_type completeness:\n")
print(rec_na_check)

# C. Household roster checks: 100% HH coverage, finite w_all, valid prop_male_15_49
stopifnot(
  nrow(hh_roster) == 11214L,
  all(is.finite(hh_roster$w_all) & hh_roster$w_all > 0),
  all(hh_roster$n_dejure >= 0L),
  all(hh_roster$n_prime_15_49 == hh_roster$n_prime_m + hh_roster$n_prime_f),
  all(is.na(hh_roster$prop_male_15_49) == (hh_roster$n_prime_15_49 == 0L))
)

# D. Stayer indicators: no conflation of missing with always-here
stopifnot(
  all(is.na(hh_stayer$hh_all_always[!hh_stayer$has_mig_module])),
  all(is.na(hh_stayer$hh_all_always[!hh_stayer$has_ir])),
  all(is.na(hh_stayer$hh_all_always[hh_stayer$n_women_mig_known == 0L])),
  all(!is.na(hh_stayer$hh_all_always[hh_stayer$has_mig_module & hh_stayer$n_women_mig_known > 0L]))
)

# --- Export non-confidential aggregate validation & descriptive tables ---

# 1. Sample coverage & outcome completeness by wave (no Treatment/Control outcome comparisons)
val_coverage <- spine |>
  group_by(DHSYEAR) |>
  summarise(
    n_hh_matched = n(),
    n_clusters = n_distinct(hv001),
    sum_w_all_hh = round(sum(w_all), 2),
    .groups = "drop"
  ) |>
  left_join(
    mig_women |>
      group_by(DHSYEAR) |>
      summarise(
        n_women_15_49 = n(),
        n_hh_with_ir = n_distinct(paste(hv001, hv002)),
        sum_w_ind = round(sum(w_ind), 2),
        n_mig_recent_valid = sum(!is.na(migrant_recent)),
        n_mig_recent_urban_valid = sum(!is.na(migrant_recent_urban)),
        n_visitor = sum(is_visitor == 1L, na.rm = TRUE),
        n_dur_dk_na = sum(has_mig_module & is.na(dur)),
        n_ceb_valid = sum(!is.na(n_ch_else)),
        n_with_surv_child = sum(has_surv_child == 1L),
        .groups = "drop"
      ),
    by = "DHSYEAR"
  ) |>
  left_join(
    hh_roster |>
      group_by(DHSYEAR) |>
      summarise(
        n_hh_roster = n(),
        n_dejure_zero = sum(n_dejure == 0L),
        n_zero_prime_adults = sum(n_prime_15_49 == 0L),
        .groups = "drop"
      ),
    by = "DHSYEAR"
  ) |>
  mutate(pct_hh_missing_ir = round(100 * (1 - n_hh_with_ir / n_hh_matched), 2))

write_csv(val_coverage, "output/c5b_1_sample_coverage.csv")

# 2. Aggregate weighted outcome distributions (pooled across matched sample, by wave — NO T vs C effects)
w_mean <- function(x, w) {
  ok <- !is.na(x) & !is.na(w)
  if (!any(ok)) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

desc_women_wave <- mig_women |>
  group_by(DHSYEAR) |>
  summarise(
    n_women = n(),
    pct_visitor = round(100 * w_mean(as.numeric(is_visitor), w_ind), 2),
    pct_always_here = round(100 * w_mean(if_else(!is.na(migrant_ever), as.numeric(migrant_ever == 0L), NA_real_), w_ind), 2),
    pct_migrant_ever = round(100 * w_mean(migrant_ever, w_ind), 2),
    pct_migrant_recent = round(100 * w_mean(migrant_recent, w_ind), 2),
    pct_migrant_recent_urban = round(100 * w_mean(migrant_recent_urban, w_ind), 2),
    mean_age = round(w_mean(v012, w_ind), 2),
    mean_n_ch_else = round(w_mean(n_ch_else, w_ind), 3),
    pct_any_ch_else = round(100 * w_mean(any_ch_else, w_ind), 2),
    mean_share_ch_else_cond = round(w_mean(share_ch_else, w_ind), 3),
    .groups = "drop"
  )
write_csv(desc_women_wave, "output/c5b_1_women_outcomes_by_wave.csv")

desc_hh_wave <- hh_roster |>
  group_by(DHSYEAR) |>
  summarise(
    n_hh = n(),
    mean_n_dejure = round(w_mean(n_dejure, w_all), 3),
    mean_n_prime_15_49 = round(w_mean(n_prime_15_49, w_all), 3),
    mean_prop_male_15_49 = round(w_mean(prop_male_15_49, w_all), 4),
    pct_any_absent_dejure = round(100 * w_mean(any_absent_dejure, w_all), 2),
    pct_female_head = round(100 * w_mean(female_head, w_all), 2),
    .groups = "drop"
  )
write_csv(desc_hh_wave, "output/c5b_1_household_outcomes_by_wave.csv")

# 3. Descriptive age-specific birth-history separation (BR/bh)
desc_br_age <- br_desc |>
  group_by(DHSYEAR, child_age_grp) |>
  summarise(
    n_surv_children = n(),
    pct_lives_elsewhere_w = round(100 * w_mean(lives_elsewhere, w_ind), 2),
    .groups = "drop"
  )
write_csv(desc_br_age, "output/c5b_1_descriptive_br_age_separation.csv")

# 4. Descriptive previous region (2018 & 2021)
desc_prev_reg <- mig_women |>
  filter(DHSYEAR %in% c(2018L, 2021L), migrant_ever == 1L) |>
  group_by(DHSYEAR, origin_region_cat) |>
  summarise(
    n_movers = n(),
    w_sum = round(sum(w_ind), 2),
    .groups = "drop"
  ) |>
  group_by(DHSYEAR) |>
  mutate(pct_movers_weighted = round(100 * w_sum / sum(w_sum), 2)) |>
  ungroup()
write_csv(desc_prev_reg, "output/c5b_1_descriptive_previous_region.csv")

# 5. Descriptive MICS 2018 parental migration (children 0-17)
desc_mics_par <- mics_par |>
  summarise(
    n_children_0_17 = n(),
    n_mother_alive_away = sum(mother_alive & !mother_in_hh, na.rm = TRUE),
    n_mother_away_other_reg = sum(mother_alive & !mother_in_hh & mother_loc == 3, na.rm = TRUE),
    n_mother_away_abroad = sum(mother_alive & !mother_in_hh & mother_loc == 1, na.rm = TRUE),
    n_father_alive_away = sum(father_alive & !father_in_hh, na.rm = TRUE),
    n_father_away_other_reg = sum(father_alive & !father_in_hh & father_loc == 3, na.rm = TRUE),
    n_father_away_abroad = sum(father_alive & !father_in_hh & father_loc == 1, na.rm = TRUE),
    n_neither_parent_in_hh = sum(neither_parent_in_hh, na.rm = TRUE),
    n_reason_parent_migration = sum(reason_parent_migration, na.rm = TRUE)
  )
write_csv(desc_mics_par, "output/c5b_1_descriptive_mics_parental.csv")

# 6. Household residence-history classification counts (for H1 stayer sensitivity)
stayer_counts <- hh_stayer |>
  count(DHSYEAR, hh_res_status, name = "n_hh") |>
  group_by(DHSYEAR) |>
  mutate(pct_hh = round(100 * n_hh / sum(n_hh), 2)) |>
  ungroup()
write_csv(stayer_counts, "output/c5b_1_stayer_status_counts.csv")

cat("\n=== Validation Summary ===\n")
print(val_coverage)
cat("\n=== Women Outcomes by Wave (Weighted) ===\n")
print(desc_women_wave)
cat("\n=== Household Outcomes by Wave (Weighted) ===\n")
print(desc_hh_wave)
cat("\n=== Stayer Status Counts ===\n")
print(stayer_counts, n = 40)
cat("\nALL C5b-1 VALIDATIONS PASSED.\n")
