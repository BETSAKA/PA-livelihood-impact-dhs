# Run Assignment C5b-2 — Step 3: H1 residence-history endpoint sensitivity (C33-C34)
# Preserves C01 outcome (wealth_centile_rural_weighted), controls, w_all, feols, cluster_uid.
# Strictly a descriptive sensitivity against selective in-migration; NOT a causal effect on stayers.
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

source("utils/jde_migration_helpers.R")
source("utils/jde_migration_estimation.R")

spine <- load_matched_spine_10km(waves = c(2008L, 2021L))
mig_women <- build_migration_women_15_49(spine)
hh_stayer <- build_household_stayer_indicators(spine, mig_women)

h1_sens <- estimate_c5b2_h1_stayer_sensitivity(hh_stayer)

readr::write_csv(h1_sens$results, "output/c5b_2_h1_stayer_sensitivity.csv")
readr::write_csv(h1_sens$full_coefs, "output/c5b_2_h1_stayer_full_coefs.csv")

# Also export wave x group sample counts for transparent coverage decomposition
cov_decomp <- bind_rows(
  hh_stayer |> mutate(sample = "Full C01 matched endpoint (C01_recheck)"),
  hh_stayer |> filter(!is.na(hh_no_post2008)) |> mutate(sample = "Complete residence history (C33)"),
  hh_stayer |> filter(!is.na(hh_no_post2008), hh_no_post2008 == TRUE) |> mutate(sample = "No post-2008 arrivals (C34)")
) |>
  group_by(sample, DHSYEAR, GROUP) |>
  summarise(
    n_hh = n(),
    n_clusters = n_distinct(cluster_uid),
    n_pas = n_distinct(WDPAID[!is.na(WDPAID)]),
    sum_w_all = round(sum(w_all), 2),
    mean_wealth_w = round(w_mean_safe(wealth_centile_rural_weighted, w_all), 2),
    .groups = "drop"
  )
readr::write_csv(cov_decomp, "output/c5b_2_h1_stayer_sample_counts.csv")

cat("=== C5b-2 H1 ENDPOINT RESIDENCE-HISTORY SENSITIVITY (2008-2021, w_all) ===\n")
print(
  h1_sens$results |>
    select(spec_id, analysis, estimate, std.error, conf.low, conf.high,
           p.value, outcome_mean_pre_ctrl, n_obs, n_clusters),
  n = 10, width = 200
)
cat("\nCoverage decomposition:\n")
print(cov_decomp, n = 20, width = 200)
