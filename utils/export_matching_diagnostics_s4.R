# =====================================================================
# export_matching_diagnostics_s4.R — Export covariate-level balance and
# excluded/unmatched observation summaries across all 7 waves (10 km).
# =====================================================================
suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
})

source("utils/weights_load_matched.R")

WAVES <- c(1997L, 2008L, 2011L, 2013L, 2016L, 2018L, 2021L)
MATCH_VARS <- c(
  "treecover_area_2000",
  "slope_2000",
  "elevation_2000",
  "population_count_2000",
  "traveltime_2000_2000"
)
VAR_LABELS <- c(
  treecover_area_2000 = "Tree cover 2000 (ha in 10 km circle)",
  slope_2000 = "Mean slope (degrees)",
  elevation_2000 = "Mean elevation (m)",
  population_count_2000 = "Mean WorldPop 2000 count (persons/pixel)",
  traveltime_2000_2000 = "Travel time to city >=50k (minutes)"
)

wmean <- function(x, w) sum(x * w, na.rm = TRUE) / sum(w[!is.na(x)], na.rm = TRUE)

bal_rows <- list()
excl_rows <- list()

for (yr in WAVES) {
  hr <- readRDS(sprintf("data/derived/hr_%d_final.rds", yr)) |> st_drop_geometry()
  dm <- load_matched_weights(yr, radius = "10km", weighting = "original") |> st_drop_geometry()
  dc <- load_matched_weights(yr, radius = "10km", weighting = "approx_calibrated") |> st_drop_geometry()

  elig <- hr |>
    filter(GROUP %in% c("Treatment", "Control")) |>
    drop_na(all_of(MATCH_VARS))

  tr_pre <- elig |> filter(GROUP == "Treatment")
  ct_pre <- elig |> filter(GROUP == "Control")

  tr_m <- dm |> filter(GROUP == "Treatment") |> mutate(w_all = (hv005 / 1e6) * weights)
  ct_m <- dm |> filter(GROUP == "Control")   |> mutate(w_all = (hv005 / 1e6) * weights)
  tr_c <- dc |> filter(GROUP == "Treatment") |> mutate(w_all = (hv005 / 1e6) * weights)
  ct_c <- dc |> filter(GROUP == "Control")   |> mutate(w_all = (hv005 / 1e6) * weights)

  # Identify matched vs unmatched control households
  m_ctrl_keys <- paste(ct_m$hv001, ct_m$hv002, sep = "_")
  ct_unmatched <- ct_pre |> filter(!(paste(hv001, hv002, sep = "_") %in% m_ctrl_keys))
  hr_excluded <- hr |> filter(GROUP == "Excluded")

  for (v in MATCH_VARS) {
    den <- sd(tr_pre[[v]], na.rm = TRUE)
    m_tr_pre  <- mean(tr_pre[[v]], na.rm = TRUE)
    m_ct_pre  <- mean(ct_pre[[v]], na.rm = TRUE)
    m_tr_m    <- mean(tr_m[[v]], na.rm = TRUE)
    m_ct_m    <- mean(ct_m[[v]], na.rm = TRUE)
    m_tr_wall <- wmean(tr_m[[v]], tr_m$w_all)
    m_ct_wall <- wmean(ct_m[[v]], ct_m$w_all)
    m_tr_cal  <- wmean(tr_c[[v]], tr_c$w_all)
    m_ct_cal  <- wmean(ct_c[[v]], ct_c$w_all)

    bal_rows[[length(bal_rows) + 1L]] <- tibble(
      wave = yr,
      variable = v,
      variable_label = unname(VAR_LABELS[v]),
      sd_treated_ref = den,
      mean_trt_unw = m_tr_pre,
      mean_ctrl_pre_unw = m_ct_pre,
      mean_ctrl_matched_unw = m_ct_m,
      mean_trt_w_all = m_tr_wall,
      mean_ctrl_w_all = m_ct_wall,
      mean_ctrl_w_cal = m_ct_cal,
      smd_before = (m_tr_pre - m_ct_pre) / den,
      smd_matched = (m_tr_m - m_ct_m) / den,
      smd_combined = (m_tr_wall - m_ct_wall) / den,
      smd_calibrated = (m_tr_cal - m_ct_cal) / den
    )
  }

  excl_rows[[length(excl_rows) + 1L]] <- tibble(
    wave = yr,
    n_rural_total = nrow(hr),
    n_excluded_pre2008_nosivolo = nrow(hr_excluded),
    n_elig_missing_cov = sum(hr$GROUP %in% c("Treatment", "Control")) - nrow(elig),
    n_elig_treated = nrow(tr_pre),
    n_elig_control = nrow(ct_pre),
    n_matched_control = nrow(ct_m),
    n_unmatched_control = nrow(ct_unmatched),
    mean_wealth_excluded = wmean(hr_excluded$wealth_centile_rural_weighted, hr_excluded$hv005 / 1e6),
    mean_wealth_treated = wmean(tr_m$wealth_centile_rural_weighted, tr_m$w_all),
    mean_wealth_ctrl_matched = wmean(ct_m$wealth_centile_rural_weighted, ct_m$w_all),
    mean_wealth_ctrl_unmatched = wmean(ct_unmatched$wealth_centile_rural_weighted, ct_unmatched$hv005 / 1e6),
    mean_tree_ctrl_matched = mean(ct_m$treecover_area_2000, na.rm = TRUE),
    mean_tree_ctrl_unmatched = mean(ct_unmatched$treecover_area_2000, na.rm = TRUE),
    mean_travel_ctrl_matched = mean(ct_m$traveltime_2000_2000, na.rm = TRUE),
    mean_travel_ctrl_unmatched = mean(ct_unmatched$traveltime_2000_2000, na.rm = TRUE)
  )
}

dir.create("output/diagnostics", recursive = TRUE, showWarnings = FALSE)
write_csv(bind_rows(bal_rows), "output/diagnostics/covariate_balance_detailed.csv")
write_csv(bind_rows(excl_rows), "output/diagnostics/excluded_observations_summary.csv")
cat("Wrote output/diagnostics/covariate_balance_detailed.csv and excluded_observations_summary.csv.\n")
