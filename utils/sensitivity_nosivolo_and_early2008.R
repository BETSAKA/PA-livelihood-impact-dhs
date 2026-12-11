# =====================================================================
# sensitivity_nosivolo_and_early2008.R
# Two post-registration sensitivity checks requested for Section S2/S5:
#   1. Including Rivière Nosivolo (WDPAID 555697874) as an eligible PA
#      (53 post-2008 PAs instead of 52)
#   2. Excluding the five early Dec 2, 2008 individual-order PAs
#      (WDPAID 166880, 555549460, 555697877, 555697878, 555697897)
#      and all clusters within 10 km of them across all 7 waves
#      (47 post-2008 PAs; excluded catchments never enter controls)
#
# Both scenarios rebuild 10 km cluster classification (verbatim
# utils/spatial_classify_radii.R), household consolidation (using
# corrected 1981-2010 SPEI), and wave-specific genetic matching
# (verbatim utils/matching_genetic.R) in isolated caches under
# documentation/revision_sensitivities/, then estimate 2x2 endpoint
# (2008-2021), 2x2 placebo (1997-2008), and 7-wave staggered did2s.
#
# Exports:
#   - output/sensitivity/nosivolo_and_early2008_estimates.csv
#   - output/sensitivity/nosivolo_and_early2008_balance_and_support.csv
# =====================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(haven)
  library(lubridate)
  library(fixest)
  library(broom)
  library(cobalt)
  library(rgenoud)
  library(Matching)
})

source("utils/bjs_imputation.R")
source("utils/spatial_classify_radii.R")
source("utils/matching_genetic.R")
source("utils/data_validate_upstream.R")
select <- dplyr::select
filter <- dplyr::filter

WAVES <- c(1997L, 2008L, 2011L, 2013L, 2016L, 2018L, 2021L)
MATCH_VARS <- c(
  "treecover_area_2000", "slope_2000", "elevation_2000",
  "population_count_2000", "traveltime_2000_2000"
)
CONTROLS_PAP <- c("spei_wc_n_1", "hv219", "hv220", MATCH_VARS)
FS_CONTROLS <- paste(CONTROLS_PAP, collapse = " + ")

# 1. Load GPS cluster layers (identical to 01-treatment-assignment.qmd)
load_gps_wave <- function(yr) {
  if (yr == 2018L) {
    g <- st_read("data/raw/mics/2018/GPS Datasets/MadagascarMICS2018GPS.shp", quiet = TRUE) |>
      select(DHSYEAR = SVYYEARS, DHSCLUST = HH1, URBAN_RURA = HH6,
             LATNUM = LATITUDE, LONGNUM = LONGITUDE) |>
      mutate(
        DHSYEAR = as.integer(DHSYEAR),
        DHSCLUST = as.integer(DHSCLUST),
        URBAN_RURA = case_when(URBAN_RURA == "Urban" ~ "U", URBAN_RURA == "Rural" ~ "R", TRUE ~ NA_character_)
      )
  } else {
    p <- c(
      `1997` = "data/raw/dhs/DHS_1997/MDGE32FL/MDGE32FL.shp",
      `2008` = "data/raw/dhs/DHS_2008/MDGE53FL/MDGE53FL.shp",
      `2011` = "data/raw/dhs/DHS_2011/MDGE61FL/MDGE61FL.shp",
      `2013` = "data/raw/dhs/DHS_2013/MDGE6AFL/MDGE6AFL.shp",
      `2016` = "data/raw/dhs/DHS_2016/MDGE71FL/MDGE71FL.shp",
      `2021` = "data/raw/dhs/DHS_2021/MDGE81FL/MDGE81FL.shp"
    )[[as.character(yr)]]
    g <- st_read(p, quiet = TRUE) |>
      mutate(DHSYEAR = as.integer(DHSYEAR), DHSCLUST = as.integer(DHSCLUST))
  }
  g |> filter(LONGNUM != 0 | LATNUM != 0)
}
gps_list <- setNames(lapply(WAVES, load_gps_wave), as.character(WAVES))

# 2. Load consolidated 10 km hr_<yr>_final.rds (already has corrected 1981-2010 SPEI
#    and static 2000 covariates & wealth outcomes; we only replace the cluster classification!)
hr_base_list <- setNames(lapply(WAVES, function(yr) {
  readRDS(sprintf("data/derived/hr_%d_final.rds", yr)) |>
    select(-any_of(c("GROUP", "WDPAID", "STATUS_YR", "IUCN_CAT",
                     "treatment_date", "treatment_year", "dist_km", "treated_now")))
}), as.character(WAVES))

# Prepare spatial classification state
tc_prepare()
st <- tc_state
nosivolo_id <- 555697874L
early5_ids <- c(166880L, 555549460L, 555697877L, 555697878L, 555697897L)

# Verify baseline classification against current production
class_prod <- read_csv("data/derived/cluster_treatment_classification_staggered.csv", show_col_types = FALSE)

run_scenario <- function(scenario_id, scenario_label, universe_ids, extra_excl_ids, cache_dir) {
  cat(sprintf("\n================ SCENARIO: %s ================\n", scenario_label)); flush.console()
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

  # A. Reclassify all 7 waves at 10 km
  class_sf <- bind_rows(lapply(WAVES, function(y) {
    tc_classify_clusters(
      gps_list[[as.character(y)]],
      y,
      buffer_dist = 10000,
      state = st,
      first_tbl = st$pa_first_main,
      universe_ids = universe_ids,
      extra_excl_ids = extra_excl_ids
    )
  }))
  # Verify invariants T1-T10
  inv <- tc_classification_invariants(
    class_sf,
    buffer_dist = 10000,
    state = st,
    first_tbl = st$pa_first_main,
    universe_ids = universe_ids,
    extra_excl_ids = extra_excl_ids
  )
  stopifnot(
    "Invariants T1-T10 failed" = all(unlist(inv |> select(matches("^t[0-9]+_"))) == 0)
  )

  class_df <- class_sf |>
    st_drop_geometry() |>
    transmute(
      DHSYEAR = as.integer(DHSYEAR),
      DHSCLUST = as.integer(DHSCLUST),
      GROUP,
      WDPAID = as.integer(WDPAID),
      STATUS_YR = as.integer(STATUS_YR),
      IUCN_CAT,
      treatment_date = as.Date(treatment_date),
      treatment_year = as.integer(format(treatment_date, "%Y")),
      dist_km,
      treated_now = as.integer(treated_now)
    )

  # Compare cluster reassignment vs production
  cmp_cls <- class_prod |>
    transmute(DHSYEAR = as.integer(DHSYEAR), DHSCLUST = as.integer(DHSCLUST),
              GROUP_prod = GROUP, WDPAID_prod = as.integer(WDPAID)) |>
    inner_join(class_df |> select(DHSYEAR, DHSCLUST, GROUP_new = GROUP, WDPAID_new = WDPAID),
               by = c("DHSYEAR", "DHSCLUST"))
  cat("Cluster reclassification matrix (prod -> new):\n")
  print(table(Prod = cmp_cls$GROUP_prod, New = cmp_cls$GROUP_new))
  flush.console()

  # B. Rebuild matched samples for each wave (reuse production weights/pairs ONLY if eligible frame is identical!)
  bal_rows <- list()
  matched_waves <- list()

  for (yr in WAVES) {
    hr_sc <- hr_base_list[[as.character(yr)]] |>
      left_join(class_df |> filter(DHSYEAR == yr) |> select(-DHSYEAR),
                by = c("hv001" = "DHSCLUST"))

    # Check if eligible frame (Treatment/Control) is identical to production for this wave
    hr_prod <- readRDS(sprintf("data/derived/hr_%d_final.rds", yr))
    elig_sc <- hr_sc |> filter(GROUP %in% c("Treatment", "Control")) |> drop_na(all_of(MATCH_VARS))
    elig_pr <- hr_prod |> filter(GROUP %in% c("Treatment", "Control")) |> drop_na(all_of(MATCH_VARS))
    same_frame <- (nrow(elig_sc) == nrow(elig_pr)) &&
      identical(paste(elig_sc$hv001, elig_sc$hv002, elig_sc$GROUP),
                paste(elig_pr$hv001, elig_pr$hv002, elig_pr$GROUP))

    match_path <- file.path(cache_dir, sprintf("matching_result_%d.rds", yr))
    matched_path <- file.path(cache_dir, sprintf("data_matched_%d.rds", yr))

    if (same_frame) {
      cat(sprintf("  Wave %d: eligible frame identical to production -> reusing verified matching pairs\n", yr)); flush.console()
      mr <- readRDS(sprintf("data/derived/matching_result_%d.rds", yr))
      tr_idx <- mr$pair_index_treated
      ct_idx <- sort(mr$pair_index_control)
      dm <- elig_sc[c(tr_idx, ct_idx), ]
      dm$weights <- 1
      saveRDS(mr, match_path)
      saveRDS(dm, matched_path)
    } else {
      cat(sprintf("  Wave %d: eligible frame changed (T=%d vs prod %d, C=%d vs prod %d) -> running genetic matching...\n",
                  yr, sum(elig_sc$GROUP == "Treatment"), sum(elig_pr$GROUP == "Treatment"),
                  sum(elig_sc$GROUP == "Control"), sum(elig_pr$GROUP == "Control"))); flush.console()
      run_matching_year_v2(
        year = yr,
        dat = hr_sc,
        matching_variables = MATCH_VARS,
        cache_dir = cache_dir,
        file_suffix = "",
        overwrite = list(gen = !file.exists(file.path(cache_dir, sprintf("gen_weights_%d.rds", yr))),
                         match = !file.exists(match_path))
      )
      mr <- readRDS(match_path)
      dm <- readRDS(matched_path)
    }

    # Compute combined-weight max |SMD|
    dm_w <- dm |> mutate(w_all = (hv005 / 1e6) * weights)
    tr_d <- dm_w |> filter(GROUP == "Treatment")
    ct_d <- dm_w |> filter(GROUP == "Control")
    smd_comb <- vapply(MATCH_VARS, function(v) {
      den <- sd(tr_d[[v]], na.rm = TRUE)
      abs(weighted.mean(tr_d[[v]], tr_d$w_all) - weighted.mean(ct_d[[v]], ct_d$w_all)) / den
    }, numeric(1))

    bal_rows[[as.character(yr)]] <- tibble(
      scenario_id = scenario_id,
      scenario_label = scenario_label,
      wave = yr,
      same_as_prod_frame = same_frame,
      n_eligible = mr$meta$n_eligible,
      n_treated_elig = mr$meta$n_treated,
      n_control_elig = mr$meta$n_control,
      n_matched = mr$meta$n_matched,
      n_treated_eas = n_distinct(dm$hv001[dm$GROUP == "Treatment"]),
      n_control_eas = n_distinct(dm$hv001[dm$GROUP == "Control"]),
      n_treated_pas = n_distinct(dm$WDPAID[dm$GROUP == "Treatment"]),
      max_smd_before = max(abs(mr$meta$smd_before)),
      max_smd_match = mr$meta$max_smd_after,
      max_smd_combined = max(smd_comb),
      caliper_factor = mr$meta$caliper_factor,
      caliper_widen = mr$meta$caliper_widen
    )

    spei_ren <- setNames(sprintf("spei_wc_%d", c(yr - 2L, yr - 1L, yr)),
                         c("spei_wc_n_2", "spei_wc_n_1", "spei_wc_n"))
    matched_waves[[as.character(yr)]] <- dm |>
      rename(!!!spei_ren) |>
      mutate(
        hv219 = factor(zap_labels(hv219), levels = c(1, 2), labels = c("Homme", "Femme")),
        hv220 = as.numeric(zap_labels(hv220)),
        treat = as.integer(GROUP == "Treatment"),
        treatment_date = as.Date(treatment_date),
        survey_ref_date = as.Date(sprintf("%d-06-01", DHSYEAR)),
        w_svy = hv005 / 1e6,
        w_all = w_svy * as.numeric(weights),
        cluster_uid = interaction(DHSYEAR, hv001, drop = TRUE)
      )
  }

  dat <- bind_rows(matched_waves) |>
    mutate(
      treat_on = as.integer(GROUP == "Treatment" & survey_ref_date >= treatment_date),
      g_eff = {
        ty <- as.integer(format(treatment_date, "%Y"))
        ty[is.na(ty)] <- 2000L
        if_else(treat == 1L, ty + as.integer(treatment_date > as.Date(sprintf("%d-06-01", ty))), NA_integer_)
      },
      treatment_cohort = factor(if_else(treat == 1L, as.character(g_eff), "never"))
    )

  # C. Estimate 2x2 endpoint (2008-2021), 2x2 placebo (1997-2008), and 7-wave staggered did2s
  f_2x2 <- as.formula(paste("wealth_centile_rural_weighted ~ treat + post + treat_post +", FS_CONTROLS))

  d_main <- dat |> filter(DHSYEAR %in% c(2008L, 2021L)) |>
    mutate(post = as.integer(DHSYEAR == 2021L), treat_post = treat * post)
  m_main <- feols(f_2x2, data = d_main, weights = ~ w_all, cluster = ~ cluster_uid)

  d_plac <- dat |> filter(DHSYEAR %in% c(1997L, 2008L)) |>
    mutate(post = as.integer(DHSYEAR == 2008L), treat_post = treat * post)
  m_plac <- feols(f_2x2, data = d_plac, weights = ~ w_all, cluster = ~ cluster_uid)

  m_stag <- bjs_imputation(
    data = dat,
    yname = "wealth_centile_rural_weighted",
    rhs_controls = FS_CONTROLS,
    fe_vars = c("treatment_cohort", "DHSYEAR"),
    treat_col = "treat_on",
    g_col = "g_eff",
    t_col = "DHSYEAR",
    w_col = "w_all",
    cluster_col = "cluster_uid"
  )

  extract_est <- function(m, df_sub, analysis_lbl, term_nm) {
    if (inherits(m, "bjs_imputation")) {
      t <- m$tidy |> filter(term == term_nm)
      n_o <- m$n_obs
      n_c <- m$n_clusters
    } else {
      t <- broom::tidy(m, conf.int = TRUE) |> filter(term == term_nm)
      n_o <- nobs(m)
      n_c <- n_distinct(df_sub$cluster_uid)
    }
    tibble(
      scenario_id = scenario_id,
      scenario_label = scenario_label,
      analysis = analysis_lbl,
      estimate = t$estimate,
      std.error = t$std.error,
      conf.low = t$conf.low,
      conf.high = t$conf.high,
      p.value = t$p.value,
      n_obs = n_o,
      n_clusters = n_c,
      n_treated_eas = n_distinct(df_sub$cluster_uid[df_sub$GROUP == "Treatment"]),
      n_control_eas = n_distinct(df_sub$cluster_uid[df_sub$GROUP == "Control"]),
      n_treated_pas = n_distinct(df_sub$WDPAID[df_sub$GROUP == "Treatment"])
    )
  }

  ests <- bind_rows(
    extract_est(m_main, d_main, "2x2 Endpoint DID (2008-2021)", "treat_post"),
    extract_est(m_plac, d_plac, "2x2 Placebo DID (1997-2008)", "treat_post"),
    extract_est(m_stag, dat, "Staggered Static BJS (7 waves)", "treat_on::1")
  )
  print(ests, width = 160)
  flush.console()

  list(estimates = ests, balance = bind_rows(bal_rows))
}

args <- commandArgs(trailingOnly = TRUE)
mode <- if (length(args) >= 1L) args[1] else "all"
dir.create("documentation/revision_sensitivities", recursive = TRUE, showWarnings = FALSE)
dir.create("output/sensitivity", recursive = TRUE, showWarnings = FALSE)

if (mode %in% c("all", "nosivolo")) {
  res_nos <- run_scenario(
    scenario_id = "S_nosivolo",
    scenario_label = "Include Rivière Nosivolo (53 PAs, 10 km)",
    universe_ids = c(st$pa_universe_ids_main, nosivolo_id),
    extra_excl_ids = setdiff(st$pa_extra_excl_main, nosivolo_id),
    cache_dir = "documentation/revision_sensitivities/nosivolo_cache"
  )
  saveRDS(res_nos, "documentation/revision_sensitivities/res_nosivolo.rds")
}

if (mode %in% c("all", "early2008")) {
  res_e5 <- run_scenario(
    scenario_id = "S_excl_early5_2008",
    scenario_label = "Exclude 5 Dec-2008 PAs across all waves (47 PAs, 10 km)",
    universe_ids = setdiff(st$pa_universe_ids_main, early5_ids),
    extra_excl_ids = c(st$pa_extra_excl_main, early5_ids),
    cache_dir = "documentation/revision_sensitivities/excl_early5_cache"
  )
  saveRDS(res_e5, "documentation/revision_sensitivities/res_early2008.rds")
}

if (mode %in% c("all", "combine") ||
    (file.exists("documentation/revision_sensitivities/res_nosivolo.rds") &&
     file.exists("documentation/revision_sensitivities/res_early2008.rds"))) {
  r1 <- readRDS("documentation/revision_sensitivities/res_nosivolo.rds")
  r2 <- readRDS("documentation/revision_sensitivities/res_early2008.rds")
  all_est <- bind_rows(r1$estimates, r2$estimates)
  all_bal <- bind_rows(r1$balance, r2$balance)
  write_csv(all_est, "output/sensitivity/nosivolo_and_early2008_estimates.csv")
  write_csv(all_bal, "output/sensitivity/nosivolo_and_early2008_balance_and_support.csv")
  cat("\nWrote output/sensitivity/nosivolo_and_early2008_estimates.csv and balance_and_support.csv.\n")
}
