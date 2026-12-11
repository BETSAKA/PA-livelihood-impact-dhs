# =====================================================================
# migration_estimate_models.R — Reusable econometric estimation & MHT
# helpers for Assignment C5b-2 (Chapter 09 migration, residential
# separation, household demographic proxies, and H1 stayer sensitivity).
#
# Conventions (frozen in specification_manifest_C.csv, C26-C35):
#   - 10 km original matched allocations (via utils/migration_build_outcomes.R)
#   - Nominal-wave treatment, cohort g_eff, treat_on, EA x wave clustering
#   - PAP controls: spei_wc_n_1 (prior-year SPEI only), hv219, hv220,
#     5 static 2000 matching covariates (+ v012 for individual women;
#     education excluded)
#   - Weights: w_ind (women 15-49) and w_all (households)
#   - Multiple testing (dated author decision 2026-12-05):
#       * 7 approved outcomes (C26-C32) = one nonregistered exploratory family
#       * Endpoint DID (2008-2021): BH across m = 7 (principal exploratory)
#       * Staggered static did2s: separate BH across m = 7 (supplementary)
#       * Placebo DID (1997-2008): separate diagnostic family, Holm (m = 7)
#       * H1 stayer sensitivities (C33-C34) excluded from MHT families;
#         registered H2/H3 families (C21) unaltered.
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(tibble)
  library(fixest)
  library(broom)
  library(readr)
})

if (!exists("bjs_imputation") && file.exists("utils/bjs_imputation.R")) {
  source("utils/bjs_imputation.R", local = FALSE)
}

if (!exists("load_matched_spine_10km") && file.exists("utils/migration_build_outcomes.R")) {
  source("utils/migration_build_outcomes.R", local = TRUE)
}

MIGRATION_CTRL_HH <- c(
  "spei_wc_n_1", "hv219", "hv220",
  "treecover_area_2000", "slope_2000", "elevation_2000",
  "population_count_2000", "traveltime_2000_2000"
)

MIGRATION_CTRL_IND <- c("v012", MIGRATION_CTRL_HH)

# Registry of the 7 approved econometric outcomes (C26-C32)
migration_outcome_registry <- function() {
  tibble::tribble(
    ~spec_id, ~unit_level,   ~outcome,               ~outcome_label,                                   ~outcome_tier,                 ~outcome_units,                ~waves_label,
    "C26",    "women_15_49", "migrant_recent",       "Recent in-migration (<= 5 yrs)",                 "Direct migration",            "proportion (0-1 indicator)",  "1997;2008;2018;2021",
    "C27",    "women_15_49", "migrant_recent_urban", "Recent urban-origin in-migration (<= 5 yrs)",    "Direct migration",            "proportion (0-1 indicator)",  "1997;2008;2018;2021",
    "C28",    "women_15_49", "n_ch_else",            "Surviving children living elsewhere",            "Residential separation proxy","count of surviving children", "1997;2008;2011;2013;2016;2018;2021",
    "C29",    "household",   "n_dejure",             "De jure household size",                         "Household demographic proxy", "count of persons",            "1997;2008;2011;2013;2016;2018;2021",
    "C30",    "household",   "n_prime_15_49",        "Adults aged 15-49 in household",                 "Household demographic proxy", "count of adults aged 15-49",  "1997;2008;2011;2013;2016;2018;2021",
    "C31",    "household",   "prop_male_15_49",      "Male share among adults aged 15-49",             "Household demographic proxy", "proportion (0-1 share)",      "1997;2008;2011;2013;2016;2018;2021",
    "C32",    "household",   "any_absent_dejure",    "Temporarily absent usual HH member (any)",       "Temporary-absence proxy",     "proportion (0-1 indicator)",  "1997;2008;2011;2013;2016;2018;2021"
  )
}

w_mean_safe <- function(x, w) {
  ok <- !is.na(x) & !is.na(w) & is.finite(x) & is.finite(w)
  if (!any(ok) || sum(w[ok]) <= 0) return(NA_real_)
  sum(x[ok] * w[ok]) / sum(w[ok])
}

# Check connected bipartite first-stage support for staggered did2s
check_did2s_first_stage_support <- function(df, outcome, controls, weight_col) {
  req_cols <- c(outcome, controls, weight_col, "treatment_cohort", "DHSYEAR", "treat_on", "cluster_uid")
  d <- df |>
    filter(complete.cases(pick(all_of(req_cols))))

  unt <- d |> filter(treat_on == 0L)
  trt <- d |> filter(treat_on == 1L)

  unt_cohorts <- sort(unique(as.character(unt$treatment_cohort)))
  trt_cohorts <- sort(unique(as.character(trt$treatment_cohort)))
  missing_cohorts <- setdiff(trt_cohorts, unt_cohorts)

  unt_waves <- sort(unique(unt$DHSYEAR))
  trt_waves <- sort(unique(trt$DHSYEAR))
  missing_waves <- setdiff(trt_waves, unt_waves)

  cohort_tab <- unt |>
    group_by(treatment_cohort) |>
    summarise(
      n_untreated_obs = n(),
      n_untreated_clusters = n_distinct(cluster_uid),
      n_untreated_waves = n_distinct(DHSYEAR),
      .groups = "drop"
    )

  # Fit standalone first stage on untreated observations to inspect collinearity/rank
  fs_fml <- as.formula(paste0(outcome, " ~ ", paste(controls, collapse = " + "), " | treatment_cohort + DHSYEAR"))
  fs_warn <- character(0)
  fs_fit <- withCallingHandlers(
    fixest::feols(fs_fml, data = unt, weights = as.formula(paste0("~", weight_col)), cluster = ~ cluster_uid),
    warning = function(w) {
      fs_warn <<- c(fs_warn, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  collinear_vars <- if (length(fs_fit$collin.var) > 0) paste(fs_fit$collin.var, collapse = ";") else ""
  fe_sizes <- fs_fit$fixef_sizes
  n_fe_cohort <- unname(fe_sizes["treatment_cohort"])
  n_fe_wave <- unname(fe_sizes["DHSYEAR"])
  all_fe_present <- identical(as.integer(n_fe_cohort), length(unt_cohorts)) &&
    identical(as.integer(n_fe_wave), length(unt_waves))

  estimable <- (length(missing_cohorts) == 0L) &&
    (length(missing_waves) == 0L) &&
    all_fe_present &&
    (length(fs_fit$collin.var) == 0L)

  min_row <- cohort_tab |> arrange(n_untreated_clusters, n_untreated_obs) |> slice(1)
  note <- sprintf(
    "all_treated_cohorts_in_fs=%s; missing_cohorts=%s; missing_waves=%s; min_untreated_cohort=%s (%d obs, %d clusters, %d waves); fs_collinear=%s",
    length(missing_cohorts) == 0L,
    if (length(missing_cohorts) == 0L) "none" else paste(missing_cohorts, collapse = ","),
    if (length(missing_waves) == 0L) "none" else paste(missing_waves, collapse = ","),
    as.character(min_row$treatment_cohort),
    min_row$n_untreated_obs,
    min_row$n_untreated_clusters,
    min_row$n_untreated_waves,
    if (nzchar(collinear_vars)) collinear_vars else "none"
  )

  list(
    estimable = estimable,
    n_obs = nrow(d),
    n_untreated = nrow(unt),
    n_treated = nrow(trt),
    n_clusters = n_distinct(d$cluster_uid),
    missing_cohorts = missing_cohorts,
    missing_waves = missing_waves,
    cohort_table = cohort_tab,
    collinear_vars = collinear_vars,
    fs_warnings = fs_warn,
    support_note = note
  )
}

# Fit one 2x2 DID model (Endpoint 2008-2021 or Placebo 1997-2008)
fit_c5b2_2x2 <- function(df, spec_row, controls, weight_col, weight_scheme,
                         pre_year, post_year, analysis_label, reporting_role) {
  req_cols <- c(spec_row$outcome, controls, weight_col, "treat", "DHSYEAR", "GROUP", "WDPAID", "cluster_uid")
  d <- df |>
    filter(DHSYEAR %in% c(as.integer(pre_year), as.integer(post_year))) |>
    filter(!is.na(.data[[spec_row$outcome]])) |>
    filter(complete.cases(pick(all_of(c(controls, weight_col))))) |>
    mutate(
      post = as.integer(DHSYEAR == as.integer(post_year)),
      treat_post = treat * post
    )

  fml <- as.formula(paste0(
    spec_row$outcome, " ~ treat + post + treat_post + ",
    paste(controls, collapse = " + ")
  ))

  warns <- character(0)
  mod <- withCallingHandlers(
    fixest::feols(
      fml,
      data = d,
      weights = as.formula(paste0("~", weight_col)),
      cluster = ~ cluster_uid
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  td <- broom::tidy(mod, conf.int = TRUE)
  n_obs_model <- as.integer(stats::nobs(mod))
  n_clusters_model <- as.integer(attr(mod$cov.scaled, "G"))
  stopifnot(
    length(n_clusters_model) == 1L,
    n_obs_model == nrow(d),
    n_clusters_model == n_distinct(d$cluster_uid)
  )

  y <- d[[spec_row$outcome]]
  w <- d[[weight_col]]

  res_row <- td |>
    filter(term == "treat_post") |>
    mutate(
      spec_id = spec_row$spec_id,
      outcome = spec_row$outcome,
      outcome_label = spec_row$outcome_label,
      outcome_tier = spec_row$outcome_tier,
      outcome_units = spec_row$outcome_units,
      unit_level = spec_row$unit_level,
      analysis = analysis_label,
      estimator = "WLS feols 2x2 DID",
      reporting_role = reporting_role,
      waves = sprintf("%d;%d", as.integer(pre_year), as.integer(post_year)),
      outcome_mean_all = w_mean_safe(y, w),
      outcome_mean_ctrl = w_mean_safe(y[d$treat == 0L], w[d$treat == 0L]),
      outcome_mean_pre_ctrl = w_mean_safe(y[d$treat == 0L & d$post == 0L], w[d$treat == 0L & d$post == 0L]),
      outcome_mean_pre_treat = w_mean_safe(y[d$treat == 1L & d$post == 0L], w[d$treat == 1L & d$post == 0L]),
      n_obs = nrow(d),
      n_obs_model = n_obs_model,
      n_clusters = n_distinct(d$cluster_uid),
      n_clusters_model = n_clusters_model,
      n_treated_obs = sum(d$treat == 1L),
      n_control_obs = sum(d$treat == 0L),
      n_treated_eas = n_distinct(d$cluster_uid[d$treat == 1L]),
      n_treated_pas = n_distinct(d$WDPAID[d$treat == 1L & !is.na(d$WDPAID)]),
      weight_scheme = weight_scheme,
      inference = "EA x survey-wave clusters (cluster_uid)",
      estimable = TRUE,
      model_warnings = if (length(warns) == 0L) "" else paste(warns, collapse = " | "),
      support_note = sprintf("pre=%d, post=%d, complete_case=100%% of non-NA outcome", as.integer(pre_year), as.integer(post_year))
    )

  full_coefs <- td |>
    mutate(
      spec_id = spec_row$spec_id,
      outcome = spec_row$outcome,
      analysis = analysis_label,
      n_obs = n_obs_model,
      n_clusters = n_clusters_model
    )

  list(model = mod, summary_row = res_row, full_coefs = full_coefs)
}

# Fit one staggered static BJS model with explicit first-stage support guard
fit_c5b2_staggered <- function(df, spec_row, controls, weight_col, weight_scheme,
                               analysis_label = "Staggered static BJS",
                               reporting_role = "Nonregistered exploratory (supplementary)") {
  sup <- check_did2s_first_stage_support(df, spec_row$outcome, controls, weight_col)
  req_cols <- c(spec_row$outcome, controls, weight_col, "treatment_cohort", "DHSYEAR", "treat_on", "treat", "cluster_uid")
  d <- df |>
    filter(complete.cases(pick(all_of(req_cols))))

  y <- d[[spec_row$outcome]]
  w <- d[[weight_col]]

  if (!isTRUE(sup$estimable)) {
    res_row <- tibble(
      term = "treat_on::1",
      estimate = NA_real_, std.error = NA_real_, statistic = NA_real_,
      p.value = NA_real_, conf.low = NA_real_, conf.high = NA_real_,
      spec_id = spec_row$spec_id,
      outcome = spec_row$outcome,
      outcome_label = spec_row$outcome_label,
      outcome_tier = spec_row$outcome_tier,
      outcome_units = spec_row$outcome_units,
      unit_level = spec_row$unit_level,
      analysis = analysis_label,
      estimator = "BJS (2024) WLS imputation static",
      reporting_role = reporting_role,
      waves = paste(sort(unique(d$DHSYEAR)), collapse = ";"),
      outcome_mean_all = w_mean_safe(y, w),
      outcome_mean_ctrl = w_mean_safe(y[d$treat == 0L], w[d$treat == 0L]),
      outcome_mean_pre_ctrl = w_mean_safe(y[d$treat_on == 0L], w[d$treat_on == 0L]),
      outcome_mean_pre_treat = w_mean_safe(y[d$treat == 1L & d$treat_on == 0L], w[d$treat == 1L & d$treat_on == 0L]),
      n_obs = nrow(d),
      n_obs_model = NA_integer_,
      n_clusters = n_distinct(d$cluster_uid),
      n_clusters_model = NA_integer_,
      n_treated_obs = sum(d$treat_on == 1L),
      n_control_obs = sum(d$treat_on == 0L),
      n_treated_eas = n_distinct(d$cluster_uid[d$treat_on == 1L]),
      n_treated_pas = n_distinct(d$WDPAID[d$treat_on == 1L & !is.na(d$WDPAID)]),
      weight_scheme = weight_scheme,
      inference = "BJS Theorem 3 conservative EA x wave clustered SE",
      estimable = FALSE,
      model_warnings = paste(sup$fs_warnings, collapse = " | "),
      support_note = paste0("UNESTIMABLE: ", sup$support_note)
    )
    return(list(model = NULL, summary_row = res_row, full_coefs = tibble(), support = sup))
  }

  rhs_ctrl <- paste(controls, collapse = " + ")
  warns <- character(0)
  mod <- withCallingHandlers(
    bjs_imputation(
      data = d,
      yname = spec_row$outcome,
      rhs_controls = rhs_ctrl,
      fe_vars = c("treatment_cohort", "DHSYEAR"),
      treat_col = "treat_on",
      g_col = "g_eff",
      t_col = "DHSYEAR",
      w_col = weight_col,
      cluster_col = "cluster_uid"
    ),
    warning = function(w) {
      warns <<- c(warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )

  td <- mod$tidy
  n_obs_model <- as.integer(mod$n_obs)
  n_clusters_model <- as.integer(mod$n_clusters)
  stopifnot(n_obs_model == nrow(d), n_clusters_model == n_distinct(d$cluster_uid))

  res_row <- td |>
    filter(term == "treat_on::1") |>
    mutate(
      spec_id = spec_row$spec_id,
      outcome = spec_row$outcome,
      outcome_label = spec_row$outcome_label,
      outcome_tier = spec_row$outcome_tier,
      outcome_units = spec_row$outcome_units,
      unit_level = spec_row$unit_level,
      analysis = analysis_label,
      estimator = "BJS (2024) WLS imputation static",
      reporting_role = reporting_role,
      waves = paste(sort(unique(d$DHSYEAR)), collapse = ";"),
      outcome_mean_all = w_mean_safe(y, w),
      outcome_mean_ctrl = w_mean_safe(y[d$treat == 0L], w[d$treat == 0L]),
      outcome_mean_pre_ctrl = w_mean_safe(y[d$treat_on == 0L], w[d$treat_on == 0L]),
      outcome_mean_pre_treat = w_mean_safe(y[d$treat == 1L & d$treat_on == 0L], w[d$treat == 1L & d$treat_on == 0L]),
      n_obs = nrow(d),
      n_obs_model = n_obs_model,
      n_clusters = n_distinct(d$cluster_uid),
      n_clusters_model = n_clusters_model,
      n_treated_obs = sum(d$treat_on == 1L),
      n_control_obs = sum(d$treat_on == 0L),
      n_treated_eas = n_distinct(d$cluster_uid[d$treat_on == 1L]),
      n_treated_pas = n_distinct(d$WDPAID[d$treat_on == 1L & !is.na(d$WDPAID)]),
      weight_scheme = weight_scheme,
      inference = "BJS Theorem 3 conservative EA x wave clustered SE",
      estimable = TRUE,
      model_warnings = if (length(warns) == 0L) "" else paste(warns, collapse = " | "),
      support_note = sup$support_note
    )

  full_coefs <- td |>
    mutate(
      spec_id = spec_row$spec_id,
      outcome = spec_row$outcome,
      analysis = analysis_label,
      n_obs = n_obs_model,
      n_clusters = n_clusters_model
    )

  list(model = mod, summary_row = res_row, full_coefs = full_coefs, support = sup)
}

# Run all 3 estimators for a set of outcomes (individual or household)
estimate_c5b2_outcome_block <- function(df, unit_level = c("women_15_49", "household")) {
  unit_level <- match.arg(unit_level)
  reg <- migration_outcome_registry() |> filter(unit_level == !!unit_level)
  controls <- if (unit_level == "women_15_49") MIGRATION_CTRL_IND else MIGRATION_CTRL_HH
  weight_col <- if (unit_level == "women_15_49") "w_ind" else "w_all"
  weight_scheme <- if (unit_level == "women_15_49") {
    "original individual (w_ind = w_ind_svy x w_match)"
  } else {
    "original household (w_all = w_svy x w_match)"
  }

  models <- list()
  rows <- list()
  coefs <- list()
  fs_tables <- list()

  for (i in seq_len(nrow(reg))) {
    sr <- reg[i, ]
    # Endpoint DID 2008-2021
    m_end <- fit_c5b2_2x2(
      df, sr, controls, weight_col, weight_scheme,
      pre_year = 2008L, post_year = 2021L,
      analysis_label = "Endpoint DID (2008-2021)",
      reporting_role = "Nonregistered exploratory (principal)"
    )
    # Placebo DID 1997-2008
    m_plc <- fit_c5b2_2x2(
      df, sr, controls, weight_col, weight_scheme,
      pre_year = 1997L, post_year = 2008L,
      analysis_label = "Placebo DID (1997-2008)",
      reporting_role = "Nonregistered exploratory (placebo diagnostic)"
    )
    # Staggered static BJS (all available comparable waves)
    m_stg <- fit_c5b2_staggered(
      df, sr, controls, weight_col, weight_scheme,
      analysis_label = "Staggered static BJS",
      reporting_role = "Nonregistered exploratory (supplementary)"
    )

    models[[sr$spec_id]] <- list(endpoint = m_end$model, placebo = m_plc$model, staggered = m_stg$model)
    rows[[length(rows) + 1L]] <- bind_rows(m_end$summary_row, m_plc$summary_row, m_stg$summary_row)
    coefs[[length(coefs) + 1L]] <- bind_rows(m_end$full_coefs, m_plc$full_coefs, m_stg$full_coefs)
    fs_tables[[length(fs_tables) + 1L]] <- m_stg$support$cohort_table |>
      mutate(
        spec_id = sr$spec_id,
        outcome = sr$outcome,
        waves = m_stg$summary_row$waves,
        estimable = m_stg$support$estimable,
        .before = 1
      )
  }

  list(
    results = bind_rows(rows),
    full_coefs = bind_rows(coefs),
    first_stage_support = bind_rows(fs_tables),
    models = models
  )
}

# Run H1 residence-history endpoint sensitivity (2008-2021):
#   - Full C01 benchmark check (reproduces C01 exactly)
#   - C33: Complete residence-history benchmark (!is.na(hh_no_post2008))
#   - C34: Long-term resident restriction (hh_no_post2008 == TRUE)
estimate_c5b2_h1_stayer_sensitivity <- function(hh_stayer) {
  d_end <- hh_stayer |> filter(DHSYEAR %in% c(2008L, 2021L))

  # Verify zero partial missing duration among households with known residence history
  stopifnot(
    sum(!is.na(d_end$hh_no_post2008) & d_end$n_women_missing_dur > 0L) == 0L,
    all(d_end$hh_no_post2008[d_end$DHSYEAR == 2008L & !is.na(d_end$hh_no_post2008)] == TRUE)
  )

  specs <- list(
    list(
      spec_id = "C01_recheck",
      outcome = "wealth_centile_rural_weighted",
      outcome_label = "Rural wealth centile — full C01 endpoint benchmark",
      outcome_tier = "Primary H1 benchmark (C01 reproduction check)",
      outcome_units = "wealth centile 0-100",
      unit_level = "household",
      analysis = "H1 Endpoint DID (2008-2021) — Full matched sample (C01 benchmark)",
      reporting_role = "Primary H1 benchmark (reproduction check)",
      data = d_end
    ),
    list(
      spec_id = "C33",
      outcome = "wealth_centile_rural_weighted",
      outcome_label = "Rural wealth centile — complete residence history (!is.na(hh_no_post2008))",
      outcome_tier = "Nonregistered descriptive sensitivity (coverage benchmark)",
      outcome_units = "wealth centile 0-100",
      unit_level = "household",
      analysis = "H1 Endpoint DID (2008-2021) — Complete residence-history benchmark",
      reporting_role = "Nonregistered descriptive sensitivity (survey coverage)",
      data = d_end |> filter(!is.na(hh_no_post2008))
    ),
    list(
      spec_id = "C34",
      outcome = "wealth_centile_rural_weighted",
      outcome_label = "Rural wealth centile — no recorded post-2008 arrivals (hh_no_post2008 == TRUE)",
      outcome_tier = "Nonregistered descriptive sensitivity (long-term resident restriction)",
      outcome_units = "wealth centile 0-100",
      unit_level = "household",
      analysis = "H1 Endpoint DID (2008-2021) — No post-2008 arrivals (hh_no_post2008)",
      reporting_role = "Nonregistered descriptive sensitivity (NOT causal stayer effect)",
      data = d_end |> filter(!is.na(hh_no_post2008), hh_no_post2008 == TRUE)
    )
  )

  out_models <- list()
  out_rows <- list()
  out_coefs <- list()
  for (sp in specs) {
    sr <- tibble(
      spec_id = sp$spec_id,
      outcome = sp$outcome,
      outcome_label = sp$outcome_label,
      outcome_tier = sp$outcome_tier,
      outcome_units = sp$outcome_units,
      unit_level = sp$unit_level
    )
    fit <- fit_c5b2_2x2(
      df = sp$data,
      spec_row = sr,
      controls = MIGRATION_CTRL_HH,
      weight_col = "w_all",
      weight_scheme = "original household (w_all = w_svy x w_match)",
      pre_year = 2008L,
      post_year = 2021L,
      analysis_label = sp$analysis,
      reporting_role = sp$reporting_role
    )
    out_models[[sp$spec_id]] <- fit$model
    out_rows[[length(out_rows) + 1L]] <- fit$summary_row
    out_coefs[[length(out_coefs) + 1L]] <- fit$full_coefs
  }

  res <- bind_rows(out_rows)

  # Strict reproduction guard against C01 (output/main_results/h1_wealth_primary_estimates.csv)
  if (file.exists("output/main_results/h1_wealth_primary_estimates.csv")) {
    c01_ref <- readr::read_csv("output/main_results/h1_wealth_primary_estimates.csv", show_col_types = FALSE) |>
      filter(spec_id == "C01", term == "treat_post")
    c01_new <- res |> filter(spec_id == "C01_recheck")
    stopifnot(
      nrow(c01_ref) == 1L,
      abs(c01_new$estimate - c01_ref$estimate) < 1e-10,
      abs(c01_new$std.error - c01_ref$std.error) < 1e-10,
      abs(c01_new$p.value - c01_ref$p.value) < 1e-10,
      c01_new$n_obs == c01_ref$n_obs,
      c01_new$n_clusters == c01_ref$n_clusters
    )
  }

  list(
    results = res,
    full_coefs = bind_rows(out_coefs),
    models = out_models
  )
}

# Compute C5b-2 multiple hypothesis testing adjustments (dated author decision 2026-12-05)
#   - exploratory_migration_endpoint_BH (m = 7, method = "BH")
#   - exploratory_migration_staggered_BH (m = 7, method = "BH")
#   - exploratory_migration_placebo_Holm (m = 7, method = "holm")
# Independently verifies R's p.adjust() formulas to < 1e-15.
compute_c5b2_mht <- function(ind_results, hh_results, h1_sens_results = NULL) {
  mig_all <- bind_rows(ind_results, hh_results)
  expected_ids <- paste0("C", 26:32)

  stopifnot(
    nrow(mig_all) == 21L,
    identical(sort(unique(mig_all$spec_id)), expected_ids),
    all(mig_all$estimable),
    all(is.finite(mig_all$p.value))
  )

  fam <- mig_all |>
    mutate(
      mht_family = case_when(
        analysis == "Endpoint DID (2008-2021)" ~ "exploratory_migration_endpoint_BH",
        analysis == "Staggered static BJS"     ~ "exploratory_migration_staggered_BH",
        analysis == "Placebo DID (1997-2008)"  ~ "exploratory_migration_placebo_Holm",
        TRUE                                   ~ NA_character_
      ),
      mht_method = case_when(
        mht_family == "exploratory_migration_endpoint_BH"  ~ "BH",
        mht_family == "exploratory_migration_staggered_BH" ~ "BH",
        mht_family == "exploratory_migration_placebo_Holm" ~ "holm",
        TRUE                                               ~ NA_character_
      )
    )

  stopifnot(all(!is.na(fam$mht_family)))

  fam <- fam |>
    group_by(mht_family) |>
    mutate(
      family_size = n(),
      p_adjusted = p.adjust(p.value, method = first(mht_method))
    ) |>
    ungroup()

  stopifnot(all(fam$family_size == 7L))

  # Independent mathematical verification of BH and Holm adjustments
  for (ff in unique(fam$mht_family)) {
    idx <- which(fam$mht_family == ff)
    p <- fam$p.value[idx]
    m <- length(p)
    o <- order(p)
    meth <- fam$mht_method[idx[1]]
    if (meth == "BH") {
      q_manual <- pmin(1, rev(cummin(rev(p[o] * m / seq_len(m)))))
    } else if (meth == "holm") {
      q_manual <- pmin(1, cummax(p[o] * (m - seq_len(m) + 1L)))
    } else {
      stop("Unexpected MHT method: ", meth)
    }
    stopifnot(max(abs(q_manual - fam$p_adjusted[idx][o])) < 1e-15)
  }

  # Explicit family membership ledger (keeps H1 sensitivities separate)
  membership <- fam |>
    select(
      spec_id, outcome, outcome_label, outcome_tier, analysis, term,
      mht_family, mht_method, family_size, p.value, p_adjusted,
      reporting_role
    ) |>
    mutate(in_registered_H2_H3_family = FALSE)

  if (!is.null(h1_sens_results)) {
    h1_rows <- h1_sens_results |>
      filter(spec_id %in% c("C33", "C34")) |>
      transmute(
        spec_id, outcome, outcome_label, outcome_tier, analysis, term,
        mht_family = "excluded: H1_stayer_sensitivity",
        mht_method = "none",
        family_size = NA_integer_,
        p.value,
        p_adjusted = NA_real_,
        reporting_role,
        in_registered_H2_H3_family = FALSE
      )
    membership <- bind_rows(membership, h1_rows)
  }

  list(families = fam, membership = membership)
}
