# =====================================================================
# Sensibilité de la datation du traitement : arrêté collectif de 2008
# (arrêté interministériel n° 18633/2008 du 17/10/2008 — variante V3a)
#
# Logique réutilisable partagée par le chapitre 10
# (10-sensitivity-checks.qmd, section « Sensibilité à la datation du
# traitement : arrêté collectif de 2008 »).
#
# Définition retenue (V3a) :
#   - Les 39 AP dotées d'un acte de protection temporaire en 2008 (34 AP
#     rattachées par proxy SAPM à l'arrêté collectif 18633/2008 du
#     17/10/2008 + 5 arrêtés site-spécifiques du 02/12/2008) sont
#     considérées comme entrant en traitement AVANT l'ensemble de
#     l'enquête DHS 2008 (cohorte effective 2008 ; DHS 1997 constitue
#     l'unique vague pré-traitement pour cette cohorte).
#   - Les 13 AP créées après 2008 conservent leur date de signature
#     vérifiée et la convention du 1er juin du reste de l'étude.
#   - Invariance d'échantillon : l'appartenance GROUP (Treatment /
#     Control / Excluded) est strictement identique entre la
#     classification principale et la classification blanket sur les
#     3 175 grappes × 7 vagues (0 divergence). Aucun ré-appariement n'est
#     nécessaire ; les fichiers appariés de production sont réutilisés
#     en lecture seule.
# =====================================================================

pa_c2008_waves <- c(1997L, 2008L, 2011L, 2013L, 2016L, 2018L, 2021L)

pa_c2008_controls_pap <- c(
  "spei_wc_n_1",
  "hv219",
  "hv220",
  "treecover_area_2000",
  "slope_2000",
  "elevation_2000",
  "population_count_2000",
  "traveltime_2000_2000"
)

pa_c2008_es_levels <- c(
  "-5", "-4", "-3", "-2", "-1", "0", "1", "2", "3", "4", "5", "never"
)

pa_c2008_bin_label <- function(k) {
  dplyr::case_when(
    is.na(k) ~ NA_character_,
    as.character(k) == "-5" ~ "min to -9",
    as.character(k) == "-4" ~ "-8 to -7",
    as.character(k) == "-3" ~ "-6 to -5",
    as.character(k) == "-2" ~ "-4 to -3",
    as.character(k) == "-1" ~ "-2 to -1",
    as.character(k) == "0"  ~ "0 to 1",
    as.character(k) == "1"  ~ "2 to 3",
    as.character(k) == "2"  ~ "4 to 5",
    as.character(k) == "3"  ~ "6 to 7",
    as.character(k) == "4"  ~ "8 to 9",
    as.character(k) == "5"  ~ "10 to max",
    TRUE ~ as.character(k)
  )
}

pa_c2008_cohort_jun1 <- function(d) {
  ty <- as.integer(format(d, "%Y"))
  ty_safe <- ifelse(is.na(ty), 2000L, ty)
  ifelse(
    is.na(d),
    NA_integer_,
    ty + as.integer(d > as.Date(sprintf("%d-06-01", ty_safe)))
  )
}

pa_c2008_verify_invariance <- function() {
  c_main <- readr::read_csv(
    "data/derived/cluster_treatment_classification_staggered.csv",
    show_col_types = FALSE
  )
  c_blnk <- readr::read_csv(
    "data/derived/cluster_treatment_classification_staggered_blanket_robustness.csv",
    show_col_types = FALSE
  )
  j <- dplyr::full_join(
    c_main, c_blnk,
    by = c("DHSYEAR", "DHSCLUST"),
    suffix = c("_main", "_blnk")
  )
  n_group_diff <- sum(
    j$GROUP_main != j$GROUP_blnk | is.na(j$GROUP_main) != is.na(j$GROUP_blnk)
  )
  stopifnot(
    "pa_c2008 : divergence GROUP entre classification principale et blanket" =
      n_group_diff == 0L
  )
  tibble::tibble(
    n_clusters_checked = nrow(j),
    n_group_diffs = as.integer(n_group_diff),
    n_wdpa_tie_shifts = as.integer(sum(
      j$GROUP_main == "Treatment" & j$WDPAID_main != j$WDPAID_blnk,
      na.rm = TRUE
    ))
  )
}

pa_c2008_build_dat2 <- function() {
  if (!exists("load_matched_weights")) {
    source("utils/weights_load_matched.R")
  }
  pa_c2008_verify_invariance()

  c_blnk <- readr::read_csv(
    "data/derived/cluster_treatment_classification_staggered_blanket_robustness.csv",
    show_col_types = FALSE
  ) |>
    dplyr::transmute(
      DHSYEAR = as.integer(DHSYEAR),
      hv001 = as.integer(DHSCLUST),
      WDPAID_blnk = as.integer(WDPAID),
      IUCN_CAT_blnk = IUCN_CAT
    )

  prov <- readr::read_csv(
    "data/derived/pa_treatment_dates_provenance.csv",
    show_col_types = FALSE
  ) |>
    dplyr::filter(WDPAID != 555697874L) |>
    dplyr::transmute(
      WDPAID = as.integer(WDPAID),
      Attribution_2008,
      date_blnk_sig = dplyr::if_else(
        Attribution_2008 == "oui (proxy)",
        as.Date("2008-10-17"),
        as.Date(`Date principale`)
      )
    )

  spei_rename <- function(yr) {
    stats::setNames(
      sprintf("spei_wc_%d", c(yr - 2L, yr - 1L, yr)),
      c("spei_wc_n_2", "spei_wc_n_1", "spei_wc_n")
    )
  }

  dat <- purrr::map_dfr(pa_c2008_waves, function(yr) {
    load_matched_weights(yr, radius = "10km", weighting = "original") |>
      sf::st_drop_geometry() |>
      dplyr::rename(!!!spei_rename(yr)) |>
      dplyr::mutate(
        hv219 = haven::zap_labels(hv219),
        hv220 = haven::zap_labels(hv220),
        hv001 = as.integer(hv001),
        hv002 = as.integer(hv002),
        DHSYEAR = as.integer(DHSYEAR)
      )
  }) |>
    dplyr::filter(GROUP %in% c("Treatment", "Control")) |>
    dplyr::left_join(c_blnk, by = c("DHSYEAR", "hv001")) |>
    dplyr::left_join(prov, by = c("WDPAID_blnk" = "WDPAID")) |>
    dplyr::mutate(
      hv219 = factor(hv219, levels = c(1, 2), labels = c("Homme", "Femme")),
      hv220 = as.numeric(hv220),
      treat = as.integer(GROUP == "Treatment"),
      w_svy = hv005 / 1e6,
      w_all = w_svy * as.numeric(weights),
      cluster_uid = interaction(DHSYEAR, hv001, drop = TRUE),
      # Règle V3a : toutes les AP dotées d'un arrêté en 2008 -> cohorte 2008
      # (antérieure à l'enquête DHS 2008) ; AP post-2008 -> date de signature + 1er juin
      g_eff = dplyr::case_when(
        treat == 0L ~ NA_integer_,
        date_blnk_sig <= as.Date("2008-12-31") ~ 2008L,
        TRUE ~ pa_c2008_cohort_jun1(date_blnk_sig)
      ),
      treat_on = as.integer(treat == 1L & DHSYEAR >= g_eff),
      treatment_cohort = factor(
        dplyr::if_else(treat == 1L, as.character(g_eff), "never")
      ),
      rel_year = dplyr::if_else(treat == 1L, as.numeric(DHSYEAR - g_eff), Inf),
      rel_year_clipped = dplyr::if_else(
        is.infinite(rel_year), NA_real_, pmax(pmin(rel_year, 10), -10)
      ),
      rel_year_2yr = dplyr::case_when(
        is.na(rel_year_clipped) ~ NA_integer_,
        rel_year_clipped <= -9 ~ -5L,
        rel_year_clipped <= -7 ~ -4L,
        rel_year_clipped <= -5 ~ -3L,
        rel_year_clipped <= -3 ~ -2L,
        rel_year_clipped <= -1 ~ -1L,
        rel_year_clipped <=  1 ~  0L,
        rel_year_clipped <=  3 ~  1L,
        rel_year_clipped <=  5 ~  2L,
        rel_year_clipped <=  7 ~  3L,
        rel_year_clipped <=  9 ~  4L,
        TRUE                   ~  5L
      ),
      rel_year_2yr2 = factor(
        dplyr::if_else(is.na(rel_year_2yr), "never", as.character(rel_year_2yr)),
        levels = pa_c2008_es_levels
      )
    )

  stopifnot(
    "pa_c2008 : clé ménage dupliquée" =
      anyDuplicated(dat[, c("DHSYEAR", "hv001", "hv002")]) == 0L,
    "pa_c2008 : cohorte manquante pour un traité" =
      all(!is.na(dat$g_eff[dat$treat == 1L])),
    "pa_c2008 : contrôle avec treat_on = 1" =
      all(dat$treat_on[dat$treat == 0L] == 0L)
  )
  dat
}

pa_c2008_run_estimations <- function(dat2 = NULL, export = TRUE) {
  if (!exists("bjs_imputation")) source("utils/bjs_imputation.R")
  if (is.null(dat2)) dat2 <- pa_c2008_build_dat2()
  fs_str <- paste(pa_c2008_controls_pap, collapse = " + ")

  # 1. Staggered static BJS (H1)
  m_static <- bjs_imputation(
    data = dat2,
    yname = "wealth_centile_rural_weighted",
    rhs_controls = fs_str,
    fe_vars = c("treatment_cohort", "DHSYEAR"),
    treat_col = "treat_on",
    g_col = "g_eff",
    t_col = "DHSYEAR",
    w_col = "w_all",
    cluster_col = "cluster_uid"
  )

  # 2. Staggered event study BJS (H1, 2-yr bins)
  m_es <- bjs_event_study_2yr(
    data = dat2,
    yname = "wealth_centile_rural_weighted",
    rhs_controls = fs_str,
    fe_vars = c("treatment_cohort", "DHSYEAR"),
    treat_col = "treat_on",
    g_col = "g_eff",
    t_col = "DHSYEAR",
    bin_col = "rel_year_2yr2",
    w_col = "w_all",
    cluster_col = "cluster_uid"
  )

  # 3. Clean pre->post 2x2 DID (DHS 1997 -> DHS 2021, since DHS 2008 is post-onset)
  d_97_21 <- dat2 |>
    dplyr::filter(DHSYEAR %in% c(1997L, 2021L)) |>
    dplyr::mutate(post = as.integer(DHSYEAR == 2021L), treat_post = treat * post)
  m_2x2_97_21 <- fixest::feols(
    stats::as.formula(paste("wealth_centile_rural_weighted ~ treat + post + treat_post +", fs_str)),
    data = d_97_21,
    weights = ~ w_all,
    cluster = ~ cluster_uid
  )

  n_cl_all <- dplyr::n_distinct(dat2$cluster_uid)
  n_cl_97_21 <- dplyr::n_distinct(d_97_21$cluster_uid)

  res_export <- dplyr::bind_rows(
    m_static$tidy |>
      dplyr::filter(term == "treat_on::1") |>
      dplyr::mutate(
        spec_id = "C14b",
        analysis = "Collective 2008 order (V3a) - staggered static BJS",
        row_type = "effect",
        estimator = "BJS (2024) WLS imputation (controls_pap)",
        inference = "BJS Theorem 3 conservative EA x wave clustered SE",
        n_obs = as.integer(m_static$n_obs),
        n_clusters = as.integer(m_static$n_clusters)
      ),
    broom::tidy(m_2x2_97_21, conf.int = TRUE) |>
      dplyr::filter(term == "treat_post") |>
      dplyr::mutate(
        spec_id = "C14b",
        analysis = "Collective 2008 order (V3a) - 2x2 DID (1997-2021)",
        row_type = "effect",
        estimator = "WLS feols 2x2 (controls_pap)",
        inference = "EA x survey-wave clusters (t-dist)",
        n_obs = as.integer(stats::nobs(m_2x2_97_21)),
        n_clusters = as.integer(n_cl_97_21)
      ),
    m_es$tidy |>
      dplyr::select(-dplyr::any_of("k")) |>
      dplyr::mutate(
        spec_id = "C14b",
        analysis = "Collective 2008 order (V3a) - staggered event study BJS (2-yr bins)",
        row_type = "effect_dynamic",
        estimator = dplyr::if_else(
          component == "pretrend_untreated",
          "BJS Sec. 4.3 separate untreated pre-trend WLS (controls_pap)",
          "BJS (2024) WLS imputation (controls_pap)"
        ),
        inference = dplyr::if_else(
          component == "pretrend_untreated",
          "EA x survey-wave clusters on untreated sample (t-dist)",
          "BJS Theorem 3 conservative EA x wave clustered SE"
        ),
        n_obs = as.integer(dplyr::if_else(component == "pretrend_untreated", m_es$n_obs_pre, m_es$n_obs)),
        n_clusters = as.integer(dplyr::if_else(component == "pretrend_untreated", m_es$n_clusters_pre, m_es$n_clusters))
      )
  ) |>
    dplyr::mutate(
      outcome = "wealth_centile_rural_weighted",
      outcome_units = "wealth centile 0-100",
      weight_scheme = "original (w_all = survey x matching)"
    ) |>
    dplyr::select(
      spec_id, analysis, row_type, term, estimate, std.error, statistic,
      p.value, conf.low, conf.high, outcome, outcome_units, weight_scheme,
      estimator, inference, n_obs, n_clusters
    )

  if (isTRUE(export)) {
    dir.create("output/sensitivity", recursive = TRUE, showWarnings = FALSE)
    readr::write_csv(res_export, "output/sensitivity/collective_2008_timing_h1.csv")
  }

  cohort_support <- dat2 |>
    dplyr::filter(treat == 1L) |>
    dplyr::group_by(cohort = g_eff) |>
    dplyr::summarise(
      n_pas = dplyr::n_distinct(WDPAID_blnk),
      n_waves_before = dplyr::n_distinct(DHSYEAR[treat_on == 0L]),
      n_waves_after = dplyr::n_distinct(DHSYEAR[treat_on == 1L]),
      n_hh_before = sum(treat_on == 0L),
      n_hh_after = sum(treat_on == 1L),
      n_cl_before = dplyr::n_distinct(cluster_uid[treat_on == 0L]),
      n_cl_after = dplyr::n_distinct(cluster_uid[treat_on == 1L]),
      .groups = "drop"
    )

  list(
    dat2 = dat2,
    m_static = m_static,
    m_es = m_es,
    m_2x2_97_21 = m_2x2_97_21,
    estimates = res_export,
    cohort_support = cohort_support
  )
}
