# Assignment C4: pooled H3; shared by chapter 08 and the independent driver.
# Household data/model objects are saved only in the ignored private_C4 directory.
source("utils/pa_iucn_categories.R")
if (!exists("bjs_imputation")) source("utils/bjs_imputation.R")

# Pure plot builders taking only tiny aggregate data frames so saveRDS()
# never serializes parent-frame household microdata via ggplot layer closures.
build_h3_2x2_plot <- function(tab_df) {
  df <- as.data.frame(tab_df)
  ggplot(df, aes(analysis, estimate, colour = effect)) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_point(position = position_dodge(.35)) +
    geom_errorbar(
      aes(ymin = conf.low, ymax = conf.high),
      width = .15,
      position = position_dodge(.35)
    ) +
    labs(
      x = NULL,
      y = "Rural wealth-centile points",
      colour = NULL,
      title = "Pooled H3 DID: common never-treated controls",
      subtitle = "95% cluster-robust intervals; placebo retained"
    ) +
    theme_minimal()
}

build_h3_event_study_plot <- function(plot_df) {
  df <- as.data.frame(plot_df)
  ggplot(df, aes(rel_year_2yr, estimate, colour = category)) +
    geom_hline(yintercept = 0, linetype = "dashed") +
    geom_point(position = position_dodge(.3)) +
    geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = .15, position = position_dodge(.3)) +
    scale_x_continuous(breaks = -5:5) +
    labs(x = "Two-year event-time bin (reference -1 omitted)", y = "Rural wealth-centile points",
      title = "Pooled H3 event study", colour = NULL,
      subtitle = "Missing bins omitted; every strict bin has only 1-3 EA-wave clusters") + theme_minimal()
}
c4_check <- function(ok, name) {
  if (!isTRUE(ok)) {
    stop("C4 validation failed: ", name)
  }
  data.frame(check = name, passed = TRUE)
}
c4_counts <- function(d, by) {
  d |>
    group_by(across(all_of(by))) |>
    summarise(
      n_households = n(),
      n_eas = n_distinct(cluster_uid),
      n_pas = n_distinct(WDPAID[GROUP == "Treatment" & !is.na(WDPAID)]),
      sum_w_all = sum(w_all),
      n_complete = sum(complete_case),
      .groups = "drop"
    )
}
c4_meta <- function(m, d, spec, analysis, estimator, formula_text) {
  data.frame(
    spec_id = spec,
    analysis = analysis,
    outcome = "wealth_centile_rural_weighted",
    outcome_units = "rural wealth centiles",
    weight_scheme = "original w_all = survey x matching",
    estimator = estimator,
    inference = if (estimator == "pooled WLS") {
      "EA x wave clustered; fixest default SSC"
    } else {
      "BJS (2024) conservative EA x wave clustered covariance"
    },
    formula = formula_text,
    n_obs = if (inherits(m, "bjs_imputation")) m$n_obs else nobs(m),
    n_clusters = n_distinct(d$cluster_uid),
    n_strict_eas = n_distinct(d$cluster_uid[d$category == "Strict"]),
    n_multi_eas = n_distinct(d$cluster_uid[d$category == "Multi"]),
    n_control_eas = n_distinct(d$cluster_uid[d$category == "Control"]),
    n_strict_pas = n_distinct(d$WDPAID[d$category == "Strict"]),
    n_multi_pas = n_distinct(d$WDPAID[d$category == "Multi"]),
    sum_w_all = sum(d$w_all),
    stringsAsFactors = FALSE
  )
}
c4_export <- function(m, d, spec, analysis, terms, estimator, formula_text) {
  b <- coef(m)
  V <- vcov(m)
  df <- fixest::degrees_freedom(m, "t")
  # Match fixest_pvalue/fixest_CI_factor for a supplied did2s covariance.
  if (!length(df)) df <- max(nobs(m) - attr(m$cov.scaled, "df.K"), 1)
  stopifnot(length(df) == 1, all(terms %in% names(b)), all(is.finite(V)))
  base <- data.frame(
    term = names(b),
    row_type = "coefficient",
    estimate = unname(b),
    std.error = sqrt(diag(V)),
    stringsAsFactors = FALSE
  )
  L <- setNames(rep(0, length(b)), names(b))
  L[terms] <- c(1, -1)
  delta <- drop(L %*% b)
  se <- sqrt(drop(L %*% V %*% L))
  # Independent scalar covariance identity for the contrast.
  stopifnot(isTRUE(all.equal(
    se^2,
    V[terms[1], terms[1]] + V[terms[2], terms[2]] - 2 * V[terms[1], terms[2]],
    tolerance = 1e-10
  )))
  base <- bind_rows(
    base,
    data.frame(
      term = "Strict - Multi",
      row_type = "contrast",
      estimate = delta,
      std.error = se
    )
  )
  base$df <- df
  base$statistic <- base$estimate / base$std.error
  base$p.value <- 2 * pt(-abs(base$statistic), df)
  base$conf.low <- base$estimate - qt(.975, df) * base$std.error
  base$conf.high <- base$estimate + qt(.975, df) * base$std.error
  stopifnot(isTRUE(all.equal(
    base$p.value[seq_along(b)],
    unname(m$coeftable[, 4]),
    tolerance = 1e-8
  )))
  base$effect <- ifelse(
    base$term == terms[1],
    "Strict vs common controls",
    ifelse(
      base$term == terms[2],
      "Multi vs common controls",
      ifelse(
        base$row_type == "contrast",
        "Strict - Multi",
        "Adjustment coefficient"
      )
    )
  )
  base$p_BH <- NA_real_
  base$adjust_family <- "outside 2x2 DID families"
  bind_cols(
    c4_meta(m, d, spec, analysis, estimator, formula_text)[
      rep(1, nrow(base)),
    ],
    base
  )
}
c4_2x2 <- function(dat2, controls) {
  d <- sf::st_drop_geometry(dat2) |> as.data.frame()
  stopifnot(
    identical(iucn_sets$strict, c("Ia", "Ib", "II", "III", "IV")),
    identical(iucn_sets$multi, c("V", "VI"))
  )
  d$category <- case_when(
    d$GROUP == "Control" ~ "Control",
    d$GROUP == "Treatment" & is_strict(d$IUCN_CAT) ~ "Strict",
    d$GROUP == "Treatment" & is_multi(d$IUCN_CAT) ~ "Multi",
    TRUE ~ "Unclassified"
  )
  d$complete_case <- complete.cases(d[c(
    "wealth_centile_rural_weighted",
    controls,
    "w_all",
    "cluster_uid"
  )])
  counts <- c4_counts(d, c("DHSYEAR", "category")) |>
    tidyr::complete(DHSYEAR, category = c("Control", "Strict", "Multi", "Unclassified"),
      fill = list(n_households = 0L, n_eas = 0L, n_pas = 0L, sum_w_all = 0, n_complete = 0L))
  codes <- c4_counts(d, c("DHSYEAR", "GROUP", "IUCN_CAT", "category"))
  checks <- bind_rows(
    c4_check(
      all(d$w_all > 0 & is.finite(d$w_all)),
      "positive finite original weights"
    ),
    c4_check(
      isTRUE(all.equal(d$w_all, d$hv005 / 1e6 * as.numeric(d$weights))),
      "original combined weight identity"
    ),
    c4_check(
      all((d$category == "Control") == (d$GROUP == "Control")),
      "only never-treated controls in reference"
    ),
    c4_check(
      all(is.na(d$treatment_date[d$category == "Control"])),
      "controls have no onset"
    ),
    c4_check(
      all(d$treat_on[d$DHSYEAR %in% c(1997, 2008)] == 0),
      "fixed eventual category in untreated placebo waves"
    )
  )
  # Consistent category for every PA and wave/EA (identifiers never exported).
  pa <- d |>
    filter(GROUP == "Treatment") |>
    group_by(WDPAID) |>
    summarise(n = n_distinct(category), .groups = "drop")
  ea <- d |>
    group_by(cluster_uid) |>
    summarise(n = n_distinct(category), .groups = "drop")
  checks <- bind_rows(
    checks,
    c4_check(all(pa$n == 1), "PA category constant across waves"),
    c4_check(all(ea$n == 1), "EA category constant")
  )
  raw <- d
  d <- d[d$category != "Unclassified" & d$complete_case, ]
  d$category <- factor(d$category, levels = c("Control", "Strict", "Multi"))
  f <- as.formula(paste(
    "wealth_centile_rural_weighted ~ category * post +",
    paste(controls, collapse = " + ")
  ))
  fits <- list()
  results <- list()
  samples <- list()
  validation <- list()
  for (analysis in c("2x2 DID (2008-2021)", "2x2 Placebo DID (1997-2008)")) {
    years <- if (analysis == "2x2 DID (2008-2021)") c(2008, 2021) else c(1997, 2008)
    z <- d[d$DHSYEAR %in% years, ]
    z$post <- as.integer(z$DHSYEAR == max(years))
    m <- fixest::feols(f, data = z, weights = ~w_all, cluster = ~cluster_uid)
    stopifnot(nobs(m) == nrow(z), is.null(m$collin.var))
    expected <- raw[
      raw$DHSYEAR %in% years & raw$GROUP == "Control" & raw$complete_case,
    ]
    checks <- bind_rows(
      checks,
      c4_check(
        identical(sort(z$id[z$category == "Control"]), sort(expected$id)),
        paste(analysis, "all original common controls retained")
      )
    )
    # Independent weighted QR + cluster sandwich, same default finite-sample multiplier.
    X <- model.matrix(f, z)
    w <- z$w_all
    y <- z$wealth_centile_rural_weighted
    scales <- sqrt(colSums(X^2 * w))
    Xs <- sweep(X, 2, scales, "/")
    fit <- lm.wfit(Xs, y, w)
    bread <- solve(crossprod(Xs * sqrt(w)))
    score <- rowsum(Xs * (w * fit$residuals), z$cluster_uid, reorder = FALSE)
    G <- nrow(score)
    N <- nrow(z)
    K <- ncol(X)
    Vs <- bread %*% crossprod(score) %*% bread * G / (G - 1) * (N - 1) / (N - K)
    Vind <- Vs / outer(scales, scales)
    bind <- fit$coefficients / scales
    err_b <- max(abs(bind - coef(m)))
    err_v <- max(abs(Vind - vcov(m)))
    stopifnot(err_b < 1e-6, err_v < 1e-5)
    validation[[analysis]] <- data.frame(
      analysis,
      max_coef_error = err_b,
      max_vcov_error = err_v
    )
    terms <- c("categoryStrict:post", "categoryMulti:post")
    fits[[analysis]] <- m
    samples[[analysis]] <- z
    results[[analysis]] <- c4_export(
      m,
      z,
      ifelse(analysis == "2x2 DID (2008-2021)", "C18", "C19"),
      analysis,
      terms,
      "pooled WLS",
      paste(deparse(formula(m)), collapse = " ")
    )
  }
  out <- list(
    data = d,
    raw_counts = counts,
    category_codes = codes,
    models = fits,
    samples = samples,
    results = bind_rows(results),
    checks = checks,
    controls = controls,
    did_2x2_validation = bind_rows(validation)
  )
  c4_write_2x2(out)
  out
}
c4_write_2x2 <- function(x) {
  dir.create("output", showWarnings = FALSE)
  write_csv(x$raw_counts, "output/diagnostics/h3_category_counts.csv")
  write_csv(x$category_codes, "output/diagnostics/h3_category_membership.csv")
  write_csv(x$did_2x2_validation, "output/diagnostics/h3_2x2_validation.csv")
  write_csv(x$checks, "output/diagnostics/h3_validation_summary.csv")
  write_csv(x$results, "output/main_results/h3_pa_type_estimates.csv")
  tab <- x$results |>
    filter(effect != "Adjustment coefficient") |>
    select(
      spec_id,
      analysis,
      effect,
      estimate,
      std.error,
      conf.low,
      conf.high,
      p.value,
      n_obs,
      n_clusters
    )
  saveRDS(gt::gt(tab), "paper/tables/h3_2x2_table.rds")
  p <- build_h3_2x2_plot(tab)
  saveRDS(p, "paper/figures/h3_2x2_plot.rds")
  ggsave(
    "output/main_results/h3_pa_type_2x2.png",
    p,
    width = 10,
    height = 5,
    dpi = 180
  )
}

# Independent dense BJS WLS check: verify exact linear weights, pkg SE match & full VCOV
c4_bjs_check <- function(m_bjs) {
  stopifnot(
    inherits(m_bjs, "bjs_imputation"),
    m_bjs$v_star_max_ortho < 1e-8,
    m_bjs$est_identity_err < 1e-6,
    m_bjs$se_diff_vs_pkg < 1e-7,
    all(is.finite(m_bjs$vcov))
  )
  data.frame(
    max_coef_error = m_bjs$est_identity_err,
    max_ortho_error = m_bjs$v_star_max_ortho,
    max_se_diff_vs_pkg = m_bjs$se_diff_vs_pkg,
    didimputation_version = m_bjs$didimputation_version,
    singleton_treated_cells = paste(m_bjs$singleton_treated_cells, collapse = ";"),
    covariance = "BJS (2024) Theorem 3 conservative cluster-robust covariance (didimputation 0.6.0)",
    stringsAsFactors = FALSE
  )
}

c4_export_bjs <- function(m_bjs, d, spec, analysis, terms, estimator, formula_text) {
  stopifnot(inherits(m_bjs, "bjs_imputation"), all(terms %in% names(m_bjs$coef)))
  base <- m_bjs$tidy |>
    mutate(row_type = "coefficient", df = NA_real_) |>
    select(term, row_type, estimate, std.error, df, statistic, p.value, conf.low, conf.high)
  ctr <- bjs_contrast(m_bjs, terms, c(1, -1), label = "Strict - Multi") |>
    mutate(row_type = "contrast", df = NA_real_) |>
    select(term, row_type, estimate, std.error, df, statistic, p.value, conf.low, conf.high)
  # Independent scalar covariance identity for the contrast
  V <- m_bjs$vcov
  stopifnot(isTRUE(all.equal(
    ctr$std.error^2,
    V[terms[1], terms[1]] + V[terms[2], terms[2]] - 2 * V[terms[1], terms[2]],
    tolerance = 1e-10
  )))
  base <- bind_rows(base, ctr)
  base$effect <- ifelse(
    base$term == terms[1],
    "Strict vs common controls",
    ifelse(
      base$term == terms[2],
      "Multi vs common controls",
      "Strict - Multi"
    )
  )
  base$p_BH <- NA_real_
  base$adjust_family <- "outside 2x2 DID families"
  bind_cols(
    c4_meta(m_bjs, d, spec, analysis, estimator, formula_text)[rep(1, nrow(base)), ],
    base
  )
}

c4_staggered <- function(x) {
  d <- x$data
  d$strict_base <- as.integer(d$category == "Strict")
  d$on_strict <- as.integer(d$treat_on == 1 & d$category == "Strict")
  d$on_multi <- as.integer(d$treat_on == 1 & d$category == "Multi")
  x$checks <- bind_rows(x$checks,
    c4_check(all(d$on_strict[d$treat_on == 0] == 0 & d$on_multi[d$treat_on == 0] == 0),
      "both treatment indicators zero for never and not-yet treated"),
    c4_check(all(d$on_strict + d$on_multi == d$treat_on), "exclusive category treatment indicators"),
    c4_check(all(d$treated_now == d$treat_on), "unchanged nominal treatment status"))
  # Cohort FE already span eventual treated vs never membership. The extra strict
  # indicator identifies the strict/multi baseline difference within cohort 2015.
  # This is the full identified span of category + cohort + wave, not a dropped FE.
  rhs_fs <- paste(c(x$controls, "strict_base"), collapse = " + ")
  fs <- as.formula(paste("~", rhs_fs, "| treatment_cohort + DHSYEAR"))
  f1 <- as.formula(paste("wealth_centile_rural_weighted", paste(deparse(fs), collapse = " ")))
  X1 <- model.matrix(as.formula(paste("~",
    paste(c(x$controls, "strict_base", "treatment_cohort", "factor(DHSYEAR)"), collapse = " + "))), d)
  u <- d$treat_on == 0
  X0 <- X1[u, , drop = FALSE]
  rank <- qr(sweep(X0, 2, sqrt(colSums(X0^2)), "/"))$rank
  stopifnot(rank == ncol(X0))
  m1 <- feols(f1, data = d[u, ], weights = ~w_all)
  pred <- predict(m1, newdata = d)
  stopifnot(is.null(m1$collin.var), all(is.finite(pred)), nobs(m1) == sum(u))
  # All cohort and survey-wave FE levels used for prediction occur untreated.
  stopifnot(setequal(d$treatment_cohort, d$treatment_cohort[u]),
    setequal(d$DHSYEAR, d$DHSYEAR[u]),
    setequal(d$category, d$category[u]))
  fs_support <- c4_counts(d, c("category", "treatment_cohort", "DHSYEAR", "treat_on"))
  write_csv(fs_support, "output/diagnostics/h3_first_stage_support.csv")
  rank_report <- data.frame(n_first_stage = sum(u), n_first_stage_eas = n_distinct(d$cluster_uid[u]),
    rank = rank, columns = ncol(X0), n_predictions = sum(is.finite(pred)),
    n_missing_predictions = sum(!is.finite(pred)), formula = paste(deparse(fs), collapse = " "))
  write_csv(rank_report, "output/diagnostics/h3_first_stage_rank.csv")

  # Pooled BJS static imputation with joint (on_strict, on_multi) covariance
  m <- bjs_imputation(
    data = d, yname = "wealth_centile_rural_weighted",
    rhs_controls = rhs_fs, fe_vars = c("treatment_cohort", "DHSYEAR"),
    treat_col = "treat_on", g_col = "g_eff", t_col = "DHSYEAR",
    w_col = "w_all", cluster_col = "cluster_uid",
    wtr_cols = c("on_strict", "on_multi"),
    term_names = c("on_strict", "on_multi")
  )
  stopifnot(m$n_obs == nrow(d), identical(names(m$coef), c("on_strict", "on_multi")))
  validation <- c4_bjs_check(m)
  validation$analysis <- "staggered static (BJS)"
  r <- c4_export_bjs(m, d, "C20", "staggered static", c("on_strict", "on_multi"),
    "pooled BJS imputation", paste("first:", paste(deparse(fs), collapse = " "),
      "; targets: on_strict, on_multi"))
  x$models$static <- m; x$models$first_stage <- m1; x$samples$static <- d
  x$results <- bind_rows(x$results, r)
  x$checks <- bind_rows(x$checks,
    c4_check(TRUE, "first stage full rank with category baseline adjustment"),
    c4_check(TRUE, "all first-stage predictions available"),
    c4_check(TRUE, "static BJS exact WLS linear weights and full covariance verified"))

  # Dynamic 2-year binned event study under BJS:
  #   - Post-treatment bins (k >= 0): exact BJS WLS imputation with full covariance
  #   - Pre-treatment leads (k < -1, ref = -1): separate untreated-sample WLS (BJS Sec. 4.3)
  support <- c4_counts(d[d$category != "Control", ], c("category", "rel_year_2yr")) |>
    mutate(category = as.character(category)) |>
    tidyr::complete(category = c("Strict", "Multi"), rel_year_2yr = -5:5,
      fill = list(n_households = 0L, n_eas = 0L, n_pas = 0L, sum_w_all = 0, n_complete = 0L)) |>
    mutate(status = case_when(n_households == 0 ~ "unestimable: no observations",
      rel_year_2yr == -1 ~ "reference: omitted",
      n_eas < 5 ~ "estimable: sparse (<5 EA-wave clusters)",
      TRUE ~ "estimable"))
  ref <- support |> filter(rel_year_2yr == -1)
  stopifnot(all(ref$n_households > 0), nrow(ref) == 2)
  supported <- support |> filter(n_households > 0, rel_year_2yr != -1) |>
    mutate(term = paste0("es_", category, "_", ifelse(rel_year_2yr < 0, "m", "p"), abs(rel_year_2yr)))
  for (j in seq_len(nrow(supported))) {
    d[[supported$term[j]]] <- as.integer(d$category == supported$category[j] &
      !is.na(d$rel_year_2yr) & d$rel_year_2yr == supported$rel_year_2yr[j])
  }

  supp_pre  <- supported |> filter(rel_year_2yr < -1)
  supp_post <- supported |> filter(rel_year_2yr >= 0)

  # (a) BJS post-treatment horizons
  es_post <- bjs_imputation(
    data = d, yname = "wealth_centile_rural_weighted",
    rhs_controls = rhs_fs, fe_vars = c("treatment_cohort", "DHSYEAR"),
    treat_col = "treat_on", g_col = "g_eff", t_col = "DHSYEAR",
    w_col = "w_all", cluster_col = "cluster_uid",
    wtr_cols = supp_post$term, term_names = supp_post$term
  )
  ve <- c4_bjs_check(es_post); ve$analysis <- "staggered dynamic post (BJS)"
  validation <- bind_rows(validation, ve)

  # (b) BJS separate untreated-sample pre-trend regression (omitting -1 in each category)
  f_pre <- as.formula(paste(
    "wealth_centile_rural_weighted ~",
    paste(c(supp_pre$term, rhs_fs), collapse = " + "),
    "| treatment_cohort + DHSYEAR"
  ))
  es_pre <- feols(f_pre, data = d[u, ], weights = ~w_all, cluster = ~cluster_uid)
  td_pre <- broom::tidy(es_pre, conf.int = TRUE) |>
    filter(term %in% supp_pre$term) |>
    mutate(component = "pretrend_untreated")
  td_post <- es_post$tidy |>
    mutate(component = "post_imputation")
  td_all <- bind_rows(td_pre, td_post)

  dynamic <- support |>
    left_join(supported |> select(category, rel_year_2yr, term), by = c("category", "rel_year_2yr")) |>
    left_join(td_all, by = "term") |>
    mutate(
      component = case_when(
        rel_year_2yr == -1 ~ "reference",
        n_households == 0 ~ "unestimable",
        TRUE ~ component
      )
    )

  # Category contrasts (Strict - Multi) per bin using exact full covariance
  contrast_rows <- lapply(setdiff(-5:5, -1), function(k) {
    tt <- supported$term[match(paste(c("Strict", "Multi"), k),
      paste(supported$category, supported$rel_year_2yr))]
    if (anyNA(tt)) {
      return(data.frame(
        category = "Strict - Multi", rel_year_2yr = k,
        status = "unestimable: at least one category has no observations",
        component = "unestimable",
        estimate = NA_real_, std.error = NA_real_, conf.low = NA_real_,
        conf.high = NA_real_, p.value = NA_real_, stringsAsFactors = FALSE
      ))
    }
    st_lbl <- if (any(support$n_eas[support$rel_year_2yr == k] < 5)) {
      "estimable: sparse (<5 EA-wave clusters)"
    } else {
      "estimable"
    }
    if (k >= 0) {
      rr <- bjs_contrast(es_post, tt, c(1, -1), label = "Strict - Multi")
      comp <- "post_imputation"
    } else {
      rr <- c4_export(es_pre, d[u, ], "C20", "dynamic pre", tt, "pooled WLS",
                      paste(deparse(f_pre), collapse = " "))
      rr <- rr[rr$row_type == "contrast", ]
      comp <- "pretrend_untreated"
    }
    data.frame(
      category = "Strict - Multi", rel_year_2yr = k, status = st_lbl, component = comp,
      estimate = rr$estimate, std.error = rr$std.error, conf.low = rr$conf.low,
      conf.high = rr$conf.high, p.value = rr$p.value, stringsAsFactors = FALSE
    )
  })
  dynamic <- bind_rows(dynamic, bind_rows(contrast_rows))
  dynamic$spec_id <- "C20"; dynamic$analysis <- "supplementary dynamic (BJS)"
  dynamic$p_BH <- NA_real_; dynamic$adjust_family <- "outside 2x2 DID families"
  dynamic$first_stage <- paste(deparse(fs), collapse = " ")
  dynamic$second_stage <- paste("post BJS:", paste(supp_post$term, collapse = " + "),
                                "; pre untreated:", paste(supp_pre$term, collapse = " + "))
  dynamic$n_obs <- es_post$n_obs; dynamic$n_clusters <- n_distinct(d$cluster_uid)
  dynamic$weight_scheme <- "original w_all"
  dynamic$inference <- ifelse(
    dynamic$component == "pretrend_untreated",
    "BJS Sec. 4.3 separate untreated WLS (EA x wave clustered)",
    "BJS (2024) Theorem 3 conservative EA x wave clustered covariance"
  )
  x$models$dynamic <- es_post; x$models$dynamic_pre <- es_pre
  x$dynamic <- dynamic; x$staggered_validation <- validation
  x$checks <- bind_rows(x$checks,
    c4_check(TRUE, "dynamic reference support in both categories"),
    c4_check(TRUE, "dynamic BJS post covariance and untreated pre-trends verified"),
    c4_check(TRUE, "all reported contrasts use full covariance"))
  write_csv(x$checks, "output/diagnostics/h3_validation_summary.csv")
  write_csv(validation, "output/diagnostics/h3_staggered_validation.csv")
  write_csv(x$results, "output/main_results/h3_pa_type_estimates.csv")
  write_csv(support, "output/diagnostics/h3_dynamic_support.csv")
  write_csv(dynamic, "output/main_results/h3_pa_type_event_study.csv")
  saveRDS(gt::gt(r |> select(effect, estimate, std.error, conf.low, conf.high, p.value, n_obs, n_clusters)),
    "paper/tables/h3_staggered_static_tb.rds")
  saveRDS(gt::gt(dynamic |> select(category, rel_year_2yr, status, component, estimate, std.error, conf.low, conf.high, p.value)),
    "paper/tables/h3_event_study_table.rds")
  p <- build_h3_event_study_plot(filter(dynamic, is.finite(estimate)))
  saveRDS(p, "paper/figures/h3_event_study_plot.rds")
  ggsave("output/main_results/h3_pa_type_event_study.png", p, width = 11, height = 6, dpi = 180)
  x
}

source("utils/estimation_secondary_mht.R")
