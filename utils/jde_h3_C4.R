# Assignment C4: pooled H3; shared by chapter 07 and the independent driver.
# Household data/model objects are saved only in the ignored private_C4 directory.
source("utils/iucn_sets.R")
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
      "did2s two-stage-adjusted EA x wave covariance"
    },
    formula = formula_text,
    n_obs = nobs(m),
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
  base$adjust_family <- "outside endpoint families"
  bind_cols(
    c4_meta(m, d, spec, analysis, estimator, formula_text)[
      rep(1, nrow(base)),
    ],
    base
  )
}
c4_endpoint <- function(dat2, controls) {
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
  for (analysis in c("endpoint", "placebo")) {
    years <- if (analysis == "endpoint") c(2008, 2021) else c(1997, 2008)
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
      ifelse(analysis == "endpoint", "C18", "C19"),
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
    endpoint_validation = bind_rows(validation)
  )
  c4_write_endpoint(out)
  out
}
c4_write_endpoint <- function(x) {
  dir.create("output", showWarnings = FALSE)
  write_csv(x$raw_counts, "output/h3_c4_category_counts.csv")
  write_csv(x$category_codes, "output/h3_c4_category_membership.csv")
  write_csv(x$endpoint_validation, "output/h3_c4_endpoint_validation.csv")
  write_csv(x$checks, "output/h3_c4_validation.csv")
  write_csv(x$results, "output/h3_c4_results.csv")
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
  p <- ggplot(tab, aes(analysis, estimate, colour = effect)) +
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
  saveRDS(p, "paper/figures/h3_2x2_plot.rds")
  ggsave(
    "output/h3_c4_endpoint_placebo.png",
    p,
    width = 10,
    height = 5,
    dpi = 180
  )
}
