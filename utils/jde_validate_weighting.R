# =====================================================================
# jde_validate_weighting.R — Assignment B3: validation and consolidated
# diagnostics for the three approved weighting specifications.
#
# Read-only. Run with:
#   Rscript --vanilla utils/jde_validate_weighting.R
# Writes documentation/jde_revision/private_B/weighting_validation_B3.csv
# (fractional), calib_validation_B3.csv (approximate calibration) and
# consolidated_B3.csv (the consolidated diagnostic table); prints
# summaries. No household-level identifiers or microdata are written.
#
# Weighting specifications (implementation_protocol_jde_v2.md, Assignment B):
#   original           — cached genetic matching, combined weights
#                        w_all = hv005/1e6 x weights (weights == 1);
#   fractional         — all eligible interviewed households of every
#                        retained cluster, cluster total matching weight
#                        redistributed uniformly (all 21 radius-wave
#                        combinations);
#   approx_calibrated  — original 10 km matched sample, control combined
#                        weights recalibrated by approximate entropy
#                        balancing subject to |SMD| <= 0.1 (seven waves).
#
# Validation criteria (not weakened):
#   fractional : cluster support unchanged; every eligible treated
#                household retained with unchanged weight; matched keys a
#                subset of the fractional keys; per-cluster matching and
#                combined weight totals preserved (rel err <= 1e-8);
#                covariate SMDs identical under both weighting conventions
#                (abs diff <= 1e-6; follows from within-cluster constant
#                covariates and preserved cluster totals, verified);
#                household and cluster ESS reported before/after.
#   calibrated : positivity/finiteness; treated combined weights unchanged
#                (exact); total control weight preserved (rel err <= 1e-9);
#                |SMD| <= 0.1 + 1e-6 recomputed independently from the
#                returned weights; cluster support unchanged; duality gap
#                <= 5e-6 (validated-implementation tolerance, ~4.4e-6 in
#                the audit run); reproduction of the c1/c3 audit results
#                within numerical tolerance (SMD 1e-6 abs, ESS/factors/
#                concentration 1e-3 rel, KL 1e-3 rel, gap 1e-5 abs).
# =====================================================================

suppressMessages({
  library(dplyr)
  library(tidyr)
  library(glue)
})

source("utils/jde_matched_weights.R")

PRIVATE_DIR <- "documentation/jde_revision/private_B"
WAVES <- JDE_WAVES
ARMS <- c("10km", "15km", "5km")

# independent recomputation helpers (not shared with the utilities under
# test beyond the production matching_v2_smd denominator convention)
ess <- function(w) sum(w)^2 / sum(w^2)
cluster_ess_by_group <- function(w, cl, g) {
  tapply(seq_along(w), g, function(i) ess(tapply(w[i], cl[i], sum)))
}
wmean <- function(x, w) sum(x * w) / sum(w)
max_share_hh <- function(w) max(w) / sum(w)
max_share_cl <- function(w, cl) max(tapply(w, cl, sum)) / sum(w)

# SMD with the production denominator: unweighted SD of the treated group
# in the eligible sample (matching_v2_smd convention), fixed per wave/arm
smd_production <- function(X, is_treated, w_t, w_c, den) {
  m_t <- apply(X[is_treated, , drop = FALSE], 2, wmean, w = w_t)
  m_c <- apply(X[!is_treated, , drop = FALSE], 2, wmean, w = w_c)
  (m_t - m_c) / den
}
treated_sd_eligible <- function(arm, yr) {
  a <- jde_matching_arms()[[arm]]
  hr <- a$load_hr(yr)
  el <- hr[hr$GROUP == "Treatment", JDE_MATCHING_VARIABLES]
  el <- el[stats::complete.cases(el), , drop = FALSE]
  apply(as.matrix(el), 2, stats::sd)
}

# ---------------------------------------------------------------- fractional ----
validate_fractional <- function(arm, yr) {
  o <- jde_matched_weights(yr, arm, "original")
  # the original loader output keeps its geometry column (production
  # behavior); drop it here for the dplyr aggregations below
  geo_cols <- vapply(
    o,
    function(col) inherits(col, "sfc") || inherits(col, "sf"),
    logical(1)
  )
  if (any(geo_cols)) {
    o <- o[, !geo_cols, drop = FALSE]
  }
  f <- jde_matched_weights(yr, arm, "fractional")

  key <- function(d) paste(d$DHSYEAR, d$hv001, d$hv002, sep = "_")
  a <- jde_matching_arms()[[arm]]
  hr <- a$load_hr(yr)
  el <- hr[hr$GROUP %in% c("Treatment", "Control"), ]
  el <- el[stats::complete.cases(el[JDE_MATCHING_VARIABLES]), , drop = FALSE]
  el_key <- key(el)

  o_key <- key(o)
  f_key <- key(f)
  o_cl <- paste(o$DHSYEAR, o$hv001, sep = "_")
  f_cl <- paste(f$DHSYEAR, f$hv001, sep = "_")

  # support: retained clusters identical to the matched clusters
  support_ok <- setequal(unique(o_cl), unique(f_cl))

  # treated retention: every eligible treated household retained, weight 1,
  # survey weight agreeing with the eligible frame
  el_tr_key <- el_key[el$GROUP == "Treatment"]
  f_tr <- f[f$GROUP == "Treatment", ]
  treated_retained <-
    setequal(el_tr_key, key(f_tr)) &&
    !anyDuplicated(key(f_tr)) &&
    max(abs(f_tr$w_match - 1)) == 0
  j <- inner_join(
    f |> transmute(k = key(f), w_svy_f = w_svy, w_match_f = w_match),
    el |> transmute(k = key(el), w_svy_e = as.numeric(hv005) / JDE_SVY_SCALE),
    by = "k"
  )
  svy_agree <- max(abs(j$w_svy_f - j$w_svy_e)) == 0
  matched_subset <- all(o_key %in% f_key)

  # per-cluster aggregate matching and combined weights preserved
  ct <- attr(f, "meta")$checks
  agg <- f |>
    group_by(hv001) |>
    summarise(
      W_match_new = sum(w_match),
      W_comb_new = sum(w_all),
      .groups = "drop"
    ) |>
    inner_join(
      o |>
        group_by(hv001) |>
        summarise(
          W_match_orig = sum(w_match),
          W_comb_orig = sum(w_all),
          .groups = "drop"
        ),
      by = "hv001"
    )
  rel_match <- max(abs(agg$W_match_new - agg$W_match_orig) / agg$W_match_orig)
  rel_comb <- max(abs(agg$W_comb_new - agg$W_comb_orig) / agg$W_comb_orig)

  # covariate SMDs under both weighting conventions, production denominator
  den <- treated_sd_eligible(arm, yr)
  o_tr <- o$GROUP == "Treatment"
  f_tr_mask <- f$GROUP == "Treatment"
  Xo <- as.matrix(o[JDE_MATCHING_VARIABLES])
  Xf <- as.matrix(f[JDE_MATCHING_VARIABLES])
  smd_o_match <- smd_production(
    Xo,
    o_tr,
    rep(1, sum(o_tr)),
    rep(1, sum(!o_tr)),
    den
  )
  smd_o_comb <- smd_production(Xo, o_tr, o$w_all[o_tr], o$w_all[!o_tr], den)
  smd_f_match <- smd_production(
    Xf,
    f_tr_mask,
    f$w_match[f_tr_mask],
    f$w_match[!f_tr_mask],
    den
  )
  smd_f_comb <- smd_production(
    Xf,
    f_tr_mask,
    f$w_all[f_tr_mask],
    f$w_all[!f_tr_mask],
    den
  )
  smd_invariance <- max(
    abs(smd_o_match - smd_f_match),
    abs(smd_o_comb - smd_f_comb)
  )

  # within-cluster group homogeneity (cluster ESS by group is well defined)
  v <- el |>
    group_by(hv001) |>
    summarise(ng = n_distinct(GROUP), .groups = "drop")
  group_homogeneous <- all(v$ng == 1)

  ok <- support_ok &&
    treated_retained &&
    svy_agree &&
    matched_subset &&
    rel_match <= 1e-8 &&
    rel_comb <= 1e-8 &&
    smd_invariance <= 1e-6 &&
    group_homogeneous &&
    isTRUE(ct$survey_weights_constant_within_cluster)

  tibble(
    combo = glue("{arm}-{yr}"),
    spec = "fractional",
    n_hh_treated = sum(f$GROUP == "Treatment"),
    n_hh_control = sum(f$GROUP == "Control"),
    n_clusters = length(unique(f_cl)),
    treated_retained = treated_retained,
    max_abs_smd_final = max(abs(smd_f_comb)),
    ess_hh_treated = unname(ess(f$w_all[f$GROUP == "Treatment"])),
    ess_hh_control = unname(ess(f$w_all[f$GROUP == "Control"])),
    ess_cl_treated = unname(cluster_ess_by_group(f$w_all, f_cl, f$GROUP)[[
      "Treatment"
    ]]),
    ess_cl_control = unname(cluster_ess_by_group(f$w_all, f_cl, f$GROUP)[[
      "Control"
    ]]),
    w_total_treated = sum(f$w_all[f$GROUP == "Treatment"]),
    w_total_control = sum(f$w_all[f$GROUP == "Control"]),
    max_hh_share_control = unname(max_share_hh(f$w_all[f$GROUP == "Control"])),
    max_cl_share_control = unname(max_share_cl(
      f$w_all[f$GROUP == "Control"],
      f_cl[f$GROUP == "Control"]
    )),
    # fractional-specific validation columns
    n_matched_orig = nrow(o),
    n_fractional = nrow(f),
    support_ok = support_ok,
    svy_agree = svy_agree,
    matched_subset = matched_subset,
    rel_err_match_total = rel_match,
    rel_err_comb_total = rel_comb,
    smd_invariance = smd_invariance,
    group_homogeneous = group_homogeneous,
    ess_hh_control_orig = unname(ess(o$w_all[o$GROUP == "Control"])),
    ess_cl_control_orig = unname(cluster_ess_by_group(o$w_all, o_cl, o$GROUP)[[
      "Control"
    ]]),
    max_smd_comb_orig = max(abs(smd_o_comb)),
    fractional_ok = ok
  )
}

# ---------------------------------------------------------------- calibration ----
validate_calibration <- function(yr) {
  a <- jde_matched_weights(yr, "10km", "approx_calibrated")
  d <- attr(a, "cal_diagnostics")
  o <- jde_matched_weights(yr, "10km", "original")

  tr <- a$GROUP == "Treatment"
  cl <- paste(a$DHSYEAR, a$hv001, sep = "_")

  # independent recomputation of the constraint set from the returned weights
  den <- treated_sd_eligible("10km", yr)
  Xt <- as.matrix(a[tr, JDE_MATCHING_VARIABLES])
  Xc <- as.matrix(a[!tr, JDE_MATCHING_VARIABLES])
  targets <- apply(Xt, 2, wmean, w = a$w_all[tr])
  smd <- (targets - apply(Xc, 2, wmean, w = a$w_all[!tr])) / den
  max_smd <- max(abs(smd))

  w_tr_o <- o$w_all[o$GROUP == "Treatment"]
  w_tr_a <- a$w_all[tr]
  treated_unchanged <- identical(w_tr_a, w_tr_o) &&
    identical(a$w_svy[tr], o$w_svy[o$GROUP == "Treatment"])
  w_ct_o <- o$w_all[o$GROUP == "Control"]
  w_ct_a <- a$w_all[!tr]
  rel_tot <- abs(sum(w_ct_a) - sum(w_ct_o)) / sum(w_ct_o)

  # elementwise correspondence of the returned control weights with an
  # independent solver run on the same inputs (positional: both datasets
  # derive from the same matched frame in the same row order)
  w_ref <- entropy_balance_approx(w_ct_o, Xc, targets, den, tol = 0.1)$w
  elementwise_solver_diff <- max(abs(w_ct_a - w_ref))
  elementwise_ok <- if (isTRUE(d$feasible_original)) {
    elementwise_solver_diff <= 1e-6 # weights kept exactly; solver must agree
  } else {
    elementwise_solver_diff <= 1e-12 # deterministic solver: must match exactly
  }
  positive <- all(is.finite(a$w_all)) && all(a$w_all > 0)
  support_ok <- setequal(
    unique(cl),
    unique(paste(o$DHSYEAR, o$hv001, sep = "_"))
  )

  solver_ok <-
    max_smd <= 0.1 + 1e-6 &&
    rel_tot <= 1e-9 &&
    treated_unchanged &&
    positive &&
    support_ok &&
    elementwise_ok &&
    (is.na(d$dual_gap) || abs(d$dual_gap) <= 5e-6) &&
    (is.na(d$max_constraint_violation) || d$max_constraint_violation <= 1e-6)

  # reproduction of the audit results (c1/c3) within numerical tolerance
  c1 <- read.csv(
    "documentation/check_combined_balance/c1_spec_comparison_by_wave.csv"
  )
  c3 <- read.csv(
    "documentation/check_combined_balance/c3_approx_validation.csv"
  )
  r1 <- c1[c1$year == yr & c1$spec == "approx", ]
  r3 <- c3[c3$year == yr, ]
  repro <- c(
    smd = abs(d$max_abs_smd - r1$max_abs_smd),
    ess_hh = abs(
      unname(ess(a$w_all[!tr])) - r1$ess_hh
    ) /
      r1$ess_hh,
    ess_cl = abs(
      unname(ess(tapply(a$w_all[!tr], a$hv001[!tr], sum))) - r1$ess_cl
    ) /
      r1$ess_cl,
    factor_max = abs(max(a$cal_factor[!tr]) - r1$factor_max) / r1$factor_max,
    max_cl_share = abs(
      unname(max_share_cl(w_ct_a, cl[!tr])) - r1$max_cluster_share
    ) /
      r1$max_cluster_share
  )
  repro_kl <- if (d$feasible_original) {
    abs(d$kl - r1$kl)
  } else {
    abs(d$kl - r1$kl) / r1$kl
  }
  repro_gap <- if (is.na(d$dual_gap)) {
    0 # weights kept exactly; the audit solved to the same solution (KL = 0)
  } else {
    abs(d$dual_gap - r3$dual_gap)
  }
  repro_ok <- all(repro <= 1e-3) && repro_kl <= 1e-3 && repro_gap <= 1e-5

  tibble(
    combo = glue("10km-{yr}"),
    spec = "approx_calibrated",
    n_hh_treated = sum(tr),
    n_hh_control = sum(!tr),
    n_clusters = length(unique(cl)),
    treated_retained = treated_unchanged,
    max_abs_smd_final = max_smd,
    ess_hh_treated = unname(ess(w_tr_a)),
    ess_hh_control = unname(ess(w_ct_a)),
    ess_cl_treated = unname(ess(tapply(w_tr_a, cl[tr], sum))),
    ess_cl_control = unname(ess(tapply(w_ct_a, cl[!tr], sum))),
    w_total_treated = sum(w_tr_a),
    w_total_control = sum(w_ct_a),
    max_hh_share_control = unname(max_share_hh(w_ct_a)),
    max_cl_share_control = unname(max_share_cl(w_ct_a, cl[!tr])),
    # calibration-specific validation columns
    feasible_original = d$feasible_original,
    max_abs_smd_original = d$max_abs_smd_original,
    solver_status = d$solver_status,
    solver_iterations = d$solver_iterations,
    max_constraint_violation = d$max_constraint_violation,
    total_control_weight_rel_diff = rel_tot,
    elementwise_solver_diff = elementwise_solver_diff,
    elementwise_ok = elementwise_ok,
    treated_weights_unchanged = treated_unchanged,
    positivity = positive,
    support_ok = support_ok,
    kl = d$kl,
    dual_bound = d$dual_bound,
    dual_gap = d$dual_gap,
    factor_max = max(a$cal_factor[!tr]),
    factor_p99 = unname(quantile(a$cal_factor[!tr], 0.99)),
    w_max_control = max(w_ct_a),
    hhi_control = sum((tapply(w_ct_a, cl[!tr], sum) / sum(w_ct_a))^2),
    max_cluster_share_control = unname(max_share_cl(w_ct_a, cl[!tr])),
    top_decile_share_control = {
      s <- sort(tapply(w_ct_a, cl[!tr], sum) / sum(w_ct_a), decreasing = TRUE)
      k <- max(1L, ceiling(0.1 * length(s)))
      sum(s[seq_len(k)])
    },
    solver_ok = solver_ok,
    repro_max_abs_err = max(repro),
    repro_kl_abs = repro_kl,
    repro_gap_abs = repro_gap,
    repro_ok = repro_ok
  )
}

# ---------------------------------------------------------------- run ----
dir.create(PRIVATE_DIR, showWarnings = FALSE, recursive = TRUE)

rows <- list()
for (arm in ARMS) {
  for (yr in WAVES) {
    cat(glue(">> fractional {arm}-{yr}...\n"))
    rows[[length(rows) + 1]] <- tryCatch(
      validate_fractional(arm, yr),
      error = function(e) {
        tibble(
          combo = glue("{arm}-{yr}"),
          spec = "fractional",
          verdict = "ERROR",
          note = conditionMessage(e)
        )
      }
    )
  }
}
frac <- bind_rows(rows)

crows <- list()
for (yr in WAVES) {
  cat(glue(">> calibration 10km-{yr}...\n"))
  crows[[length(crows) + 1]] <- tryCatch(
    validate_calibration(yr),
    error = function(e) {
      tibble(
        combo = glue("10km-{yr}"),
        spec = "approx_calibrated",
        verdict = "ERROR",
        note = conditionMessage(e)
      )
    }
  )
}
cal <- bind_rows(crows)

frac <- frac |>
  mutate(
    verdict = if_else(
      is.na(fractional_ok),
      "ERROR",
      if_else(fractional_ok, "PASS", "FAIL")
    )
  )
cal <- cal |>
  mutate(
    verdict = if_else(
      is.na(solver_ok) | is.na(repro_ok),
      "ERROR",
      if_else(solver_ok & repro_ok, "PASS", "FAIL")
    )
  )

consolidated <- bind_rows(
  frac |> select(any_of(names(cal))),
  cal
)

write.csv(
  frac,
  file.path(PRIVATE_DIR, "weighting_validation_B3.csv"),
  row.names = FALSE
)
write.csv(
  cal,
  file.path(PRIVATE_DIR, "calib_validation_B3.csv"),
  row.names = FALSE
)
write.csv(
  consolidated |>
    select(
      combo,
      spec,
      n_hh_treated,
      n_hh_control,
      n_clusters,
      treated_retained,
      max_abs_smd_final,
      ess_hh_treated,
      ess_hh_control,
      ess_cl_treated,
      ess_cl_control,
      w_total_treated,
      w_total_control,
      max_hh_share_control,
      max_cl_share_control,
      verdict
    ),
  file.path(PRIVATE_DIR, "consolidated_B3.csv"),
  row.names = FALSE
)

cat("\n== fractional validation (21 combos) ==\n")
print(
  frac |>
    select(
      combo,
      verdict,
      n_matched_orig,
      n_fractional,
      n_clusters,
      support_ok,
      treated_retained,
      rel_err_match_total,
      rel_err_comb_total,
      smd_invariance,
      ess_hh_control_orig,
      ess_hh_control,
      ess_cl_control_orig,
      ess_cl_control
    )
)
cat("\n== approximate calibration validation (7 x 10 km) ==\n")
print(
  cal |>
    select(
      combo,
      verdict,
      feasible_original,
      max_abs_smd_original,
      max_abs_smd_final,
      solver_status,
      max_constraint_violation,
      total_control_weight_rel_diff,
      elementwise_solver_diff,
      elementwise_ok,
      treated_weights_unchanged,
      kl,
      dual_gap,
      factor_max,
      ess_hh_control,
      ess_cl_control,
      max_cluster_share_control,
      repro_max_abs_err,
      repro_kl_abs,
      repro_gap_abs
    )
)
cat("\nwritten: ", file.path(PRIVATE_DIR, "weighting_validation_B3.csv"), "\n")
