# =====================================================================
# jde_matched_weights.R — common loader for the three approved matching
# weighting specifications (JDE revision, Assignment B).
#
#   weighting = "original"           (DEFAULT)
#       The cached genetic-matching product data_matched_<yr><suffix>.rds,
#       unchanged. `weights` is the production matching-weight column
#       (verified == 1); the sample is the 2 x n_treated matched households.
#
#   weighting = "fractional"
#       Every eligible interviewed household of every cluster retained by
#       the match; the cluster's total matching weight is redistributed
#       uniformly over these households (fractional_matching_weights()).
#       Cluster aggregate matching and combined weights, geographical
#       support and covariate balance are preserved; treated households
#       keep weight 1. See utils/fractional_matching_weights.R.
#
#   weighting = "approx_calibrated"
#       The ORIGINAL matched sample with control combined weights
#       recalibrated by approximate entropy balancing (|SMD| <= 0.1 for the
#       five matching covariates, treated combined weights and the total
#       control combined weight held fixed; base weights = original
#       combined weights). 10 km arm only — other arms stop with an error.
#       If the original weights already satisfy the band, they are kept
#       exactly. See utils/entropy_calibration_functions.R.
#
# Weight columns returned (same convention for every specification):
#   w_svy   = survey weight (hv005 / 1e6)
#   w_match = matching-side weight; also copied to `weights` so that the
#             existing chapter identity w_all = w_svy * weights remains
#             valid for all three specifications
#   w_all   = w_svy * w_match — THE estimation weight.
#
# Rules for downstream code:
#   - use w_all (or the w_svy * weights identity) as the estimation weight;
#   - never recompute hv005 * weights without the 1e6 scaling, and never
#     multiply w_all by the survey weight a second time;
#   - pair-based analyses (Rosenbaum rbounds::psens, matching-quality
#     diagnostics) must keep using the original pair allocation in
#     matching_result_<yr><suffix>.rds ($pair_index_treated/control) —
#     never the fractional or calibrated datasets;
#   - the fractional and calibrated specifications are additional H1
#     sensitivity specifications; "original" remains the default.
#
# The alternative weights are generated deterministically on load from the
# finalized upstream (hr_<yr>_final<suffix>.rds) and matching inputs —
# no separate cached datasets, no private diagnostic caches.
# =====================================================================

# Validated sibling utilities are loaded automatically when present (no-op
# if already defined in the calling environment chain). Both files stay in
# utils/ as tracked production code; do not edit their validated logic.
if (
  !exists("fractional_matching_weights") &&
    file.exists("utils/fractional_matching_weights.R")
) {
  source("utils/fractional_matching_weights.R", local = TRUE)
}
if (
  !exists("entropy_balance_approx") &&
    file.exists("utils/entropy_calibration_functions.R")
) {
  source("utils/entropy_calibration_functions.R", local = TRUE)
}

JDE_MATCHING_VARIABLES <- c(
  "treecover_area_2000",
  "slope_2000",
  "elevation_2000",
  "population_count_2000",
  "traveltime_2000_2000"
)

JDE_WAVES <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)
JDE_SVY_SCALE <- 1e6

# Arm definitions: cache directory, file suffix and the finalized-hr loader
# (the 5 km hr files carry _1999-suffixed 2000-covariate names, harmonized
# here exactly as in the production matching code / jde_validate_matching.R).
jde_matching_arms <- function() {
  drop_geo <- function(d) {
    geo <- vapply(
      d,
      function(col) inherits(col, "sfc") || inherits(col, "sf"),
      logical(1)
    )
    if (any(geo)) d[, !geo, drop = FALSE] else d
  }
  list(
    `10km` = list(
      cache_dir = "data/derived",
      suffix = "",
      load_hr = function(yr) {
        drop_geo(readRDS(sprintf(
          "data/derived/hr_%d_final.rds",
          yr
        )))
      }
    ),
    `15km` = list(
      cache_dir = "data/derived",
      suffix = "_15km",
      load_hr = function(yr) {
        drop_geo(readRDS(sprintf(
          "data/derived/hr_%d_final_15km.rds",
          yr
        )))
      }
    ),
    `5km` = list(
      cache_dir = "data/derived_robustness",
      suffix = "_5km",
      load_hr = function(yr) {
        d <- readRDS(sprintf("data/derived/hr_%d_final_5km.rds", yr))
        d <- d |>
          dplyr::rename(dplyr::any_of(c(
            treecover_area_2000 = "treecover_area_1999",
            population_count_2000 = "population_count_1999",
            traveltime_2000_2000 = "traveltime_2000_1999"
          )))
        drop_geo(d)
      }
    )
  )
}

#' Load a matched sample under an explicit weighting specification
#'
#' @param year survey wave (one of JDE_WAVES)
#' @param radius "10km" (default), "15km" or "5km"
#' @param weighting "original" (default), "fractional" or "approx_calibrated"
#' @param cal_tol absolute SMD tolerance for "approx_calibrated" (0.1)
#' @param cal_maxeval SLSQP evaluation budget for "approx_calibrated"
#' @param check_dual compute the independent duality-gap certificate for
#'   "approx_calibrated" (default TRUE; set FALSE to skip in bulk loads)
#' @return data frame with columns w_svy, w_match, `weights` (= w_match) and
#'   w_all, plus specification-native columns (matching_weight_frac for
#'   "fractional"; cal_factor for "approx_calibrated"). Attributes:
#'   `weighting_spec`, `meta` (counts, radius, wave) and, for
#'   "approx_calibrated", `cal_diagnostics`.
#'
#' Balance diagnostics under any specification must use the production SMD
#' denominator, fixed within wave/arm across weighting specifications:
#' unweighted SD of the treated group in the eligible sample
#' (matching_v2_smd convention) — see jde_smd_denominator().
jde_matched_weights <- function(
  year,
  radius = c("10km", "15km", "5km"),
  weighting = c("original", "fractional", "approx_calibrated"),
  cal_tol = 0.1,
  cal_maxeval = 20000,
  check_dual = TRUE
) {
  weighting <- match.arg(weighting)
  radius <- match.arg(radius)
  arm <- jde_matching_arms()[[radius]]
  suffix <- arm$suffix

  p_dm <- file.path(
    arm$cache_dir,
    sprintf("data_matched_%d%s.rds", year, suffix)
  )
  if (!file.exists(p_dm)) {
    stop("jde_matched_weights: matched dataset not found: ", p_dm)
  }
  dm <- readRDS(p_dm)
  if (inherits(dm, "sf")) {
    dm <- sf::st_drop_geometry(dm)
  }

  need <- c(
    "GROUP",
    "hv001",
    "hv002",
    "hv005",
    "weights",
    JDE_MATCHING_VARIABLES
  )
  miss <- setdiff(need, names(dm))
  if (length(miss)) {
    stop(
      "jde_matched_weights: columns missing from the matched dataset: ",
      paste(miss, collapse = ", ")
    )
  }

  meta <- list(
    year = year,
    radius = radius,
    weighting = weighting,
    cache_dir = arm$cache_dir,
    data_matched_file = p_dm
  )

  # plain numeric weight columns (hv005 may carry haven labels; the loader
  # must return attribute-free weights so the invariant below is exact)
  w_svy <- as.numeric(dm$hv005) / JDE_SVY_SCALE

  if (weighting == "original") {
    out <- dm
    out$w_svy <- w_svy
    out$w_match <- as.numeric(dm$weights)
    out$w_all <- out$w_svy * out$w_match
    meta$n_households <- nrow(out)
    meta$n_treated <- sum(out$GROUP == "Treatment")
    meta$n_clusters <- length(unique(out$hv001))
  } else if (weighting == "fractional") {
    if (!exists("fractional_matching_weights")) {
      stop(
        "jde_matched_weights: utils/fractional_matching_weights.R not ",
        "found; the fractional utility is required for weighting = ",
        "'fractional'."
      )
    }
    # the fractional function groups over the matched frame, which must be a
    # plain data frame (15 km matched files carry an sfc geometry column)
    geo_cols <- vapply(
      dm,
      function(col) inherits(col, "sfc") || inherits(col, "sf"),
      logical(1)
    )
    if (any(geo_cols)) {
      dm <- dm[, !geo_cols, drop = FALSE]
    }
    hr <- arm$load_hr(year)
    fw <- fractional_matching_weights(
      dat = hr,
      matched = dm,
      matching_vars = JDE_MATCHING_VARIABLES,
      svy_weight = "hv005",
      cluster_id = "hv001",
      hh_id = "hv002",
      group_col = "GROUP",
      match_weight_col = "weights",
      svy_scale = JDE_SVY_SCALE
    )
    out <- fw
    # `weights` carries the fractional matching weight so that the chapter
    # identity w_all = w_svy * weights stays valid; w_all is already
    # computed by fractional_matching_weights() with the same convention.
    out$weights <- as.numeric(out$matching_weight_frac)
    out$w_svy <- as.numeric(out$hv005) / JDE_SVY_SCALE
    out$w_match <- out$weights
    out$w_all <- out$w_svy * out$w_match
    out$matching_weight_frac <- out$weights
    meta$n_households <- nrow(out)
    meta$n_treated <- sum(out$GROUP == "Treatment")
    meta$n_clusters <- length(unique(out$hv001))
    meta$n_retained_clusters <- nrow(attr(fw, "cluster_totals"))
    meta$checks <- attr(fw, "checks")
  } else {
    if (radius != "10km") {
      stop(
        "jde_matched_weights: 'approx_calibrated' is restricted to the ",
        "10 km arm (got radius = '",
        radius,
        "')."
      )
    }
    if (!exists("entropy_balance_approx")) {
      stop(
        "jde_matched_weights: utils/entropy_calibration_functions.R not ",
        "found; the approximate-calibration utility is required for ",
        "weighting = 'approx_calibrated'."
      )
    }
    out <- dm
    out$w_svy <- w_svy
    out$w_match <- as.numeric(dm$weights)
    out$w_all <- out$w_svy * out$w_match

    tr <- out$GROUP == "Treatment"
    if (!all(is.finite(out$w_all)) || any(out$w_all <= 0)) {
      stop("jde_matched_weights: non-positive or non-finite base weights.")
    }
    q <- out$w_all[!tr]
    Xc <- as.matrix(out[!tr, JDE_MATCHING_VARIABLES])
    Xt <- as.matrix(out[tr, JDE_MATCHING_VARIABLES])
    targets <- colSums(Xt * out$w_all[tr]) / sum(out$w_all[tr])

    # production SMD denominator: unweighted SD of the treated group in the
    # eligible sample (matching_v2_smd convention), fixed across specifications
    hr <- arm$load_hr(year)
    elig_tr <- hr[hr$GROUP == "Treatment", JDE_MATCHING_VARIABLES]
    elig_tr <- elig_tr[stats::complete.cases(elig_tr), , drop = FALSE]
    den <- apply(as.matrix(elig_tr), 2, stats::sd)

    smd_fun <- function(w_ct) {
      m_c <- colSums(Xc * w_ct) / sum(w_ct)
      (targets - m_c) / den
    }
    smd0 <- smd_fun(q)
    max_smd0 <- max(abs(smd0))

    if (max_smd0 <= cal_tol + 1e-8) {
      # original weights already satisfy the band: keep them exactly
      w_cal <- q
      feas_orig <- TRUE
      diag <- list(
        feasible_original = TRUE,
        max_abs_smd_original = max_smd0,
        max_abs_smd = max_smd0,
        solver_status = NA_integer_,
        solver_message = "original weights already within the band; kept exactly",
        solver_iterations = NA_integer_,
        max_constraint_violation = 0,
        smd_calibrated = setNames(as.vector(smd0), JDE_MATCHING_VARIABLES),
        total_control_weight_rel_diff = 0,
        kl = 0,
        dual_bound = NA_real_,
        dual_gap = NA_real_
      )
    } else {
      feas_orig <- FALSE
      ap <- entropy_balance_approx(
        q,
        Xc,
        targets,
        den,
        tol = cal_tol,
        maxeval = cal_maxeval
      )
      w_cal <- ap$w
      smd2 <- smd_fun(w_cal)
      diag <- list(
        feasible_original = FALSE,
        max_abs_smd_original = max_smd0,
        max_abs_smd = max(abs(smd2)),
        smd_calibrated = setNames(as.vector(smd2), JDE_MATCHING_VARIABLES),
        solver_status = ap$status,
        solver_message = ap$status_message,
        solver_iterations = ap$iterations,
        max_constraint_violation = ap$max_constraint_violation,
        total_control_weight_rel_diff = abs(sum(w_cal) - sum(q)) / sum(q),
        kl = sum(w_cal * log(w_cal / q))
      )
      if (check_dual) {
        db <- dual_bound_approx(q, Xc, targets, den, tol = cal_tol)
        diag$dual_bound <- db$dual_value
        diag$dual_gap <- diag$kl - db$dual_value
      }
    }

    # positional assignment: w_cal corresponds elementwise to the control
    # rows in stored order (q was taken from out$w_all[!tr]); avoid ifelse,
    # whose recycling/length semantics are fragile here
    out$w_all[!tr] <- as.numeric(w_cal)
    out$w_match <- out$w_all / out$w_svy
    out$weights <- out$w_match
    out$cal_factor <- out$w_all / (out$w_svy * as.numeric(dm$weights))

    meta$n_households <- nrow(out)
    meta$n_treated <- sum(tr)
    meta$n_clusters <- length(unique(out$hv001))
    diag$treated_weights_unchanged <- identical(
      out$w_all[tr],
      (as.numeric(dm$hv005[tr]) / JDE_SVY_SCALE) *
        as.numeric(dm$weights[tr])
    )
  }

  attr(out, "weighting_spec") <- weighting
  attr(out, "meta") <- meta
  if (weighting == "approx_calibrated") {
    attr(out, "cal_diagnostics") <- diag
  }
  out
}

#' Production SMD standardization denominator for one wave/arm
#'
#' Unweighted SD of the treated group in the eligible sample
#' (matching_v2_smd convention), held fixed across all weighting
#' specifications. Use it for any balance diagnostic comparing weighting
#' specifications so the SMDs remain comparable.
jde_smd_denominator <- function(
  year,
  radius = c("10km", "15km", "5km")
) {
  radius <- match.arg(radius)
  arm <- jde_matching_arms()[[radius]]
  hr <- arm$load_hr(year)
  el <- hr[hr$GROUP == "Treatment", JDE_MATCHING_VARIABLES]
  el <- el[stats::complete.cases(el), , drop = FALSE]
  apply(as.matrix(el), 2, stats::sd)
}
