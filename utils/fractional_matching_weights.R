# =====================================================================
# fractional_matching_weights.R — fractional redistribution of household
# matching weights (production utility, Assignment B of the JDE revision).
#
# Adopted verbatim from the validated audit implementation
# documentation/check_naresp_matching/fractional_matching_weights.R
# (findings_matching_02; integration_plan_matching_02 section B) — the
# function body is unchanged; only this header was adapted. Callers should
# use the common loader utils/jde_matched_weights.R (weighting =
# "fractional") rather than sourcing this file directly.
#
# Scheme: for every cluster retained by the production match, the
# cluster's total *matching* weight is redistributed equally over all
# eligible households of that cluster:
#
#   fractional_weight_i = sum_c(original matching weights) / n_eligible_c
#   w_all_i             = (survey weight_i / svy_scale) * fractional_weight_i
#
# The scheme is applied to ALL eligible households of retained clusters
# (treated clusters are covered by the same formula: all eligible treated
# households are retained, so their fractional weight is exactly 1).
# Actual matching weights are used (nothing assumes they equal 1).
#
# The function is independent of the wealth-index construction, works
# for any survey wave and any buffer arm (default / _5km / _15km) as long
# as the inputs follow the production layout of utils/matching_v2.R:
#   `dat`     : the wave dataset (hr_<year>_final[_suffix]) with GROUP
#   `matched` : data_matched_<year>[suffix] with a matching-weight column
# Treatment definitions are read from the data (GROUP column), never
# hardcoded.
#
# Assumptions are verified explicitly; the function stops with an
# informative error if any is violated:
#   1. household identifier uniqueness in the eligible sample;
#   2. strictly positive survey weights (guards against non-interviewed
#      households entering the pipeline — e.g. MICS 2018 without the
#      HH46 == 1 correction);
#   3. survey weights constant within clusters;
#   4. matching covariates constant within clusters;
#   5. matched households are a subset of the eligible sample;
#   6. in treated clusters, all eligible treated households are retained
#      (the matching construction), so the fractional weight there is 1.
# =====================================================================

fractional_matching_weights <- function(
  dat,
  matched,
  matching_vars,
  svy_weight = "hv005",
  cluster_id = "hv001",
  hh_id = "hv002",
  group_col = "GROUP",
  match_weight_col = "weights",
  svy_scale = 1e6
) {
  stopifnot(
    requireNamespace("dplyr", quietly = TRUE),
    requireNamespace("tidyr", quietly = TRUE)
  )

  key_of <- function(d) paste(d[[cluster_id]], d[[hh_id]], sep = "_")

  # -- required columns --------------------------------------------------
  need_dat <- c(cluster_id, hh_id, group_col, svy_weight, matching_vars)
  need_matched <- c(need_dat, match_weight_col)
  miss_dat <- setdiff(need_dat, names(dat))
  miss_matched <- setdiff(need_matched, names(matched))
  if (length(miss_dat)) {
    stop(
      "fractional_matching_weights: columns missing from `dat`: ",
      paste(miss_dat, collapse = ", ")
    )
  }
  if (length(miss_matched)) {
    stop(
      "fractional_matching_weights: columns missing from `matched`: ",
      paste(miss_matched, collapse = ", ")
    )
  }

  # -- rebuild the eligible sample exactly as run_matching_year_v2() -----
  elig <- dat |>
    dplyr::filter(.data[[group_col]] %in% c("Treatment", "Control")) |>
    tidyr::drop_na(dplyr::all_of(matching_vars))
  if (nrow(elig) == 0L) {
    stop("fractional_matching_weights: empty eligible sample.")
  }

  # -- assumption 1: unique household identifiers ------------------------
  if (anyDuplicated(key_of(elig)) > 0L) {
    dups <- key_of(elig)[duplicated(key_of(elig))]
    stop(
      "fractional_matching_weights: duplicated household identifiers ",
      "in the eligible sample (first: ",
      paste(head(dups, 5), collapse = ", "),
      ")."
    )
  }

  # -- assumption 2: strictly positive survey weights --------------------
  n_bad_w <- sum(elig[[svy_weight]] <= 0 | is.na(elig[[svy_weight]]))
  if (n_bad_w > 0L) {
    stop(
      "fractional_matching_weights: ",
      n_bad_w,
      " eligible household(s) ",
      "with zero or missing survey weight ('",
      svy_weight,
      "'). These are ",
      "non-interviewed households (e.g. MICS 2018 records with HH46 != 1); ",
      "apply the interview-completion correction upstream (03/04) and ",
      "re-run the matching before using fractional weights."
    )
  }

  # -- assumption 3: matched subset of eligible --------------------------
  k_elig <- key_of(elig)
  k_match <- key_of(matched)
  if (anyDuplicated(k_match) > 0L) {
    stop(
      "fractional_matching_weights: duplicated household identifiers ",
      "in the matched sample."
    )
  }
  not_in_elig <- setdiff(k_match, k_elig)
  if (length(not_in_elig) > 0L) {
    stop(
      "fractional_matching_weights: ",
      length(not_in_elig),
      " matched household(s) not found in the eligible sample ",
      "(first: ",
      paste(head(not_in_elig, 5), collapse = ", "),
      "). ",
      "`matched` must be the product of matching on the same `dat`."
    )
  }

  # -- matched weights: numeric and positive ------------------------------
  mw <- matched[[match_weight_col]]
  if (!is.numeric(mw) || any(!is.finite(mw)) || any(mw <= 0)) {
    stop(
      "fractional_matching_weights: matching-weight column '",
      match_weight_col,
      "' must be finite and strictly positive."
    )
  }

  # -- assumptions 3-4: within-cluster constancy --------------------------
  vary <- elig |>
    dplyr::group_by(.data[[cluster_id]]) |>
    dplyr::summarise(
      dplyr::across(
        dplyr::all_of(c(svy_weight, matching_vars)),
        ~ dplyr::n_distinct(.x)
      ),
      .groups = "drop"
    )
  bad <- vapply(
    c(svy_weight, matching_vars),
    function(v) sum(vary[[v]] > 1),
    integer(1)
  )
  if (any(bad > 0L)) {
    offenders <- names(bad)[bad > 0L]
    ex_cl <- vary[[cluster_id]][apply(
      as.matrix(vary[offenders]) > 1,
      1,
      any
    )]
    stop(
      "fractional_matching_weights: within-cluster variation detected for: ",
      paste(offenders, collapse = ", "),
      " (clusters affected: ",
      paste(bad[bad > 0], collapse = ", "),
      "; ",
      "first cluster ids: ",
      paste(head(ex_cl, 5), collapse = ", "),
      "). ",
      "The fractional scheme requires survey weights and matching ",
      "covariates to be constant within clusters."
    )
  }

  # -- total matching weight per retained cluster (actual weights) --------
  ret_tot <- matched |>
    dplyr::group_by(.data[[cluster_id]]) |>
    dplyr::summarise(
      W_match_orig = sum(.data[[match_weight_col]]),
      W_comb_orig = sum(.data[[svy_weight]] * .data[[match_weight_col]]) /
        svy_scale,
      .groups = "drop"
    )

  # -- assumption 5: treated clusters fully retained ----------------------
  elig_tr_in_ret <- elig |>
    dplyr::filter(.data[[group_col]] == "Treatment") |>
    dplyr::semi_join(ret_tot, by = cluster_id) |>
    dplyr::count(.data[[cluster_id]], name = "n_elig_treated")
  chk_tr <- ret_tot |>
    dplyr::inner_join(elig_tr_in_ret, by = cluster_id)
  bad_tr <- chk_tr |>
    dplyr::filter(abs(W_match_orig - n_elig_treated) > 1e-8)
  if (nrow(bad_tr) > 0L) {
    stop(
      "fractional_matching_weights: ",
      nrow(bad_tr),
      " treated cluster(s) ",
      "where not all eligible treated households are retained (first: ",
      paste(head(bad_tr[[cluster_id]], 5), collapse = ", "),
      "). The ",
      "matching construction retains all eligible treated households; ",
      "check that `matched` comes from the same eligible sample."
    )
  }

  # -- fractional allocation ----------------------------------------------
  out <- elig |>
    dplyr::inner_join(ret_tot, by = cluster_id) |>
    dplyr::group_by(.data[[cluster_id]]) |>
    dplyr::mutate(
      matching_weight_frac = dplyr::first(W_match_orig) / dplyr::n(),
      w_svy = .data[[svy_weight]] / svy_scale,
      w_all = w_svy * matching_weight_frac
    ) |>
    dplyr::ungroup()

  # -- internal consistency of the redistribution -------------------------
  chk <- out |>
    dplyr::group_by(.data[[cluster_id]]) |>
    dplyr::summarise(
      W_match_new = sum(matching_weight_frac),
      W_comb_new = sum(w_all),
      W_match_orig = dplyr::first(W_match_orig),
      W_comb_orig = dplyr::first(W_comb_orig),
      .groups = "drop"
    )
  rel_match <- max(
    abs(chk$W_match_new - chk$W_match_orig) /
      pmax(chk$W_match_orig, 1e-9)
  )
  rel_comb <- max(
    abs(chk$W_comb_new - chk$W_comb_orig) /
      pmax(chk$W_comb_orig, 1e-9)
  )
  if (rel_match > 1e-8 || rel_comb > 1e-8) {
    stop(
      "fractional_matching_weights: redistribution failed its internal ",
      "consistency check (relative error: matching weight ",
      format(rel_match, scientific = TRUE),
      ", combined weight ",
      format(rel_comb, scientific = TRUE),
      ")."
    )
  }

  cluster_totals <- chk |>
    dplyr::left_join(
      elig |> dplyr::count(.data[[cluster_id]], name = "n_eligible"),
      by = cluster_id
    ) |>
    dplyr::left_join(
      matched |>
        dplyr::group_by(.data[[cluster_id]]) |>
        dplyr::summarise(n_matched = dplyr::n(), .groups = "drop"),
      by = cluster_id
    ) |>
    dplyr::rename(!!cluster_id := .data[[cluster_id]])

  res <- out |>
    dplyr::select(-W_match_orig, -W_comb_orig, -w_svy) |>
    dplyr::relocate(matching_weight_frac, w_all, .after = dplyr::last_col())

  attr(res, "cluster_totals") <- cluster_totals
  attr(res, "checks") <- list(
    unique_household_ids = TRUE,
    positive_survey_weights = TRUE,
    survey_weights_constant_within_cluster = TRUE,
    covariates_constant_within_cluster = TRUE,
    matched_subset_of_eligible = TRUE,
    treated_clusters_fully_retained = TRUE,
    total_matching_weight_preserved_rel_err = rel_match,
    total_combined_weight_preserved_rel_err = rel_comb
  )
  res
}
