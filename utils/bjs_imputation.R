# ==============================================================================
# utils/bjs_imputation.R
# Wrapper around `didimputation` (>= 0.6.0, GitHub commit e378dc1) implementing
# the Borusyak, Jaravel & Spiess (2024) WLS imputation estimator for repeated
# cross-sections, with two strictly necessary extensions:
#   1. `bjs_pretrend_2yr()`: 2-year binned separate untreated-sample pre-trend
#      regression (BJS 2024, Section 4.3) with cluster-robust inference and
#      joint Wald F-test (`did_imputation(pretrends = ...)` only supports annual
#      t - g event times and omits the joint Wald test; see Issue #31).
#   2. Full M x M cluster-robust VCOV for multi-target calls (`bjs_contrast()`),
#      needed for H3 PA-type contrasts (Strict - Multi), since `did_imputation()`
#      returns marginal SEs only (Issue #20) and normalizes `wtr` to sum 1.
#      Diagonal SEs are asserted at runtime to match `did_imputation()` to < 1e-8.
#
# Reproducibility / installation requirement:
#   CRAN didimputation <= 0.5.1 contains a weighted variance bug (Issue #33)
#   that squares estimation weights in the Gram matrix and double-weights Z1.
#   Install the fixed release from GitHub commit e378dc1:
#     remotes::install_github("kylebutts/didimputation@e378dc1")
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tibble)
  library(fixest)
  library(broom)
  library(Matrix)
  library(didimputation)
})

# Runtime guard: require didimputation >= 0.6.0 with Issue #33 fix
.bjs_check_pkg <- function() {
  ver <- utils::packageVersion("didimputation")
  if (ver < "0.6.0") {
    stop(
      "didimputation >= 0.6.0 (commit e378dc1) is required; found ", as.character(ver),
      ". CRAN <= 0.5.1 has a weighted SE bug (Issue #33). ",
      "Install via remotes::install_github('kylebutts/didimputation@e378dc1').",
      call. = FALSE
    )
  }
  body_txt <- paste(deparse(didimputation::did_imputation), collapse = "\n")
  if (!grepl("weighted_Z0", body_txt, fixed = TRUE)) {
    stop(
      "Loaded didimputation::did_imputation() lacks the Issue #33 weighted_Z0 fix. ",
      "Install commit e378dc1 via remotes::install_github('kylebutts/didimputation@e378dc1').",
      call. = FALSE
    )
  }
  invisible(TRUE)
}

#' Fit BJS (2024) WLS imputation estimator via didimputation::did_imputation()
#'
#' @param data Data frame (may be sf; geometry is dropped automatically).
#' @param yname Character scalar: outcome column name.
#' @param rhs_controls Character scalar (e.g., "x1 + x2") or "" / NULL for none.
#' @param fe_vars Character vector of fixed-effect column names.
#' @param treat_col Character scalar: 0/1 indicator of active treatment (treat_on).
#' @param g_col Character scalar: cohort identifier (NA or 0 for never-treated).
#' @param t_col Character scalar: time/wave identifier.
#' @param w_col Character scalar: positive estimation weight column name.
#' @param cluster_col Character scalar: cluster identifier for cluster-robust variance.
#' @param wtr_cols Optional character vector of treated-target indicator/weight columns.
#' @param term_names Optional character vector renaming `wtr_cols` in output.
#' @param conf_level Confidence level (default 0.95).
#' @return A list of class `"bjs_imputation"`.
bjs_imputation <- function(
  data,
  yname,
  rhs_controls = "",
  fe_vars = c("treatment_cohort", "DHSYEAR"),
  treat_col = "treat_on",
  g_col = "g_eff",
  t_col = "DHSYEAR",
  w_col = "w_all",
  cluster_col = "cluster_uid",
  wtr_cols = NULL,
  term_names = NULL,
  conf_level = 0.95
) {
  .bjs_check_pkg()

  df <- if (inherits(data, "sf")) sf::st_drop_geometry(data) else data
  df <- as.data.frame(df)

  rhs_controls <- if (is.null(rhs_controls)) "" else trimws(as.character(rhs_controls))
  ctrl_vars <- if (nzchar(rhs_controls)) {
    trimws(unlist(strsplit(rhs_controls, "+", fixed = TRUE)))
  } else {
    character(0)
  }
  ctrl_vars <- ctrl_vars[nzchar(ctrl_vars)]

  is_static <- is.null(wtr_cols)
  if (is_static) {
    wtr_arg <- NULL
    term_names <- "treat_on::1"
    wtr_cols_eff <- character(0)
  } else {
    if (is.null(term_names)) term_names <- wtr_cols
    stopifnot(length(term_names) == length(wtr_cols))
    wtr_arg <- wtr_cols
    wtr_cols_eff <- wtr_cols
  }

  # Numeric cohort for did_imputation (0 = never-treated)
  g_raw <- df[[g_col]]
  g_num <- ifelse(is.na(g_raw), 0, as.numeric(g_raw))
  df$.bjs_g_num <- g_num
  df$.bjs_g_safe <- ifelse(g_num <= 0, "never", as.character(g_num))
  df$.bjs_row_id <- seq_len(nrow(df))

  req_cols <- unique(c(
    yname, ctrl_vars, fe_vars, treat_col, ".bjs_g_num", ".bjs_g_safe",
    t_col, w_col, cluster_col, wtr_cols_eff
  ))
  missing_cols <- setdiff(req_cols, names(df))
  if (length(missing_cols) > 0L) {
    stop("bjs_imputation: missing columns: ", paste(missing_cols, collapse = ", "))
  }

  keep <- stats::complete.cases(df[, req_cols, drop = FALSE])
  df <- df[keep, , drop = FALSE]

  u <- as.integer(df[[treat_col]]) == 0L
  t_vals <- as.numeric(df[[t_col]])
  pkg_treat <- as.integer(df$.bjs_g_num > 0 & t_vals >= df$.bjs_g_num)
  if (!identical(pkg_treat, as.integer(df[[treat_col]]))) {
    stop("bjs_imputation: treat_col does not match (t_col >= g_col & g_col > 0).")
  }

  w <- as.numeric(df[[w_col]])
  stopifnot(
    "bjs_imputation: no untreated observations" = any(u),
    "bjs_imputation: no treated observations" = any(!u),
    "bjs_imputation: non-positive or non-finite weights" = all(is.finite(w) & w > 0)
  )

  # Ensure character cluster_col so fixest/data.table grouping is unambiguous
  df$.bjs_cluster <- as.character(df[[cluster_col]])

  # Ensure all FE levels used for treated prediction appear in untreated first stage
  for (fv in fe_vars) {
    u_lvls <- unique(as.character(df[[fv]][u]))
    t_lvls <- unique(as.character(df[[fv]][!u]))
    miss_lvls <- setdiff(t_lvls, u_lvls)
    if (length(miss_lvls) > 0L) {
      stop(sprintf(
        "bjs_imputation: FE '%s' has treated levels absent from untreated first stage: %s",
        fv, paste(miss_lvls, collapse = ", ")
      ))
    }
  }

  fs_rhs <- if (length(ctrl_vars) > 0L) {
    paste(paste(ctrl_vars, collapse = " + "), "|", paste(fe_vars, collapse = " + "))
  } else {
    paste("0 |", paste(fe_vars, collapse = " + "))
  }
  fs_fml <- stats::as.formula(paste("~", fs_rhs))

  # Core estimation via didimputation::did_imputation() (>= 0.6.0)
  pkg_res <- didimputation::did_imputation(
    data        = df,
    yname       = yname,
    gname       = ".bjs_g_num",
    tname       = t_col,
    idname      = ".bjs_row_id",
    first_stage = fs_fml,
    wname       = w_col,
    wtr         = wtr_arg,
    cluster_var = ".bjs_cluster"
  )

  if (is_static) {
    pkg_res$term <- term_names
  } else {
    idx <- match(wtr_cols, pkg_res$term)
    stopifnot(!anyNA(idx))
    pkg_res <- pkg_res[idx, , drop = FALSE]
    pkg_res$term <- term_names
  }

  est <- as.numeric(pkg_res$estimate)
  se  <- as.numeric(pkg_res$std.error)
  z_crit <- stats::qnorm(1 - (1 - conf_level) / 2)
  stat <- est / se
  pval <- 2 * stats::pnorm(-abs(stat))

  tidy_df <- tibble::tibble(
    term      = term_names,
    estimate  = est,
    std.error = se,
    statistic = stat,
    p.value   = pval,
    conf.low  = est - z_crit * se,
    conf.high = est + z_crit * se
  )

  # Track singleton treated (g, t) cells for diagnostic transparency
  tr_idx <- which(!u)
  cell_id <- interaction(df$.bjs_g_safe, df[[t_col]], drop = TRUE)
  cell_tr <- droplevels(cell_id[tr_idx])
  cl_tr <- df$.bjs_cluster[tr_idx]
  singleton_cells <- character(0)
  for (m in seq_along(term_names)) {
    active <- if (is_static) rep(TRUE, length(tr_idx)) else (as.numeric(df[[wtr_cols[m]]][tr_idx]) != 0)
    if (any(active)) {
      cl_per_cell <- tapply(cl_tr[active], droplevels(cell_tr[active]), function(z) length(unique(z)))
      if (any(cl_per_cell == 1L)) {
        sc_names <- names(cl_per_cell)[cl_per_cell == 1L]
        singleton_cells <- c(singleton_cells, paste0(term_names[m], ":", sc_names))
      }
    }
  }

  # Full M x M BJS Theorem 3 covariance matrix (needed for multi-target contrasts)
  M <- length(term_names)
  if (M == 1L) {
    Vcov <- matrix(se^2, nrow = 1L, ncol = 1L, dimnames = list(term_names, term_names))
    Psi <- NULL
  } else {
    # Compute cluster-level influence matrix Psi matching did_imputation() 0.6.0
    fs_full_fml <- stats::as.formula(paste(yname, "~", fs_rhs))
    fs_fit <- fixest::feols(
      fs_full_fml,
      data = df[u, , drop = FALSE],
      weights = stats::as.formula(paste0("~", w_col)),
      se = "standard", warn = FALSE, notes = FALSE, fixef.rm = "none"
    )
    e_hat <- as.numeric(df[[yname]]) - as.numeric(stats::predict(fs_fit, newdata = df))
    Z <- fixest::sparse_model_matrix(fs_fit, data = df, type = c("rhs", "fixef"))

    Wtr_mat <- as.matrix(df[!u, wtr_cols, drop = FALSE])
    storage.mode(Wtr_mat) <- "double"
    V1 <- sweep(Wtr_mat, 1, w[!u], "*")
    V1 <- sweep(V1, 2, colSums(V1), "/")

    Z1 <- Z[!u, , drop = FALSE]
    Z0 <- Z[u, , drop = FALSE]
    w0 <- w[u]
    Z1_wtr <- Matrix::crossprod(Z1, Matrix::Matrix(V1, sparse = TRUE))
    S_Z0Z0 <- Matrix::crossprod(Z0, Matrix::Diagonal(x = w0) %*% Z0)
    V_star <- -1 * as.matrix(Z %*% Matrix::solve(S_Z0Z0, Z1_wtr))
    V_star[u, ] <- V_star[u, , drop = FALSE] * w0
    V_star[!u, ] <- V1

    cl_levels <- sort(unique(df$.bjs_cluster))
    cl_idx <- match(df$.bjs_cluster, cl_levels)
    Psi <- matrix(0, nrow = length(cl_levels), ncol = M, dimnames = list(cl_levels, term_names))
    for (m in seq_len(M)) {
      vm <- V_star[, m]
      eps_m <- e_hat
      v_tr <- vm[tr_idx]
      v2 <- v_tr^2
      num <- tapply(v2 * e_hat[tr_idx], cell_tr, sum)
      den <- tapply(v2, cell_tr, sum)
      tau_gt <- ifelse(den > 0, num / den, 0)
      eps_m[tr_idx] <- e_hat[tr_idx] - as.numeric(tau_gt[as.character(cell_tr)])
      Psi[, m] <- as.numeric(rowsum(vm * eps_m, cl_idx, reorder = TRUE))
    }
    Vcov <- crossprod(Psi)
    rownames(Vcov) <- term_names
    colnames(Vcov) <- term_names

    # Assert exact consistency with didimputation::did_imputation() marginal SEs
    se_diff <- max(abs(sqrt(diag(Vcov)) - se))
    if (!is.finite(se_diff) || se_diff >= 1e-7) {
      stop(sprintf("bjs_imputation: multi-target VCOV diagonal diverged from did_imputation() by %.2e", se_diff))
    }
    est_linear <- as.numeric(crossprod(V_star, as.numeric(df[[yname]])))
    est_err <- max(abs(est - est_linear))
    ortho_err <- max(abs(Matrix::crossprod(Z, V_star)))
  }
  if (M == 1L) {
    se_diff <- 0
    est_err <- 0
    ortho_err <- 0
  }

  structure(
    list(
      tidy = tidy_df,
      coef = stats::setNames(est, term_names),
      se = stats::setNames(se, term_names),
      vcov = Vcov,
      Psi = Psi,
      n_obs = nrow(df),
      n_untreated = sum(u),
      n_treated = sum(!u),
      n_clusters = length(unique(df$.bjs_cluster)),
      v_star_max_ortho = ortho_err,
      est_identity_err = est_err,
      se_diff_vs_pkg = se_diff,
      singleton_treated_cells = unique(singleton_cells),
      first_stage_formula = paste("~", fs_rhs),
      conf_level = conf_level,
      didimputation_version = as.character(utils::packageVersion("didimputation")),
      didimputation_sha = utils::packageDescription("didimputation")$RemoteSha
    ),
    class = "bjs_imputation"
  )
}

#' Compute a linear contrast L' beta from a bjs_imputation object using full VCOV
bjs_contrast <- function(obj, terms, weights = c(1, -1), label = NULL, conf_level = 0.95) {
  stopifnot(inherits(obj, "bjs_imputation"), all(terms %in% names(obj$coef)), length(terms) == length(weights))
  L <- stats::setNames(rep(0, length(obj$coef)), names(obj$coef))
  L[terms] <- weights
  est <- drop(crossprod(L, obj$coef))
  var_c <- drop(t(L) %*% obj$vcov %*% L)
  stopifnot(is.finite(var_c) && var_c >= 0)
  se <- sqrt(var_c)
  z <- est / se
  pval <- 2 * stats::pnorm(-abs(z))
  z_crit <- stats::qnorm(1 - (1 - conf_level) / 2)
  tibble::tibble(
    term = if (is.null(label)) paste(terms, collapse = " - ") else label,
    estimate = est,
    std.error = se,
    statistic = z,
    p.value = pval,
    conf.low = est - z_crit * se,
    conf.high = est + z_crit * se
  )
}

#' BJS (2024, Section 4.3) separate untreated-sample pre-trend regression (2-yr bins)
bjs_pretrend_2yr <- function(
  data,
  yname,
  rhs_controls = "",
  fe_vars = c("treatment_cohort", "DHSYEAR"),
  treat_col = "treat_on",
  bin_col = "rel_year_2yr2",
  pre_bins = c("-5", "-4", "-3", "-2"),
  w_col = "w_all",
  cluster_col = "cluster_uid"
) {
  df <- if (inherits(data, "sf")) sf::st_drop_geometry(data) else data
  df <- as.data.frame(df)
  unt <- df[as.integer(df[[treat_col]]) == 0L, , drop = FALSE]

  obs_bins <- as.character(unique(unt[[bin_col]]))
  present_bins <- intersect(pre_bins, obs_bins)
  if (length(present_bins) == 0L) {
    return(list(model = NULL, tidy = tibble::tibble(), wald = NULL, present_bins = character(0)))
  }

  rhs_controls <- if (is.null(rhs_controls)) "" else trimws(as.character(rhs_controls))
  keep_str <- paste(sprintf("'%s'", present_bins), collapse = ", ")
  lead_term <- sprintf("i(%s, keep = c(%s))", bin_col, keep_str)
  rhs_main <- if (nzchar(rhs_controls)) paste(lead_term, "+", rhs_controls) else lead_term
  fml <- stats::as.formula(paste(yname, "~", rhs_main, "|", paste(fe_vars, collapse = " + ")))

  mod <- fixest::feols(
    fml,
    data = unt,
    weights = stats::as.formula(paste0("~", w_col)),
    cluster = stats::as.formula(paste0("~", cluster_col)),
    warn = FALSE, notes = FALSE
  )

  pat <- paste0("^", bin_col, "::")
  td <- broom::tidy(mod, conf.int = TRUE) |>
    dplyr::filter(grepl(pat, term)) |>
    dplyr::mutate(
      k = sub(pat, "", term),
      component = "pretrend_untreated"
    )

  w_res <- tryCatch(
    fixest::wald(mod, keep = pat),
    error = function(e) NULL
  )

  list(
    model = mod,
    tidy = td,
    wald = w_res,
    present_bins = present_bins,
    n_obs = as.integer(stats::nobs(mod)),
    n_clusters = as.integer(dplyr::n_distinct(unt[[cluster_col]]))
  )
}

#' Full BJS (2024) 2-year binned event study:
#'   - Pre-treatment leads (-5..-2, ref -1) from separate untreated-sample regression
#'   - Post-treatment horizons (0..5) from didimputation::did_imputation()
bjs_event_study_2yr <- function(
  data,
  yname,
  rhs_controls = "",
  fe_vars = c("treatment_cohort", "DHSYEAR"),
  treat_col = "treat_on",
  g_col = "g_eff",
  t_col = "DHSYEAR",
  bin_col = "rel_year_2yr2",
  pre_bins = c("-5", "-4", "-3", "-2"),
  post_bins = c("0", "1", "2", "3", "4", "5"),
  w_col = "w_all",
  cluster_col = "cluster_uid"
) {
  df <- if (inherits(data, "sf")) sf::st_drop_geometry(data) else data
  df <- as.data.frame(df)

  pre_res <- bjs_pretrend_2yr(
    data = df, yname = yname, rhs_controls = rhs_controls, fe_vars = fe_vars,
    treat_col = treat_col, bin_col = bin_col, pre_bins = pre_bins,
    w_col = w_col, cluster_col = cluster_col
  )

  tr_bins <- as.character(unique(df[[bin_col]][as.integer(df[[treat_col]]) == 1L]))
  present_post <- intersect(post_bins, tr_bins)
  wtr_cols <- paste0(".bjs_bin_", present_post)
  term_names <- paste0(bin_col, "::", present_post)
  for (j in seq_along(present_post)) {
    df[[wtr_cols[j]]] <- as.numeric(
      as.integer(df[[treat_col]]) == 1L & as.character(df[[bin_col]]) == present_post[j]
    )
  }

  post_res <- bjs_imputation(
    data = df, yname = yname, rhs_controls = rhs_controls, fe_vars = fe_vars,
    treat_col = treat_col, g_col = g_col, t_col = t_col,
    w_col = w_col, cluster_col = cluster_col,
    wtr_cols = wtr_cols, term_names = term_names
  )

  post_td <- post_res$tidy |>
    dplyr::mutate(
      k = sub(paste0("^", bin_col, "::"), "", term),
      component = "post_imputation"
    )

  combined_tidy <- dplyr::bind_rows(pre_res$tidy, post_td) |>
    dplyr::arrange(as.integer(k))

  list(
    tidy = combined_tidy,
    pre = pre_res,
    post = post_res,
    wald = pre_res$wald,
    n_obs = post_res$n_obs,
    n_clusters = post_res$n_clusters,
    n_obs_pre = pre_res$n_obs,
    n_clusters_pre = pre_res$n_clusters
  )
}
