# =====================================================================
# jde_test_matched_weights.R — lightweight regression test for
# utils/jde_matched_weights.R (Assignment B3 correction: the calibrated
# control weights must be assigned positionally, elementwise to the
# control rows, not through ifelse()).
#
# Run with: Rscript --vanilla utils/jde_test_matched_weights.R
#
# The test sources the loader into a private environment, overrides
# jde_matching_arms() to point at synthetic data in a temporary directory
# (no production data files are read or written), and exercises the
# "approx_calibrated" specification with TREATED AND CONTROL ROWS
# INTERLEAVED in the matched frame:
#   case 1: original weights violate the band -> solver path;
#   case 2: original weights already satisfy the band -> exact-keep path.
# Assertions (recomputed from the RETURNED dataset, not the solver
# diagnostics): elementwise correspondence of the returned control w_all
# with an independent solver run on the same inputs; w_all == w_svy *
# weights for every row; treated combined weights unchanged; total control
# weight preserved; |SMD| <= 0.1 recomputed from the returned weights;
# ESS recomputed from the returned weights.
# =====================================================================

suppressMessages(library(dplyr))

e <- new.env(parent = globalenv())
sys.source("utils/jde_matched_weights.R", envir = e)

tmp <- file.path(tempdir(), "jde_test_matched_weights")
dir.create(tmp, showWarnings = FALSE, recursive = TRUE)

MV <- e$JDE_MATCHING_VARIABLES

make_synth <- function(ctrl_x) {
  # clusters: c1 treated, c2 treated, c3 control (first covariate = ctrl_x),
  # c4 control; 3 households each; unequal base survey weights (2e6 in c3,
  # 1e6 elsewhere). Five covariates (the solver is built for K = 5): the
  # first drives the calibration; for the other four the control clusters
  # sit exactly at the treated mean, so those constraints are always met.
  cl_x <- list(
    `1` = c(9, 2, 1, 10, 100),
    `2` = c(11, 4, 3, 20, 300),
    `3` = c(ctrl_x, 3, 2, 15, 200),
    `4` = c(12, 3, 2, 15, 200)
  )
  hh <- function(cl, w) {
    data.frame(
      DHSYEAR = 2001,
      hv001 = cl,
      hv002 = 1:3,
      hv005 = w,
      GROUP = if (cl <= 2) "Treatment" else "Control"
    )
  }
  hr <- rbind(hh(1, 1e6), hh(3, 2e6), hh(2, 1e6), hh(4, 1e6))
  for (k in seq_along(MV)) {
    hr[[MV[k]]] <- vapply(
      hr$hv001,
      function(cl) cl_x[[as.character(cl)]][k],
      numeric(1)
    )
  }
  hr$weights <- 1

  # interleaved matched frame: t,k,t,k,...
  tr_idx <- which(hr$GROUP == "Treatment")
  ct_idx <- which(hr$GROUP == "Control")
  dm <- hr[as.vector(rbind(tr_idx, ct_idx)), ]
  dm
}

run_case <- function(label, ctrl_x, expect_solver) {
  dm <- make_synth(ctrl_x)
  hr <- dm # here the eligible frame equals the matched frame
  p <- file.path(tmp, "data_matched_2001.rds")
  saveRDS(dm, p)

  e$jde_matching_arms <- function() {
    list(
      `10km` = list(
        cache_dir = tmp,
        suffix = "",
        load_hr = function(yr) hr
      )
    )
  }
  out <- e$jde_matched_weights(2001, "10km", "approx_calibrated")
  d <- attr(out, "cal_diagnostics")

  stopifnot(
    (d$feasible_original && !expect_solver) ||
      (!d$feasible_original && expect_solver)
  )

  tr <- out$GROUP == "Treatment"
  # elementwise correspondence with an independent solver run on the same
  # inputs, matched by household key (not by position)
  key <- function(d) paste(d$DHSYEAR, d$hv001, d$hv002, sep = "_")
  q <- (as.numeric(dm$hv005) / 1e6 * as.numeric(dm$weights))[!tr]
  Xc <- as.matrix(dm[!tr, MV])
  Xt <- as.matrix(dm[tr, MV])
  targets <- as.vector(colSums(Xt * out$w_all[tr]) / sum(out$w_all[tr]))
  el_tr <- hr[hr$GROUP == "Treatment", MV]
  den <- apply(as.matrix(el_tr), 2, sd)
  w_ref <- e$entropy_balance_approx(q, Xc, targets, den, tol = 0.1)$w
  j <- inner_join(
    data.frame(k = key(out)[!tr], w_loader = out$w_all[!tr]),
    data.frame(k = key(dm)[!tr], w_solver = w_ref),
    by = "k"
  )
  elementwise <- max(abs(j$w_loader - j$w_solver))

  # invariants recomputed from the returned dataset
  inv_prod <- max(abs(out$w_all - out$w_svy * out$weights))
  tr_unchanged <- max(abs(
    out$w_all[tr] -
      (as.numeric(dm$hv005)[tr] / 1e6) * as.numeric(dm$weights)[tr]
  ))
  rel_tot <- abs(sum(out$w_all[!tr]) - sum(q)) / sum(q)
  m_t <- sum(Xt[, 1] * out$w_all[tr]) / sum(out$w_all[tr])
  m_c <- sum(Xc[, 1] * out$w_all[!tr]) / sum(out$w_all[!tr])
  smd <- (m_t - m_c) / den[1]
  ess_hh <- sum(out$w_all[!tr])^2 / sum(out$w_all[!tr]^2)
  ess_chk <- sum(w_ref)^2 / sum(w_ref^2)

  cat(sprintf(
    "[%s] solver=%s | elementwise max|diff|=%.3e | w_all==w_svy*weights: %.3e | treated unchanged: %.3e | total ctrl rel diff: %.3e | SMD=%.4f | ESS %.3f vs %.3f\n",
    label,
    d$feasible_original,
    elementwise,
    inv_prod,
    tr_unchanged,
    rel_tot,
    smd,
    ess_hh,
    ess_chk
  ))
  stopifnot(
    elementwise <= 1e-12,
    inv_prod == 0,
    tr_unchanged == 0,
    rel_tot <= 1e-9,
    abs(smd) <= 0.1 + 1e-6,
    abs(ess_hh - ess_chk) <= 1e-9
  )
}

# case 1: control mean (3*2*8 + 3*1*12)/9 = 9.33 vs target 10 -> band
# violated -> solver path
run_case("case1 solver", 8, expect_solver = TRUE)
# case 2: control mean (3*2*9 + 3*1*12)/9 = 10 = target -> within the band
# -> kept exactly
run_case("case2 kept", 9, expect_solver = FALSE)

unlink(tmp, recursive = TRUE)
cat("ALL REGRESSION TESTS PASSED\n")
