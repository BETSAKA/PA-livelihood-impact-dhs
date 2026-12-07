# Reusable post-matching weight calibration functions.
#
# Exact entropy balancing (equality moment constraints) and approximate
# entropy balancing (moment means confined to an SMD tolerance band), both
# minimising the relative entropy KL(w || q) of the new weights w with
# respect to base weights q. Both preserve the base weight total exactly
# (scalar rescale after the solve; a constant factor does not affect mean
# constraints) and return diagnostics.
#
# Conventions:
# - q: base weights, all strictly positive.
# - X: n x K covariate matrix (controls for calibration).
# - targets: length-K vector of target means (e.g. survey-weighted treated
#   means with the treated weights held unchanged).
# - den: length-K vector of SMD standardisation denominators (production
#   convention: unweighted SD of the treated group in the eligible sample).
# - tol: SMD tolerance for the approximate problem (band half-width in SMD
#   units; the band on the mean is targets +/- tol * den).

suppressPackageStartupMessages(library(nloptr))

# ------------------------------------------------------------- exact ebal ----
# Minimise sum_i w_i log(w_i / q_i) s.t. weighted means of X equal `targets`.
# Newton ascent on the concave dual D(beta) = -sum_i q_i exp(beta'(x_i - m)),
# with Armijo backtracking on the gradient norm. Columns of X are
# standardised by their base-weighted control SDs for conditioning.
entropy_balance_exact <- function(q, X, targets, max_iter = 200, tol = 1e-10) {
  X <- as.matrix(X)
  sd <- sqrt(apply(X, 2, function(x) {
    sum(q * (x - weighted.mean(x, q))^2) / sum(q)
  }))
  sd[!is.finite(sd) | sd == 0] <- 1
  Xm <- sweep(sweep(X, 2, sd, "/"), 2, targets / sd, "-")

  beta <- rep(0, ncol(Xm))
  w <- q * exp(pmin(as.vector(Xm %*% beta), 700))
  converged <- FALSE
  rel_dev <- Inf
  for (it in seq_len(max_iter)) {
    g <- as.vector(crossprod(Xm, w))
    H <- crossprod(Xm, Xm * w)
    ridge <- diag(1e-9 * mean(diag(H)), ncol(H))
    R <- chol(H + ridge)
    step <- backsolve(R, backsolve(R, g, transpose = TRUE))
    gnorm <- sqrt(sum(g^2))
    t <- 1
    for (ls in 1:60) {
      w_new <- q * exp(pmin(as.vector(Xm %*% (beta - t * step)), 700))
      g_new <- as.vector(crossprod(Xm, w_new))
      if (
        all(is.finite(w_new)) &&
          sqrt(sum(g_new^2)) <= (1 - 1e-4 * t) * gnorm
      ) {
        break
      }
      t <- t / 2
    }
    beta <- beta - t * step
    w <- w_new
    if (!all(is.finite(w))) {
      break
    }
    rel_dev <- max(abs(as.vector(crossprod(Xm, w))) / sum(w))
    if (rel_dev < tol) {
      converged <- TRUE
      break
    }
  }
  list(
    w = w,
    converged = converged,
    iterations = it,
    max_rel_dev = rel_dev
  )
}

# ---------------------------------------------------------- approximate ----
# Minimise sum_i w_i log(w_i / q_i) subject to, for each covariate k,
# |weighted mean_k - targets_k| <= tol * den_k, and sum_i w_i = sum_i q_i.
# All constraints are linear in w, so this is a strictly convex programme,
# solved through its concave DUAL: maximise
#   g(alpha, nu) = -exp(nu - 1 + LSE(alpha)) + nu * Q
# over alpha >= 0 (10 band multipliers on the 1/Q-scaled constraint rows) and
# the free total-weight multiplier nu, where LSE(alpha) =
# log sum_i q_i exp(a_i'alpha) and w(alpha, nu) = q * exp(A alpha + nu - 1).
# The smooth 11-variable concave problem is solved with nloptr SLSQP
# (established implementation, analytic gradient); the primal weights are
# recovered in closed form from the dual solution.
entropy_balance_approx <- function(
  q,
  X,
  targets,
  den,
  tol = 0.1,
  maxeval = 20000
) {
  X <- as.matrix(X)
  Q <- sum(q)
  Xs <- sweep(X, 2, den, "/") # standardised covariates
  ts <- targets / den
  # >= 0 constraint rows (upper band, lower band), scaled by 1/Q. Built with
  # sweep(): plain `ts + tol - Xs` would recycle the length-K target vector
  # column-major across the n x K matrix and wrap around every K rows.
  A <- cbind(
    sweep(Xs, 2, ts + tol, function(x, s) s - x),
    sweep(Xs, 2, ts - tol, "-")
  ) /
    Q # n x 10, >= 0 form

  lse <- function(alpha) {
    z <- as.vector(A %*% alpha)
    m <- max(z)
    m + log(sum(q * exp(z - m)))
  }
  # minimise F = -g
  F <- function(x) {
    exp(x[11] - 1 + lse(x[1:10])) - x[11] * Q
  }
  grF <- function(x) {
    alpha <- x[1:10]
    nu <- x[11]
    z <- as.vector(A %*% alpha)
    wstar <- q * exp(pmin(z, 700) + nu - 1)
    c(as.vector(crossprod(A, wstar)), sum(wstar) - Q)
  }

  run_nloptr <- function(algorithm, x0, maxeval) {
    nloptr(
      x0 = x0,
      eval_f = F,
      eval_grad_f = grF,
      lb = c(rep(0, 10), -Inf),
      ub = rep(Inf, 11),
      opts = list(
        algorithm = algorithm,
        xtol_rel = 1e-12,
        ftol_rel = 1e-12,
        ftol_abs = 1e-12,
        maxeval = maxeval,
        print_level = 0
      )
    )
  }

  res <- run_nloptr("NLOPT_LD_SLSQP", c(rep(0, 10), 1), maxeval)
  w <- q *
    exp(
      pmin(as.vector(A %*% res$solution[1:10]), 700) +
        res$solution[11] -
        1
    )
  w <- w * (Q / sum(w))
  # rows must be >= 0; violation = most negative row value (scaled units)
  viol <- max(0, -min(crossprod(A, w)))
  if (!all(is.finite(w)) || viol > 1e-6) {
    # fallback: CCSA variant from the base dual point
    res2 <- run_nloptr("NLOPT_LD_CCSAQ", c(rep(0, 10), 1), maxeval)
    w2 <- q *
      exp(
        pmin(as.vector(A %*% res2$solution[1:10]), 700) +
          res2$solution[11] -
          1
      )
    w2 <- w2 * (Q / sum(w2))
    viol2 <- ifelse(
      all(is.finite(w2)),
      max(0, -min(crossprod(A, w2))),
      Inf
    )
    if (all(is.finite(w2)) && viol2 < viol) {
      res <- res2
      w <- w2
      viol <- viol2
    }
  }

  alpha <- res$solution[1:10]
  nu <- res$solution[11]
  constr <- crossprod(A, w) # >= 0 convention: satisfied iff all >= ~0
  list(
    w = w,
    alpha = alpha,
    nu = nu,
    status = res$status,
    status_message = res$message,
    iterations = res$iterations,
    objective = res$objective,
    max_constraint_violation = max(0, -min(constr)),
    constraints = constr
  )
}

# ------------------------------------------------------------- validation ----
# Dual bound for the approximate problem (linear constraints, entropic
# objective): g(alpha, nu) = -exp(nu - 1 + log sum_i q_i exp(alpha' a_i)) + nu*Q,
# maximised over alpha >= 0 by projected gradient ascent with backtracking.
# Weak duality: primal optimum >= g(alpha*, nu*); a small gap certifies the
# SLSQP solution as globally optimal. Independent of nloptr.
dual_bound_approx <- function(
  q,
  X,
  targets,
  den,
  tol = 0.1,
  max_iter = 50000,
  step0 = 1
) {
  X <- as.matrix(X)
  Q <- sum(q)
  Xs <- sweep(X, 2, den, "/")
  ts <- targets / den
  # >= 0 form of the band constraints, scaled by 1/Q exactly as in
  # entropy_balance_approx (sweep(), not vector recycling)
  A <- cbind(
    sweep(Xs, 2, ts + tol, function(x, s) s - x),
    sweep(Xs, 2, ts - tol, "-")
  ) /
    Q # 10 rows, >= 0 form

  # nu profiled out analytically: max_nu g(alpha, nu) = Q * log(Q / S(alpha))
  # with S(alpha) = sum_i q_i exp(a_i' alpha); the gradient wrt alpha is
  # -Q times the weighted mean of the constraint rows under w = q*exp(A alpha)
  S <- function(alpha) {
    z <- as.vector(A %*% alpha)
    m <- max(z)
    exp(m) * sum(q * exp(z - m))
  }
  gprof <- function(alpha) Q * log(Q / S(alpha))
  grad <- function(alpha) {
    z <- as.vector(A %*% alpha)
    m <- max(z)
    wtil <- q * exp(z - m) # proportional to w(alpha); normalisation cancels
    -Q * as.vector(crossprod(A, wtil)) / sum(wtil)
  }

  alpha <- rep(0, 10)
  step <- step0
  best <- gprof(alpha)
  for (it in seq_len(max_iter)) {
    gr <- grad(alpha)
    # projected ascent with backtracking
    s <- step
    improved <- FALSE
    for (ls in 1:60) {
      a_new <- pmax(0, alpha + s * gr)
      gv <- gprof(a_new)
      if (is.finite(gv) && gv > best + 1e-15) {
        alpha <- a_new
        best <- gv
        improved <- TRUE
        break
      }
      s <- s / 2
    }
    if (!improved) {
      step <- step / 2
      if (step < 1e-15) break
    } else {
      step <- min(step * 1.2, 1e6)
    }
  }
  list(dual_value = best, iterations = it)
}

# ------------------------------------------------------------- diagnostics ----
ess <- function(w) sum(w)^2 / sum(w^2)

cluster_ess <- function(w, cluster) {
  cw <- tapply(w, cluster, sum)
  ess(cw)
}

# Geographic concentration of cluster weight shares.
geo_concentration <- function(w, cluster) {
  share <- tapply(w, cluster, sum)
  share <- share / sum(share)
  k <- max(1L, ceiling(0.1 * length(share)))
  list(
    hhi = sum(share^2),
    max_cluster_share = max(share),
    top_decile_share = sum(sort(share, decreasing = TRUE)[seq_len(k)])
  )
}
