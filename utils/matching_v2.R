# =====================================================================
# matching_v2.R — PAP-compliant two-step genetic matching, transparent
# implementation (replaces the broken GenMatch()/matchit() two-step).
#
# Step 1 (weight optimization): genoud searches over the covariate
#   weights w to minimize max_j |SMD_j| on the 1:1 matched sample
#   (no replacement), operationalizing the preregistered balance
#   target max |SMD| <= 0.10 (PAP, "Matching" section).
#
# Step 2 (matching): greedy 1:1 nearest-neighbor assignment without
#   replacement (treated units processed in data order, as in the
#   original Matching::Match / matchit procedure), on the weighted
#   generalized Mahalanobis distance d(i,j)^2 = sum_k w_k (x_ik - x_jk)^2,
#   under a distance-level caliper of 0.25 x SD(all treated-control pair
#   distances) — the reading of the preregistered "caliper set at 0.25
#   standard deviations of the Mahalanobis distance" that keeps all
#   treated units matchable. The caliper is widened (the PAP's prescribed
#   remedy) if the resulting max |SMD| still exceeds 0.10.
#   (Matching::Match's built-in caliper is per-covariate and was found to
#   drop ~2/3 of treated units for any weights — do not use it here.)
#
# All runs are seeded and deterministic; weights, seed, tuning and balance
# are recorded in data/derived/matching_result_<year>.rds.
# =====================================================================

MATCHING_V2_SPEC <- "genetic_optimized_v2"

# Weighted generalized Mahalanobis distances, treated x control
matching_v2_dist <- function(X, w, tr_idx, ct_idx) {
  Y <- sweep(as.matrix(X), 2, sqrt(w), `*`)
  Yt <- Y[tr_idx, , drop = FALSE]
  Yc <- Y[ct_idx, , drop = FALSE]
  d2 <- outer(rowSums(Yt^2), rowSums(Yc^2), "+") - 2 * tcrossprod(Yt, Yc)
  sqrt(pmax(d2, 0))
}

# Greedy 1:1 assignment (nearest feasible, treated in given order).
# `feas` is a treated x control logical matrix of allowed pairs.
# Returns control column indices per treated, or NULL if some treated
# unit has no feasible control left.
matching_v2_greedy <- function(d, feas) {
  nt <- nrow(d)
  avail <- feas
  ctrl <- integer(nt)
  for (i in seq_len(nt)) {
    cand <- which(avail[i, ])
    if (length(cand) == 0L) {
      return(NULL)
    }
    j <- cand[which.min(d[i, cand])]
    ctrl[i] <- j
    avail[, j] <- FALSE
  }
  ctrl
}

# SMDs of the matched sample; denominator = SD of the treated group in
# the eligible sample (cobalt's convention for the ATT, matching the
# balance tables previously produced with bal.tab()).
matching_v2_smd <- function(X, tr_idx, it, ic) {
  Xt <- as.matrix(X)[tr_idx, , drop = FALSE]
  Xm <- as.matrix(X)[tr_idx[it], , drop = FALSE]
  Xc <- as.matrix(X)[ic, , drop = FALSE]
  den <- apply(Xt, 2, sd, na.rm = TRUE)
  (colMeans(Xm) - colMeans(Xc)) / den
}

# Fitness for the genetic search: max |SMD| of the unconstrained greedy
# 1:1 match (identical to the final procedure minus the caliper).
matching_v2_fitness <- function(w, X, tr_idx, ct_idx, n_treated) {
  bad <- 10 # penalty: worse than any achievable max|SMD|
  if (any(w <= 0)) {
    return(bad)
  }
  d <- matching_v2_dist(X, w, tr_idx, ct_idx)
  ctrl <- matching_v2_greedy(d, matrix(TRUE, nrow(d), ncol(d)))
  if (is.null(ctrl)) {
    return(bad)
  }
  max(abs(matching_v2_smd(X, tr_idx, seq_len(n_treated), ct_idx[ctrl])))
}

# Final greedy assignment under the distance caliper; widens the caliper
# (PAP's prescribed remedy) if some treated unit has no feasible control.
matching_v2_assign <- function(X, w, tr_idx, ct_idx, caliper_factor) {
  d <- matching_v2_dist(X, w, tr_idx, ct_idx)
  cth <- caliper_factor * stats::sd(d)
  feas <- d <= cth
  widen <- 1
  while (any(rowSums(feas) == 0L)) {
    widen <- widen * 1.5
    cth <- caliper_factor * widen * stats::sd(d)
    feas <- d <= cth
  }
  ctrl <- matching_v2_greedy(d, feas)
  list(
    ctrl_col = ctrl,
    caliper_threshold = cth,
    caliper_widen = widen
  )
}

matching_v2_versions <- function() {
  list(
    Matching = as.character(utils::packageVersion("Matching")),
    rgenoud = as.character(utils::packageVersion("rgenoud")),
    clue = as.character(utils::packageVersion("clue")),
    R = paste(R.version$major, R.version$minor, sep = ".")
  )
}

#' Run the full matching pipeline for one survey year
#' @param dat data frame (hr_<year>_final), with GROUP and covariates
#' @param matching_variables character vector of covariate names
#' @param seed integer RNG seed for the genetic search
#' @param pop.size, max.generations, wait.generations genoud tuning
#' @param caliper_factor caliper in SD units of the weighted distance
#' @param cache_dir directory for the cached products (default: main design)
#' @param file_suffix suffix appended to cache file names, e.g. "_5km" for
#'   the buffer robustness arms
#' @param overwrite list(gen=, match=): recompute the weight optimization
#'   and/or the final assignment
#' @return NULL if the year cannot be matched; otherwise a summary tibble
#'   (side effects: writes gen_weights_<year><suffix>.rds,
#'   matching_result_<year><suffix>.rds and data_matched_<year><suffix>.rds)
run_matching_year_v2 <- function(
  year,
  dat,
  matching_variables,
  seed = 20260301 + year,
  pop.size = 200,
  max.generations = 50,
  wait.generations = 5,
  caliper_factor = 0.25,
  cache_dir = "data/derived",
  file_suffix = "",
  overwrite = list(gen = FALSE, match = FALSE)
) {
  cat("\n=== Matching v2", year, "===\n")
  dat_m <- dat |>
    dplyr::filter(GROUP %in% c("Treatment", "Control")) |>
    dplyr::mutate(treatment = if_else(GROUP == "Treatment", 1L, 0L)) |>
    tidyr::drop_na(all_of(matching_variables))

  n_total <- nrow(dat)
  n_filt <- nrow(dat_m)
  n_treat <- sum(dat_m$treatment == 1L)
  n_ctrl <- sum(dat_m$treatment == 0L)
  cat(glue::glue(
    ">> N total={n_total}, eligible={n_filt}; ",
    "Traités={n_treat}, Contrôles={n_ctrl}\n"
  ))
  if (n_filt < 5L) {
    warning(glue::glue("Année {year}: données insuffisantes — on saute."))
    return(NULL)
  }

  gen_path <- file.path(
    cache_dir,
    glue::glue("gen_weights_{year}{file_suffix}.rds")
  )
  match_path <- file.path(
    cache_dir,
    glue::glue("matching_result_{year}{file_suffix}.rds")
  )
  matched_out_path <- file.path(
    cache_dir,
    glue::glue("data_matched_{year}{file_suffix}.rds")
  )

  tr_idx <- which(dat_m$treatment == 1L)
  ct_idx <- which(dat_m$treatment == 0L)
  X <- as.matrix(dat_m[matching_variables])

  # Step 1: weight optimization (cached separately — it is by far the
  # most expensive step and its result does not depend on the caliper)
  if (file.exists(gen_path) && !isTRUE(overwrite$gen)) {
    cat(">> poids: cache trouvé -> lecture\n")
    w_star <- readRDS(gen_path)
  } else {
    cat(">> optimisation des poids (genoud)...\n")
    set.seed(seed)
    t0 <- Sys.time()
    out <- rgenoud::genoud(
      matching_v2_fitness,
      nvars = length(matching_variables),
      X = X,
      tr_idx = tr_idx,
      ct_idx = ct_idx,
      n_treated = n_treat,
      pop.size = pop.size,
      max.generations = max.generations,
      wait.generations = wait.generations,
      Domains = cbind(
        rep(0.01, length(matching_variables)),
        rep(1000, length(matching_variables))
      ),
      print.level = 1,
      max = FALSE
    )
    t_opt <- as.numeric(difftime(Sys.time(), t0, units = "mins"))
    w_star <- out$par
    saveRDS(w_star, gen_path)
    cat(glue::glue(
      ">> genoud: {round(t_opt,1)} min, max|SMD| (greedy) = ",
      "{round(out$value,4)}\n"
    ))
  }

  # Step 2: final assignment under the distance caliper.
  # Remède préenregistré (PAP) : si le max |SMD| dépasse 0.1, on élargit
  # le caliper jusqu'à l'atteindre.
  need_match <- isTRUE(overwrite$match) || !file.exists(match_path)
  if (need_match) {
    smd_before <- matching_v2_smd(X, tr_idx, seq_along(tr_idx), ct_idx)
    factor <- caliper_factor
    repeat {
      a <- matching_v2_assign(X, w_star, tr_idx, ct_idx, factor)
      if (is.null(a$ctrl_col)) {
        # Remède PAP : caliper trop serré pour compléter l'assignation
        # gloutonne (pools de contrôles épuisés — covariables au niveau
        # grappe, lignes de traités identiques) — élargir et réessayer.
        cat(glue::glue(
          ">> caliper (facteur {round(factor,3)}) : assignation gloutonne ",
          "incomplète -> élargissement\n"
        ))
        factor <- factor * 1.5
        if (factor > caliper_factor * 10) {
          stop(
            "matching_v2 : aucune assignation complète même au caliper maximal"
          )
        }
        next
      }
      smd_after <- matching_v2_smd(
        X,
        tr_idx,
        seq_along(tr_idx),
        ct_idx[a$ctrl_col]
      )
      cat(glue::glue(
        ">> caliper (facteur {round(factor,3)}) = ",
        "{round(a$caliper_threshold,2)}; max|SMD| = ",
        "{round(max(abs(smd_after)),4)}\n"
      ))
      if (max(abs(smd_after)) <= 0.1 || factor > caliper_factor * 10) {
        break
      }
      factor <- factor * 1.5
    }

    # cobalt-format balance table for the document
    w_vec <- numeric(nrow(dat_m))
    w_vec[tr_idx] <- 1
    w_vec[ct_idx[a$ctrl_col]] <- 1
    bt <- cobalt::bal.tab(
      as.data.frame(X),
      treat = dat_m$treatment,
      weights = w_vec,
      un = TRUE,
      abs = TRUE,
      m.threshold = 0.1,
      s.d.denom = "treated"
    )

    matched <- dat_m[c(tr_idx, sort(ct_idx[a$ctrl_col])), ]
    matched$weights <- 1

    res <- list(
      weights = w_star,
      balance = bt,
      meta = list(
        spec_version = MATCHING_V2_SPEC,
        seed = seed,
        year = year,
        matching_variables = matching_variables,
        tuning = list(
          pop.size = pop.size,
          max.generations = max.generations,
          wait.generations = wait.generations
        ),
        caliper_factor = factor,
        caliper_threshold = a$caliper_threshold,
        caliper_widen = a$caliper_widen,
        n_total = n_total,
        n_eligible = n_filt,
        n_treated = n_treat,
        n_control = n_ctrl,
        n_matched = nrow(matched),
        smd_before = setNames(as.vector(smd_before), matching_variables),
        smd_after = setNames(as.vector(smd_after), matching_variables),
        max_smd_after = max(abs(smd_after)),
        package_versions = matching_v2_versions()
      ),
      pair_index_treated = tr_idx,
      pair_index_control = ct_idx[a$ctrl_col]
    )
    saveRDS(res, match_path)
    saveRDS(matched, matched_out_path)
    cat(glue::glue(
      ">> N appariés = {nrow(matched)}; max|SMD| = ",
      "{round(max(abs(smd_after)),4)} ",
      "(écrit: {matched_out_path})\n"
    ))
  } else {
    res <- readRDS(match_path)
  }

  tibble::tibble(
    Année = year,
    'Total des observations' = n_total,
    'Après filtre/NA' = n_filt,
    Traités = n_treat,
    Contrôles = n_ctrl,
    'N appariés' = res$meta$n_matched
  )
}
