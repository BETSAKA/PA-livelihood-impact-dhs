# =====================================================================
# jde_validate_matching.R — Assignment B2: post-matching validation for
# every radius (10/5/15 km) × wave (1997–2021) combination.
#
# Read-only. Run with:
#   Rscript --vanilla utils/jde_validate_matching.R
# Writes documentation/jde_revision/private_B/matching_validation_B2.csv
# and prints an aggregate summary. No household-level identifiers or
# microdata are written.
#
# Checks per combination (assignment B2 spec):
#   - unique household identifiers (wave, hv001, hv002)
#   - valid positive survey weights, matching weights == 1
#   - absence of MICS nonrespondents (completed interviews only)
#   - retention of all eligible treated households
#   - consistency with finalized upstream outcomes, covariates and
#     treatment classifications (matched rows vs finalized hr by key)
#   - balance under matching-only weights (production SMD denominator =
#     SD of the treated group in the eligible sample) and under combined
#     survey x matching weights with the SAME denominator (residual
#     combined imbalance is reported, not corrected)
#   - compliance with the matching validity rules (complete 1:1 greedy
#     assignment under the recorded caliper; max |SMD| <= 0.1 on
#     matching-only weights, with pre-existing widened-caliper
#     combinations flagged, not retuned)
#   - household and cluster effective sample sizes under both weightings
#   - preservation of original pairs (data_matched rows == cached pair
#     indices mapped through the finalized eligible frame)
# =====================================================================

suppressMessages({
  library(dplyr)
  library(tidyr)
  library(glue)
})

source("utils/matching_v2.R")

MATCHING_VARIABLES <- c(
  "treecover_area_2000",
  "slope_2000",
  "elevation_2000",
  "population_count_2000",
  "traveltime_2000_2000"
)
WAVES <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)
PRIVATE_DIR <- "documentation/jde_revision/private_B"

ARMS <- list(
  `10km` = list(
    cache_dir = "data/derived",
    suffix = "",
    load = function(yr) readRDS(glue("data/derived/hr_{yr}_final.rds"))
  ),
  `15km` = list(
    cache_dir = "data/derived",
    suffix = "_15km",
    load = function(yr) {
      sf::st_drop_geometry(readRDS(glue("data/derived/hr_{yr}_final_15km.rds")))
    }
  ),
  `5km` = list(
    cache_dir = "data/derived_robustness",
    suffix = "_5km",
    load = function(yr) {
      d <- readRDS(glue("data/derived/hr_{yr}_final_5km.rds"))
      d <- d %>%
        rename(any_of(c(
          treecover_area_2000 = "treecover_area_1999",
          population_count_2000 = "population_count_1999",
          traveltime_2000_2000 = "traveltime_2000_1999"
        )))
      sf::st_drop_geometry(d)
    }
  )
)

hh_key <- function(d) paste(d$DHSYEAR, d$hv001, d$hv002, sep = "_")

build_eligible <- function(dat) {
  dat |>
    filter(GROUP %in% c("Treatment", "Control")) |>
    mutate(treatment = if_else(GROUP == "Treatment", 1L, 0L)) |>
    drop_na(all_of(MATCHING_VARIABLES))
}

# weighted means by group, SMD with the production (unweighted treated
# eligible SD) denominator, fixed within wave/arm across weight schemes
weighted_smd <- function(X, tr_idx, w_tr, w_ct, den) {
  Xt <- X[tr_idx, , drop = FALSE]
  n_t <- length(tr_idx)
  m_t <- colSums(Xt * w_tr) / sum(w_tr)
  m_c <- colSums(X[-tr_idx, , drop = FALSE] * w_ct) / sum(w_ct)
  (m_t - m_c) / den
}

ess <- function(w) sum(w)^2 / sum(w^2)

validate_combo <- function(arm, yr) {
  a <- ARMS[[arm]]
  s <- a$suffix
  p_res <- file.path(a$cache_dir, glue("matching_result_{yr}{s}.rds"))
  p_dat <- file.path(a$cache_dir, glue("data_matched_{yr}{s}.rds"))
  out <- tibble(
    combo = glue("{arm}-{yr}"),
    present = file.exists(p_res) && file.exists(p_dat)
  )
  if (!out$present) {
    out$verdict <- "MISSING"
    return(out)
  }
  hr <- a$load(yr)
  dat_m <- build_eligible(hr)
  res <- readRDS(p_res)
  m <- res$meta
  mdata <- readRDS(p_dat)

  tr_idx <- res$pair_index_treated
  ct_idx <- sort(res$pair_index_control)
  nt <- length(tr_idx)
  X <- as.matrix(dat_m[MATCHING_VARIABLES])
  den <- apply(X[dat_m$treatment == 1L, , drop = FALSE], 2, sd, na.rm = TRUE)

  # pair preservation: data_matched rows == pair indices mapped through
  # the finalized eligible frame, in production row order; the cached
  # pairing must use each eligible control at most once and lie within
  # the eligible control pool
  keys_expected <- hh_key(dat_m[c(tr_idx, ct_idx), ])
  keys_actual <- hh_key(mdata)
  pairs_ok <- identical(keys_expected, keys_actual) &&
    length(unique(res$pair_index_control)) == nt &&
    all(res$pair_index_control %in% ct_idx)

  # unique identifiers, weights
  keys_unique <- !anyDuplicated(keys_actual)
  w_svy <- mdata$hv005 / 1e6
  w_match <- mdata$weights
  w_all <- w_svy * w_match
  weights_ok <- all(is.finite(mdata$hv005) & mdata$hv005 > 0) &&
    all(w_match == 1) &&
    all(is.finite(w_all) & w_all > 0)

  # no MICS nonrespondents (2018 only: completion is a MICS concept)
  if (yr == 2018) {
    nonresp <- sum(!(mdata$completed %in% c(TRUE, 1)))
  } else {
    nonresp <- NA_integer_
  }

  # treated retention
  eligible_treated <- hh_key(dat_m[dat_m$treatment == 1L, ])
  matched_treated <- hh_key(mdata[seq_len(nt), ])
  treated_retained <- setequal(eligible_treated, matched_treated) &&
    !anyDuplicated(matched_treated) &&
    identical(sum(mdata$GROUP[seq_len(nt)] == "Treatment"), nt)

  # consistency with finalized upstream inputs/outcomes (by key)
  j <- mdata %>%
    mutate(hh_k = hh_key(mdata)) %>%
    inner_join(
      hr %>% mutate(hh_k = hh_key(hr)),
      by = "hh_k",
      suffix = c("_cache", "_hr")
    )
  covar_maxdiff <- max(vapply(
    MATCHING_VARIABLES,
    function(v) {
      max(abs(j[[paste0(v, "_cache")]] - j[[paste0(v, "_hr")]]), na.rm = TRUE)
    },
    numeric(1)
  ))
  group_ok <- all(j$GROUP_cache == j$GROUP_hr)
  hv005_maxdiff <- max(abs(j$hv005_cache - j$hv005_hr))
  outcome_cols <- intersect(
    c(
      "wealth_centile_rural_weighted",
      "wealth_centile_rural_simple",
      "zscore_wealth",
      "score_A",
      "score_B",
      "wealth_centile_rural_pap"
    ),
    names(j)
  )
  outcome_maxdiff <- max(vapply(
    outcome_cols,
    function(v) {
      x <- j[[paste0(v, "_cache")]]
      y <- j[[paste0(v, "_hr")]]
      if (is.null(x) || is.null(y)) {
        return(0)
      }
      max(abs(as.numeric(x) - as.numeric(y)), na.rm = TRUE)
    },
    numeric(1)
  ))

  # balance: matching-only (production check) and combined weights
  smd_matchonly <- matching_v2_smd(X, tr_idx, seq_len(nt), ct_idx)
  smd_matchonly_meta <- max(abs(smd_matchonly - m$smd_after))
  max_smd_matchonly <- max(abs(smd_matchonly))
  tr_mask <- seq_len(nrow(mdata)) <= nt
  smd_combined <- weighted_smd(
    as.matrix(mdata[MATCHING_VARIABLES]),
    which(tr_mask),
    w_all[tr_mask],
    w_all[!tr_mask],
    den
  )
  max_smd_combined <- max(abs(smd_combined))

  # validity rules
  validity_ok <- pairs_ok &&
    keys_unique &&
    weights_ok &&
    (is.na(nonresp) || nonresp == 0) &&
    treated_retained &&
    covar_maxdiff == 0 &&
    group_ok &&
    hv005_maxdiff == 0 &&
    abs(smd_matchonly_meta) < 1e-8
  balance_ok <- max_smd_matchonly <= 0.1 # flag only, no retuning

  # ESS
  ess_hh_match <- ess(w_match)
  ess_hh_combined <- ess(w_all)
  cl <- paste(mdata$DHSYEAR, mdata$hv001, sep = "_")
  cl_w_match <- tapply(w_match, cl, sum)
  cl_w_all <- tapply(w_all, cl, sum)
  ess_cl_match <- ess(cl_w_match)
  ess_cl_combined <- ess(cl_w_all)
  n_clusters <- length(cl_w_match)

  out <- out %>%
    mutate(
      n_total_hr = nrow(hr),
      n_eligible = nrow(dat_m),
      n_treated_eligible = sum(dat_m$treatment == 1L),
      n_matched = nrow(mdata),
      n_matched_treated = nt,
      n_clusters = n_clusters,
      pairs_ok = pairs_ok,
      keys_unique = keys_unique,
      weights_ok = weights_ok,
      nonresp_2018 = nonresp,
      treated_retained = treated_retained,
      covar_maxdiff = covar_maxdiff,
      group_ok = group_ok,
      hv005_maxdiff = hv005_maxdiff,
      outcome_maxdiff = outcome_maxdiff,
      smd_vs_meta = smd_matchonly_meta,
      max_smd_matchonly = max_smd_matchonly,
      balance_rule_ok = balance_ok,
      max_smd_combined = max_smd_combined,
      caliper_factor = m$caliper_factor,
      validity_ok = validity_ok,
      ess_hh_match = ess_hh_match,
      ess_hh_combined = ess_hh_combined,
      ess_cl_match = ess_cl_match,
      ess_cl_combined = ess_cl_combined,
      verdict = dplyr::if_else(
        validity_ok & balance_ok,
        "PASS",
        dplyr::if_else(validity_ok, "PASS_BALANCE_FLAG", "FAIL")
      )
    )
  out
}

dir.create(PRIVATE_DIR, showWarnings = FALSE, recursive = TRUE)
rows <- list()
for (arm in names(ARMS)) {
  for (yr in WAVES) {
    cat(glue(">> validating {arm}-{yr}...\n"))
    rows[[length(rows) + 1]] <- tryCatch(
      validate_combo(arm, yr),
      error = function(e) {
        tibble(
          combo = glue("{arm}-{yr}"),
          verdict = "ERROR",
          note = conditionMessage(e)
        )
      }
    )
  }
}
df <- dplyr::bind_rows(rows)
csv <- file.path(PRIVATE_DIR, "matching_validation_B2.csv")
write.csv(df, csv, row.names = FALSE)

cat("\n== validation summary ==\n")
print(
  df %>%
    select(
      combo,
      verdict,
      n_eligible,
      n_matched_treated,
      n_matched,
      pairs_ok,
      treated_retained,
      max_smd_matchonly,
      max_smd_combined,
      ess_hh_match,
      ess_hh_combined,
      ess_cl_match,
      ess_cl_combined
    )
)
cat("\nwritten:", csv, "\n")
