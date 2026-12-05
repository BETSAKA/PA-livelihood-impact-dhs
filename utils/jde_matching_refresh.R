# =====================================================================
# jde_matching_refresh.R — Assignment B2: cache verification, adoption
# of the corrected 2018 10 km cache, outcome reattachment, and missing
# genetic-matching runs (5 km / 15 km 2018).
#
# Read-only verification first; production writes only in explicit
# stages. Run with: Rscript --vanilla utils/jde_matching_refresh.R <stage>
#   verify        — verify all 19 existing caches + the corrected 2018
#                   10 km cache against the finalized upstream inputs
#                   (writes documentation/jde_revision/private_B/
#                   verify_cache_B2.csv; no production writes)
#   adopt2018     — after a passing verification of the corrected cache:
#                   copy gen_weights_2018 / matching_result_2018 from
#                   cache_2018_corrected into data/derived and rebuild
#                   data_matched_2018.rds from the finalized hr_2018
#   refresh       — rebuild data_matched_<yr><suffix>.rds for all
#                   verified reusable caches from the finalized hr inputs
#                   (full current hr schema + treatment + weights,
#                   identical to what run_matching_year_v2 writes)
#   match <arm>   — run the missing genetic matching for one arm
#                   (arm in {5km, 15km}; only the 2018 wave is missing).
#                   Independently resumable; skips completed outputs.
#   status        — compact console inventory of cache presence
#
# The matching algorithm itself (utils/matching_v2.R) is used verbatim;
# nothing here changes seeds, covariates, tuning, caliper rules or
# retention.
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
      # verbatim recipe from the 10-sensitivity-checks.qmd 15 km chunk:
      # st_drop_geometry applied unconditionally (the 15 km hr files carry
      # a raw sfc geometry column in a non-sf tibble)
      sf::st_drop_geometry(readRDS(glue("data/derived/hr_{yr}_final_15km.rds")))
    }
  ),
  `5km` = list(
    cache_dir = "data/derived_robustness",
    suffix = "_5km",
    load = function(yr) {
      # verbatim recipe from 10-sensitivity-checks.qmd load_hr_5km():
      # harmonize the _1999/_2000 datetime suffixes of the year-2000
      # indicators (values verified identical in the chapter)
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

CORR_DIR <- "documentation/check_naresp_matching/cache_2018_corrected"

hh_key <- function(d) paste(d$DHSYEAR, d$hv001, d$hv002, sep = "_")

build_eligible <- function(dat) {
  dat_m <- dat |>
    filter(GROUP %in% c("Treatment", "Control")) |>
    mutate(treatment = if_else(GROUP == "Treatment", 1L, 0L)) |>
    drop_na(all_of(MATCHING_VARIABLES))
  kt <- hh_key(dat_m)
  if (anyDuplicated(kt)) {
    stop("Duplicated household keys in the eligible frame")
  }
  dat_m
}

cache_paths <- function(arm, yr, corrected = FALSE) {
  if (corrected) {
    list(
      gen = file.path(CORR_DIR, "gen_weights_2018_micscorr.rds"),
      res = file.path(CORR_DIR, "matching_result_2018_micscorr.rds"),
      dat = file.path(CORR_DIR, "data_matched_2018_micscorr.rds"),
      out_gen = "data/derived/gen_weights_2018.rds",
      out_res = "data/derived/matching_result_2018.rds",
      out_dat = "data/derived/data_matched_2018.rds"
    )
  } else {
    a <- ARMS[[arm]]
    s <- a$suffix
    list(
      gen = file.path(a$cache_dir, glue("gen_weights_{yr}{s}.rds")),
      res = file.path(a$cache_dir, glue("matching_result_{yr}{s}.rds")),
      dat = file.path(a$cache_dir, glue("data_matched_{yr}{s}.rds"))
    )
  }
}

# Full compatibility check of one cache against the finalized hr input.
# Returns a one-row list of named checks; verdict = first failing check
# or "COMPATIBLE".
verify_cache <- function(arm, yr, corrected = FALSE) {
  p <- cache_paths(arm, yr, corrected)
  label <- if (corrected) "10km-corrected-2018" else glue("{arm}-{yr}")
  out <- list(
    combo = label,
    verdict = NA_character_,
    note = "",
    n_total_hr = NA_integer_,
    n_eligible = NA_integer_,
    n_treated = NA_integer_,
    n_control = NA_integer_,
    n_matched_cache = NA_integer_,
    count_check = NA,
    params_check = NA,
    weights_check = NA,
    greedy_rederive = NA,
    key_mismatch = NA_integer_,
    covar_maxdiff = NA_real_,
    group_match = NA,
    hv005_maxdiff = NA_real_,
    caliper_match = NA,
    smd_maxdiff = NA_real_
  )
  if (!all(file.exists(c(p$gen, p$res, p$dat)))) {
    out$verdict <- "MISSING"
    out$note <- "one or more cache files absent"
    return(out)
  }
  hr <- ARMS[[if (corrected) "10km" else arm]]$load(yr)
  dat_m <- build_eligible(hr)
  res <- readRDS(p$res)
  m <- res$meta
  out$n_total_hr <- nrow(hr)
  out$n_eligible <- nrow(dat_m)
  out$n_treated <- sum(dat_m$treatment == 1L)
  out$n_control <- sum(dat_m$treatment == 0L)
  out$n_matched_cache <- m$n_matched

  ok_counts <- identical(m$n_total, nrow(hr)) &&
    identical(m$n_eligible, nrow(dat_m)) &&
    identical(m$n_treated, out$n_treated) &&
    identical(m$n_control, out$n_control) &&
    identical(m$n_matched, 2L * out$n_treated)
  out$count_check <- ok_counts

  ok_params <- identical(m$spec_version, MATCHING_V2_SPEC) &&
    identical(as.numeric(m$seed), 20260301 + yr) &&
    identical(as.numeric(unlist(m$tuning)), c(200, 50, 5)) &&
    identical(m$matching_variables, MATCHING_VARIABLES) &&
    m$caliper_factor > 0
  out$params_check <- ok_params

  w <- readRDS(p$gen)
  ok_w <- length(w) == length(MATCHING_VARIABLES) &&
    all(w > 0) &&
    all(is.finite(w))
  out$weights_check <- ok_w

  if (!ok_counts || !ok_params || !ok_w) {
    out$verdict <- "INCOMPATIBLE"
    out$note <- paste(
      c(
        if (!ok_counts) "counts",
        if (!ok_params) "params",
        if (!ok_w) "weights"
      ),
      collapse = "+"
    )
    return(out)
  }

  # Greedy re-derivation with the cached weights at the recorded final
  # caliper factor: deterministic given identical inputs, so an exact
  # reproduction of the cached pairs is the strongest available check
  # that the eligible frame is unchanged since the cache was written.
  tr_idx <- which(dat_m$treatment == 1L)
  ct_idx <- which(dat_m$treatment == 0L)
  X <- as.matrix(dat_m[MATCHING_VARIABLES])
  a <- matching_v2_assign(X, w, tr_idx, ct_idx, m$caliper_factor)
  keys_tr <- hh_key(dat_m[tr_idx, ])
  # production stores the control block sorted by original frame position
  keys_ct_sorted <- hh_key(dat_m[sort(ct_idx[a$ctrl_col]), ])

  mdata <- readRDS(p$dat)
  nt <- length(tr_idx)
  if (nrow(mdata) != 2 * nt) {
    out$verdict <- "INCOMPATIBLE"
    out$note <- "cached matched data has unexpected nrow"
    return(out)
  }
  keys_tr_cache <- hh_key(mdata[seq_len(nt), ])
  keys_ct_cache <- hh_key(mdata[nt + seq_len(nt), ])
  nk_mis <- sum(keys_tr != keys_tr_cache) +
    sum(keys_ct_sorted != keys_ct_cache)
  out$key_mismatch <- nk_mis
  # exact pairing reproduction: data_matched stores the control block
  # SORTED by frame position, so the pairing itself lives in
  # matching_result$pair_index_control (pair order). The eligible frame
  # order is already proven identical (keys_tr == keys_tr_cache), so the
  # re-derived assignment must equal the cached pair indices elementwise.
  pairing_ok <- identical(
    as.integer(res$pair_index_treated),
    as.integer(tr_idx)
  ) &&
    identical(
      as.integer(res$pair_index_control),
      as.integer(ct_idx[a$ctrl_col])
    )
  out$greedy_rederive <- nk_mis == 0L && pairing_ok

  # matched-row input identity: covariates, GROUP, hv005 by key
  rec <- dat_m[c(tr_idx, sort(ct_idx[a$ctrl_col])), ]
  j <- inner_join(
    mdata %>%
      mutate(
        across(all_of(MATCHING_VARIABLES), as.numeric),
        hh_k = hh_key(mdata)
      ) %>%
      select(
        hh_k,
        GROUP_cache = GROUP,
        hv005_cache = hv005,
        all_of(MATCHING_VARIABLES)
      ),
    rec %>%
      mutate(hh_k = hh_key(rec)) %>%
      select(
        hh_k,
        GROUP_new = GROUP,
        hv005_new = hv005,
        all_of(MATCHING_VARIABLES)
      ),
    by = "hh_k"
  )
  if (nrow(j) != nrow(mdata)) {
    out$verdict <- "INCOMPATIBLE"
    out$note <- "cached matched keys not all found in recomputed eligible frame"
    return(out)
  }
  dmax <- 0
  for (v in MATCHING_VARIABLES) {
    dmax <- max(
      dmax,
      max(abs(j[[paste0(v, ".x")]] - j[[paste0(v, ".y")]]), na.rm = TRUE)
    )
  }
  out$covar_maxdiff <- dmax
  out$group_match <- all(j$GROUP_cache == j$GROUP_new)
  out$hv005_maxdiff <- max(abs(j$hv005_cache - j$hv005_new))

  out$caliper_match <- isTRUE(
    all.equal(
      as.numeric(a$caliper_threshold),
      as.numeric(m$caliper_threshold),
      tolerance = 1e-8
    )
  )
  smd <- matching_v2_smd(X, tr_idx, seq_len(nt), ct_idx[a$ctrl_col])
  out$smd_maxdiff <- max(abs(smd - m$smd_after))

  ok <- nk_mis == 0L &&
    dmax == 0 &&
    out$group_match &&
    out$hv005_maxdiff == 0 &&
    out$caliper_match &&
    out$smd_maxdiff < 1e-8
  out$verdict <- if (ok) "COMPATIBLE" else "INCOMPATIBLE"
  if (!ok) {
    out$note <- paste(
      c(
        if (nk_mis > 0) "keys",
        if (dmax > 0) "covariates",
        if (!out$group_match) "GROUP",
        if (out$hv005_maxdiff > 0) "hv005",
        if (!out$caliper_match) "caliper",
        if (out$smd_maxdiff >= 1e-8) "smd"
      ),
      collapse = "+"
    )
  }
  out
}

stage_verify <- function() {
  dir.create(PRIVATE_DIR, showWarnings = FALSE, recursive = TRUE)
  rows <- list()
  for (arm in names(ARMS)) {
    for (yr in WAVES) {
      if (arm == "10km" && yr == 2018) {
        next
      } # handled by the corrected cache
      rows[[length(rows) + 1]] <- verify_cache(arm, yr)
    }
  }
  rows[[length(rows) + 1]] <- verify_cache("10km", 2018, corrected = TRUE)
  df <- dplyr::bind_rows(lapply(rows, tibble::as_tibble))
  csv <- file.path(PRIVATE_DIR, "verify_cache_B2.csv")
  write.csv(df, csv, row.names = FALSE)
  cat("\n== verification summary ==\n")
  print(
    df %>%
      select(
        combo,
        verdict,
        n_eligible,
        n_treated,
        n_matched_cache,
        key_mismatch,
        covar_maxdiff,
        note
      )
  )
  cat("\nwritten:", csv, "\n")
}

stage_adopt2018 <- function() {
  v <- verify_cache("10km", 2018, corrected = TRUE)
  if (v$verdict != "COMPATIBLE") {
    stop(glue(
      "corrected 2018 cache verification failed ({v$verdict}: {v$note}); aborting adoption"
    ))
  }
  p <- cache_paths("10km", 2018, corrected = TRUE)
  file.copy(p$gen, p$out_gen, overwrite = TRUE)
  file.copy(p$res, p$out_res, overwrite = TRUE)
  # rebuild data_matched_2018.rds from the finalized hr input at the
  # verified pair indices: identical to what a fresh production run writes
  hr <- ARMS[["10km"]]$load(2018)
  dat_m <- build_eligible(hr)
  res <- readRDS(p$out_res)
  tr_idx <- res$pair_index_treated
  ct_idx <- sort(res$pair_index_control)
  stopifnot(
    identical(
      hh_key(dat_m[tr_idx, ]),
      hh_key(readRDS(p$dat)[seq_len(length(tr_idx)), ])
    ),
    identical(
      hh_key(dat_m[ct_idx, ]),
      hh_key(readRDS(p$dat)[length(tr_idx) + seq_len(length(ct_idx)), ])
    )
  )
  matched <- dat_m[c(tr_idx, ct_idx), ]
  matched$weights <- 1
  saveRDS(matched, p$out_dat)
  cat(glue(
    "adopted: {p$out_gen}, {p$out_res}, {p$out_dat} ",
    "(n_matched={nrow(matched)}, n_treated={length(tr_idx)})\n"
  ))
}

stage_refresh <- function(only_arm = NULL, only_year = NULL) {
  for (arm in names(ARMS)) {
    if (!is.null(only_arm) && arm != only_arm) {
      next
    }
    for (yr in WAVES) {
      if (!is.null(only_year) && yr != only_year) {
        next
      }
      p <- cache_paths(arm, yr)
      if (!all(file.exists(c(p$gen, p$res, p$dat)))) {
        cat(glue(
          "{arm}-{yr}: cache absent -> skipped (match stage required)\n"
        ))
        next
      }
      v <- verify_cache(arm, yr)
      if (v$verdict != "COMPATIBLE") {
        cat(glue("{arm}-{yr}: NOT compatible ({v$note}) -> skipped\n"))
        next
      }
      hr <- ARMS[[arm]]$load(yr)
      dat_m <- build_eligible(hr)
      res <- readRDS(p$res)
      tr_idx <- res$pair_index_treated
      ct_idx <- sort(res$pair_index_control)
      matched <- dat_m[c(tr_idx, ct_idx), ]
      matched$weights <- 1
      saveRDS(matched, p$dat)
      cat(glue(
        "{arm}-{yr}: refreshed {p$dat} (n={nrow(matched)}, ",
        "treated={length(tr_idx)})\n"
      ))
    }
  }
}

stage_match <- function(arm) {
  if (is.null(ARMS[[arm]])) {
    stop("unknown arm: ", arm)
  }
  a <- ARMS[[arm]]
  for (yr in WAVES) {
    p <- cache_paths(arm, yr)
    if (file.exists(p$res) && file.exists(p$dat) && file.exists(p$gen)) {
      cat(glue("{arm}-{yr}: already present -> skipped\n"))
      next
    }
    hr <- a$load(yr)
    run_matching_year_v2(
      yr,
      dat = hr,
      matching_variables = MATCHING_VARIABLES,
      cache_dir = a$cache_dir,
      file_suffix = a$suffix,
      overwrite = list(gen = FALSE, match = FALSE)
    )
    cat(glue("{arm}-{yr}: matching done\n"))
  }
}

stage_status <- function() {
  for (arm in names(ARMS)) {
    for (yr in WAVES) {
      p <- cache_paths(arm, yr)
      have <- vapply(p[c("gen", "res", "dat")], file.exists, logical(1))
      cat(glue("{arm}-{yr}: gen={have[1]} res={have[2]} dat={have[3]}\n"))
    }
  }
  cat(
    "corrected 2018 10 km cache:",
    all(file.exists(unlist(cache_paths("10km", 2018, corrected = TRUE)[c(
      "gen",
      "res",
      "dat"
    )]))),
    "\n"
  )
}

args <- commandArgs(trailingOnly = TRUE)
stage <- if (length(args) >= 1) args[1] else ""
switch(
  stage,
  verify = stage_verify(),
  adopt2018 = stage_adopt2018(),
  refresh = {
    only_arm <- if (length(args) >= 2) args[2] else NULL
    only_year <- if (length(args) >= 3) as.integer(args[3]) else NULL
    stage_refresh(only_arm, only_year)
  },
  match = {
    if (length(args) < 2) {
      stop("usage: match <arm>")
    }
    stage_match(args[2])
  },
  status = stage_status(),
  stop(
    "usage: Rscript --vanilla utils/jde_matching_refresh.R <verify|adopt2018|refresh [arm [year]]|match <arm>|status>"
  )
)
