# Assignment C5a driver — Rosenbaum bounds & changes-in-changes consistency
# corrections in 10-sensitivity-checks.qmd.
#
# Usage: Rscript --vanilla utils/run_assignment_C5a.R <rosenbaum|cic|all>
#
# The driver (1) verifies the B2-preserved original matching pair allocation by
# household identifiers, (2) executes the exact edited chapter-10 chunk code
# (extracted from 10-sensitivity-checks.qmd at run time) for the affected chunks
# only, and (3) exports updated results plus previous-variant comparisons.
# No H1/H2/H3 re-estimation, no matching rerun, no book render.

args <- commandArgs(trailingOnly = TRUE)
stage <- if (length(args) >= 1) args[1] else "all"
stopifnot(stage %in% c("rosenbaum", "cic", "all"))

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(tibble)
  library(readr)
  library(glue)
  library(haven)
  library(gt)
  library(ggplot2)
  library(sf)
  library(qte)
  library(rbounds)
})

OUT <- "output"
QMD <- "10-sensitivity-checks.qmd"
stopifnot(file.exists(QMD))
chapter_lines <- readLines(QMD)
fences <- grep("^```", chapter_lines)

extract_chunk <- function(label) {
  lab <- grep(paste0("^#\\| label: ", label, "$"), chapter_lines)
  stopifnot(length(lab) == 1)
  open <- max(fences[fences < lab])
  close <- fences[fences > lab][1]
  chapter_lines[(open + 1):(close - 1)]
}

extract_chunk_by_marker <- function(marker) {
  mid <- grep(marker, chapter_lines, fixed = TRUE)[1]
  stopifnot(!is.na(mid))
  open <- max(fences[fences < mid])
  close <- fences[fences > mid][1]
  chapter_lines[(open + 1):(close - 1)]
}

slice_between <- function(start_pat, end_pat) {
  s <- grep(start_pat, chapter_lines, fixed = TRUE)[1]
  es <- grep(end_pat, chapter_lines, fixed = TRUE)
  e <- es[es > s][1]
  chapter_lines[s:(e + 1L)] # +1: include the "yvar <- ..." line after the marker
}

guard_frame_slice <- function(lines, dat_name) {
  txt <- paste(lines, collapse = "\n")
  stopifnot(
    grepl(paste0(dat_name, " <- bind_rows"), txt, fixed = TRUE),
    !grepl("feols\\(|did2s\\(", txt)
  )
  lines
}

survey_reference_date <- function(year) as.Date(sprintf("%d-06-01", year))

MATCHING_VARIABLES <- c(
  "treecover_area_2000",
  "slope_2000",
  "elevation_2000",
  "population_count_2000",
  "traveltime_2000_2000"
)
hh_key <- function(d) paste(d$DHSYEAR, d$hv001, d$hv002, sep = "_")

# Production recipe (utils/jde_matching_refresh.R, unchanged)
build_eligible <- function(dat) {
  dat_m <- dat |>
    filter(GROUP %in% c("Treatment", "Control")) |>
    mutate(treatment = if_else(GROUP == "Treatment", 1L, 0L)) |>
    drop_na(all_of(MATCHING_VARIABLES))
  stopifnot(anyDuplicated(hh_key(dat_m)) == 0L)
  dat_m
}

YEARS <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)

# ---------------------------------------------------------------------------
# Rosenbaum stage
# ---------------------------------------------------------------------------
run_rosenbaum <- function() {
  cat("==== C5a Rosenbaum stage ====\n")

  # 1) Pair verification by household identifiers (B2-preserved allocation)
  verify <- map_dfr(YEARS, function(yr) {
    hr <- readRDS(glue("data/derived/hr_{yr}_final.rds"))
    elig <- build_eligible(hr)
    mr <- readRDS(glue("data/derived/matching_result_{yr}.rds"))
    dm <- readRDS(glue("data/derived/data_matched_{yr}.rds"))
    it <- mr$pair_index_treated
    ic <- mr$pair_index_control
    m <- mr$meta
    key_t <- hh_key(elig)[it]
    key_c <- hh_key(elig)[ic]
    dm_t <- dm[dm$GROUP == "Treatment", , drop = FALSE]
    dm_c <- dm[dm$GROUP == "Control", , drop = FALSE]
    tibble(
      year = yr,
      spec_version = m$spec_version,
      n_eligible_frame = nrow(elig),
      n_eligible_meta = m$n_eligible,
      n_treated_frame = sum(elig$GROUP == "Treatment"),
      n_treated_meta = m$n_treated,
      n_pairs = length(it),
      n_matched_file = nrow(dm),
      n_matched_meta = m$n_matched,
      counts_consistent = nrow(elig) == m$n_eligible &&
        sum(elig$GROUP == "Treatment") == m$n_treated &&
        nrow(dm) == m$n_matched &&
        m$n_matched == 2 * m$n_treated &&
        length(it) == length(ic),
      pair_groups_ok = all(elig$GROUP[it] == "Treatment") &&
        all(elig$GROUP[ic] == "Control"),
      dm_keys_match_allocation = setequal(key_t, hh_key(dm_t)) &&
        setequal(key_c, hh_key(dm_c)),
      weights_all_one = identical(as.numeric(dm$weights), rep(1, nrow(dm))),
      na_weighted_outcome = sum(is.na(dm$wealth_centile_rural_weighted)),
      na_simple_outcome = sum(is.na(dm$wealth_centile_rural_simple))
    )
  })
  write_csv(verify, file.path(OUT, "c5a_rosenbaum_pair_verification.csv"))
  print(verify)
  stopifnot(
    all(verify$counts_consistent),
    all(verify$pair_groups_ok),
    all(verify$dm_keys_match_allocation),
    all(verify$weights_all_one),
    all(verify$na_weighted_outcome == 0)
  )

  # 2) Execute the exact edited Rosenbaum chunk from the chapter
  chunk_code <- paste(
    extract_chunk_by_marker("library(rbounds)"),
    collapse = "\n"
  )
  stopifnot(
    grepl("aligned_pairs", chunk_code, fixed = TRUE),
    grepl("wealth_centile_rural_weighted", chunk_code, fixed = TRUE),
    !grepl("wealth_centile_rural_simple", chunk_code, fixed = TRUE)
  )
  env <- new.env(parent = globalenv())
  eval(parse(text = chunk_code), envir = env)
  stopifnot(inherits(env$results_tbl, "tbl_df"), nrow(env$results_tbl) == 7L)

  # 3) Exports: executed specification (weighted outcome, actual pairs)
  bounds_grid <- map_dfr(env$results_all, function(r) {
    b <- r$Pvalue_bounds$bounds
    tibble(
      year = as.numeric(r$Year),
      gamma = b[["Gamma"]],
      p_lower = b[["Lower bound"]],
      p_upper = b[["Upper bound"]]
    )
  })
  write_csv(bounds_grid, file.path(OUT, "c5a_rosenbaum_bounds_by_gamma.csv"))

  main_tbl <- env$results_tbl %>%
    transmute(
      year = as.numeric(Year),
      outcome = "wealth_centile_rural_weighted",
      pair_alignment = "actual_B2_pairs_by_household_id",
      wilcoxon_test = "paired signed-rank",
      n_pairs = verify$n_pairs[match(year, verify$year)],
      wilcoxon_p = Wilcoxon_p,
      gamma_p_min = Gamma_p_min,
      gamma_p_max = Gamma_p_max
    )

  # Previous-specification variant, for change documentation only:
  # storage-order group vectors (no pair alignment), _simple outcome,
  # unpaired rank-sum p-value — the behaviour of the pre-C5a chunk.
  previous_tbl <- map_dfr(names(env$years_data), function(year) {
    df <- env$years_data[[year]]
    treated <- df$wealth_centile_rural_simple[df$GROUP == "Treatment"]
    control <- df$wealth_centile_rural_simple[df$GROUP == "Control"]
    w <- suppressWarnings(psens(
      x = treated,
      y = control,
      Gamma = 3,
      GammaInc = 0.5
    ))
    tibble(
      year = as.numeric(year),
      outcome = "wealth_centile_rural_simple",
      pair_alignment = "previous_storage_order_no_pair_alignment",
      wilcoxon_test = "unpaired rank-sum (previous)",
      n_pairs = NA_integer_,
      wilcoxon_p = wilcox.test(treated, control)$p.value,
      gamma_p_min = min(w$bounds[["Lower bound"]], w$bounds[["Upper bound"]]),
      gamma_p_max = max(w$bounds[["Lower bound"]], w$bounds[["Upper bound"]])
    )
  })

  write_csv(
    bind_rows(main_tbl, previous_tbl),
    file.path(OUT, "c5a_rosenbaum_results.csv")
  )
  cat("\nExecuted (weighted, actual pairs):\n")
  print(main_tbl)
  cat("\nPrevious variant (for change documentation only):\n")
  print(previous_tbl)
  invisible(NULL)
}

# ---------------------------------------------------------------------------
# CiC stage
# ---------------------------------------------------------------------------
cic_tidy <- function(res, arm, period, outcome, iters, n_rows) {
  tibble(
    arm = arm,
    period = period,
    outcome = outcome,
    estimator = "qte::CiC, repeated cross-sections (panel = FALSE)",
    weighting = "unweighted (qte::CiC has no weights argument; matching weights identically 1; survey weights not used)",
    bootstrap_iters = iters,
    n_rows = n_rows,
    statistic = c("ATE", paste0("Q", round(res$probs * 100))),
    estimate = c(res$ate, as.numeric(res$qte)),
    se = c(res$ate.se, as.numeric(res$qte.se)),
    ci_lower = c(res$ate.lower, as.numeric(res$qte.lower)),
    ci_upper = c(res$ate.upper, as.numeric(res$qte.upper))
  )
}

run_placebo_variant <- function(dat, outcome) {
  dat_placebo <- dat %>%
    filter(DHSYEAR %in% c(1997, 2008)) %>%
    mutate(treat = as.integer(GROUP == "Treatment"))
  suppressWarnings(CiC(
    formla = as.formula(paste0(outcome, " ~ treat")),
    t = 2008,
    tmin1 = 1997,
    tname = "DHSYEAR",
    data = dat_placebo,
    panel = FALSE,
    se = TRUE,
    iters = 100,
    probs = seq(0.05, 0.95, 0.05),
    xformla = ~ spei_wc_n_1 +
      hv219 +
      hv220 +
      treecover_area_2000 +
      slope_2000 +
      elevation_2000 +
      population_count_2000 +
      traveltime_2000_2000
  ))
}

run_cic <- function() {
  cat("==== C5a CiC stage ====\n")
  env <- new.env(parent = globalenv())
  env$survey_reference_date <- survey_reference_date
  env$robust_path <- function(name, required = TRUE) {
    p <- file.path("data/derived_robustness", name)
    if (required && !file.exists(p)) {
      stop("Fichier de robustesse introuvable : ", p)
    }
    p
  }

  eval(
    parse(
      text = paste(
        guard_frame_slice(
          slice_between("d97_5km <- readRDS", "# Outcome h"),
          "dat_5km"
        ),
        collapse = "\n"
      )
    ),
    envir = env
  )
  eval(
    parse(
      text = paste(
        guard_frame_slice(
          slice_between("d97_15km <- read_rds", "# Outcome h"),
          "dat_15km"
        ),
        collapse = "\n"
      )
    ),
    envir = env
  )
  stopifnot(
    exists("dat_5km", envir = env, inherits = FALSE),
    exists("dat_15km", envir = env, inherits = FALSE)
  )

  chunk5 <- extract_chunk("fig-qte-cic-5km")
  chunk15 <- extract_chunk("qte-cic-15km")
  stopifnot(
    !grepl(
      "wealth_centile_rural_simple",
      paste(chunk5, collapse = "\n"),
      fixed = TRUE
    ),
    !grepl(
      "wealth_centile_rural_simple",
      paste(chunk15, collapse = "\n"),
      fixed = TRUE
    )
  )
  eval(parse(text = paste(chunk5, collapse = "\n")), envir = env)
  c5_res <- env$cic_res
  c5_pre <- env$cic_pre
  eval(parse(text = paste(chunk15, collapse = "\n")), envir = env)
  c15_res <- env$cic_res
  c15_pre <- env$cic_pre

  n5_main <- env$dat_5km %>% filter(DHSYEAR %in% c(2008, 2021)) %>% nrow()
  n5_pre <- env$dat_5km %>% filter(DHSYEAR %in% c(1997, 2008)) %>% nrow()
  n15_main <- env$dat_15km %>% filter(DHSYEAR %in% c(2008, 2021)) %>% nrow()
  n15_pre <- env$dat_15km %>% filter(DHSYEAR %in% c(1997, 2008)) %>% nrow()

  # Previous-specification placebo variants (_simple outcome), for change
  # documentation only (re-seeded; the pre-C5a placebo ran after the main fit
  # in the same chunk without reseeding).
  prev5 <- run_placebo_variant(env$dat_5km, "wealth_centile_rural_simple")
  prev15 <- run_placebo_variant(env$dat_15km, "wealth_centile_rural_simple")

  cic_out <- bind_rows(
    cic_tidy(
      c5_res,
      "5km",
      "main 2008-2021",
      "wealth_centile_rural_weighted",
      200L,
      n5_main
    ),
    cic_tidy(
      c5_pre,
      "5km",
      "placebo 1997-2008",
      "wealth_centile_rural_weighted",
      100L,
      n5_pre
    ),
    cic_tidy(
      c15_res,
      "15km",
      "main 2008-2021",
      "wealth_centile_rural_weighted",
      200L,
      n15_main
    ),
    cic_tidy(
      c15_pre,
      "15km",
      "placebo 1997-2008",
      "wealth_centile_rural_weighted",
      100L,
      n15_pre
    ),
    cic_tidy(
      prev5,
      "5km",
      "placebo 1997-2008",
      "wealth_centile_rural_simple (previous variant, change documentation only)",
      100L,
      n5_pre
    ),
    cic_tidy(
      prev15,
      "15km",
      "placebo 1997-2008",
      "wealth_centile_rural_simple (previous variant, change documentation only)",
      100L,
      n15_pre
    )
  )
  write_csv(cic_out, file.path(OUT, "c5a_cic_results.csv"))
  cat("\nCiC ATE summary:\n")
  print(
    cic_out %>%
      filter(statistic == "ATE") %>%
      select(arm, period, outcome, estimate, se, ci_lower, ci_upper)
  )
  invisible(NULL)
}

# ---------------------------------------------------------------------------
# Metadata
# ---------------------------------------------------------------------------
write_meta <- function() {
  pkgs <- c(
    "qte",
    "rbounds",
    "dplyr",
    "tidyr",
    "purrr",
    "tibble",
    "readr",
    "glue",
    "haven",
    "gt"
  )
  versions <- tibble(
    package = pkgs,
    version = vapply(
      pkgs,
      function(p) as.character(utils::packageVersion(p)),
      ""
    )
  )
  versions <- bind_rows(
    tibble(
      package = "R",
      version = paste(R.version$major, R.version$minor, sep = ".")
    ),
    versions
  )
  write_csv(versions, file.path(OUT, "c5a_versions.csv"))

  inputs <- c(
    glue("data/derived/data_matched_{YEARS}.rds"),
    glue("data/derived/matching_result_{YEARS}.rds"),
    glue("data/derived/hr_{YEARS}_final.rds"),
    glue("data/derived_robustness/data_matched_{YEARS}_5km.rds"),
    glue("data/derived/data_matched_{YEARS}_15km.rds")
  )
  stopifnot(all(file.exists(inputs)))
  prov <- tibble(file = inputs, md5 = unname(tools::md5sum(inputs)))
  write_csv(prov, file.path(OUT, "c5a_input_provenance.csv"))
  invisible(NULL)
}

if (stage %in% c("rosenbaum", "all")) {
  run_rosenbaum()
}
if (stage %in% c("cic", "all")) {
  run_cic()
}
write_meta()
cat("\nC5a stage(s) completed:", stage, "\n")
