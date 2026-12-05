# =====================================================================
# jde_migration_helpers.R — Outcome construction and validation helpers
# for Chapter 09 (Migration, residential separation & household proxies).
#
# Assignment C5b-1 (JDE submission revision):
#   - Uses finalized 10 km original matched spine via jde_matched_weights().
#   - Women aged 15-49 only for individual-level outcomes (no sex pooling).
#   - Individual outcomes use w_ind = w_ind_svy * w_match (no sex renorm).
#   - Household outcomes use w_all = w_svy * w_match from matched spine.
#   - PAP covariates: spei_wc_n_1, hv219, hv220, 5 static 2000 covariates
#     (+ respondent age v012 for individual outcomes; education excluded).
#   - Explicit separation of direct migration, residential separation,
#     household demographic proxies, and missing vs. lifelong residence.
# =====================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(haven)
  library(purrr)
  library(sf)
  library(tibble)
})

if (!exists("jde_matched_weights") && file.exists("utils/jde_matched_weights.R")) {
  source("utils/jde_matched_weights.R", local = TRUE)
}

JDE_MIGRATION_DIRECT_WAVES <- c(1997L, 2008L, 2018L, 2021L)
JDE_MIGRATION_ALL_WAVES <- c(1997L, 2008L, 2011L, 2013L, 2016L, 2018L, 2021L)

survey_reference_date_mig <- function(year) {
  as.Date(sprintf("%d-06-01", as.integer(year)))
}

# Raw survey path registry (relative project paths only)
jde_migration_raw_paths <- function() {
  list(
    ir = c(
      `1997` = "data/raw/dhs/DHS_1997/MDIR31DT/MDIR31FL.DTA",
      `2008` = "data/raw/dhs/DHS_2008/MDIR51DT/MDIR51FL.DTA",
      `2011` = "data/raw/dhs/DHS_2011/MDIR61DT/MDIR61FL.DTA",
      `2013` = "data/raw/dhs/DHS_2013/MDIR6ADT/MDIR6AFL.DTA",
      `2016` = "data/raw/dhs/DHS_2016/MDIR71DT/MDIR71FL.DTA",
      `2021` = "data/raw/dhs/DHS_2021/MDIR81DT/MDIR81FL.DTA"
    ),
    wm_2018 = "data/raw/mics/2018/SPSS datasets/wm.sav",
    pr = c(
      `1997` = "data/raw/dhs/DHS_1997/MDPR31DT/MDPR31FL.DTA",
      `2008` = "data/raw/dhs/DHS_2008/MDPR51DT/MDPR51FL.DTA",
      `2011` = "data/raw/dhs/DHS_2011/MDPR61DT/MDPR61FL.DTA",
      `2013` = "data/raw/dhs/DHS_2013/MDPR6ADT/MDPR6AFL.DTA",
      `2016` = "data/raw/dhs/DHS_2016/MDPR71DT/MDPR71FL.DTA",
      `2021` = "data/raw/dhs/DHS_2021/MDPR81DT/MDPR81FL.DTA"
    ),
    hl_2018 = "data/raw/mics/2018/SPSS datasets/hl.sav",
    br = c(
      `1997` = "data/raw/dhs/DHS_1997/MDBR31DT/MDBR31FL.dta",
      `2008` = "data/raw/dhs/DHS_2008/MDBR51DT/MDBR51FL.DTA",
      `2021` = "data/raw/dhs/DHS_2021/MDBR81DT/MDBR81FL.DTA"
    ),
    bh_2018 = "data/raw/mics/2018/SPSS datasets/bh.sav"
  )
}

# ---------------------------------------------------------------------
# 1. Matched 10 km household spine (all 7 waves)
# ---------------------------------------------------------------------
load_matched_spine_10km <- function(waves = JDE_MIGRATION_ALL_WAVES) {
  out <- map_dfr(as.integer(waves), function(yr) {
    d <- jde_matched_weights(yr, radius = "10km", weighting = "original")
    if (inherits(d, "sf")) d <- sf::st_drop_geometry(d)
    spei_prev_col <- sprintf("spei_wc_%d", yr - 1L)
    stopifnot(spei_prev_col %in% names(d))

    d |>
      filter(GROUP %in% c("Treatment", "Control")) |>
      mutate(
        DHSYEAR = as.integer(yr),
        hv001 = as.numeric(hv001),
        hv002 = as.numeric(hv002),
        spei_wc_n_1 = as.numeric(.data[[spei_prev_col]]),
        hv219_num = as.numeric(haven::zap_labels(hv219)),
        hv219 = factor(hv219_num, levels = c(1, 2), labels = c("Homme", "Femme")),
        hv220 = as.numeric(haven::zap_labels(hv220)),
        treatment_date = as.Date(treatment_date),
        treat = as.integer(GROUP == "Treatment"),
        survey_ref_date = survey_reference_date_mig(yr)
      ) |>
      select(
        DHSYEAR, hv001, hv002, hv005, weights, w_svy, w_match, w_all,
        GROUP, WDPAID, treatment_date, IUCN_CAT, treat, survey_ref_date,
        spei_wc_n_1, hv219, hv220,
        treecover_area_2000, slope_2000, elevation_2000,
        population_count_2000, traveltime_2000_2000,
        wealth_centile_rural_weighted
      )
  })

  # Staggered timing fields identical to 07-estimation_staggered.qmd
  out <- out |>
    mutate(
      treat_on = as.integer(treat == 1L & survey_ref_date >= treatment_date),
      g_eff = {
        ty <- as.integer(format(treatment_date, "%Y"))
        ty[is.na(ty)] <- 2000L
        if_else(
          treat == 1L,
          ty + as.integer(treatment_date > survey_reference_date_mig(ty)),
          NA_integer_
        )
      },
      treatment_cohort = factor(if_else(treat == 1L, as.character(g_eff), "never")),
      rel_year = if_else(treat == 1L, as.numeric(DHSYEAR - g_eff), Inf),
      rel_year_clipped = case_when(
        is.infinite(rel_year) ~ NA_real_,
        TRUE ~ pmax(pmin(rel_year, 10), -10)
      ),
      rel_year_2yr = case_when(
        is.na(rel_year_clipped) ~ NA_integer_,
        rel_year_clipped <= -9 ~ -5L,
        rel_year_clipped <= -7 ~ -4L,
        rel_year_clipped <= -5 ~ -3L,
        rel_year_clipped <= -3 ~ -2L,
        rel_year_clipped <= -1 ~ -1L,
        rel_year_clipped <=  1 ~  0L,
        rel_year_clipped <=  3 ~  1L,
        rel_year_clipped <=  5 ~  2L,
        rel_year_clipped <=  7 ~  3L,
        rel_year_clipped <=  9 ~  4L,
        TRUE                   ~  5L
      ),
      rel_year_2yr2 = factor(
        if_else(is.na(rel_year_2yr), "never", as.character(rel_year_2yr)),
        levels = c("-5", "-4", "-3", "-2", "-1", "0", "1", "2", "3", "4", "5", "never")
      ),
      cluster_uid = interaction(DHSYEAR, hv001, drop = TRUE)
    )

  # Mandatory integrity checks
  stopifnot(
    anyDuplicated(out[c("DHSYEAR", "hv001", "hv002")]) == 0L,
    all(is.finite(out$w_all) & out$w_all > 0),
    all(out$w_match == 1)
  )
  out
}

# ---------------------------------------------------------------------
# 2. Previous-residence & direct migration recoding helpers
# ---------------------------------------------------------------------
clean_duration_mig <- function(x) {
  y <- as.numeric(haven::zap_labels(x))
  ifelse(y %in% c(97, 98, 99), NA_real_, y)
}

recode_prev_type_1997 <- function(s104, chef_firaisana_urban = FALSE) {
  x <- as.numeric(haven::zap_labels(s104))
  urban_codes <- if (chef_firaisana_urban) c(0, 1, 2, 3) else c(0, 1, 2)
  rural_codes <- if (chef_firaisana_urban) 4 else c(3, 4)
  case_when(
    x %in% urban_codes ~ "urban",
    x %in% rural_codes ~ "rural",
    x == 5             ~ "abroad",
    TRUE               ~ NA_character_
  )
}

recode_prev_type_dhs <- function(v105) {
  x <- as.numeric(haven::zap_labels(v105))
  case_when(
    x %in% c(0, 1, 2) ~ "urban",
    x == 3            ~ "rural",
    x == 4            ~ "abroad",
    TRUE              ~ NA_character_
  )
}

recode_prev_type_mics <- function(wb16a, wb17) {
  x <- as.numeric(haven::zap_labels(wb16a))
  r <- as.numeric(haven::zap_labels(wb17))
  case_when(
    !is.na(r) & r == 96 ~ "abroad",
    x %in% c(1, 2)      ~ "urban",
    x == 3              ~ "rural",
    TRUE                ~ NA_character_
  )
}

# ---------------------------------------------------------------------
# 3. Individual women 15-49 dataset (all 7 waves)
#    Includes:
#      - Direct migration (4 waves: 1997, 2008, 2018, 2021)
#      - Birth-summary children living elsewhere (all 7 waves)
#      - Descriptive region of previous residence (2018, 2021)
#      - Descriptive spousal separation v504 (1997, 2008, 2021)
# ---------------------------------------------------------------------
build_migration_women_15_49 <- function(matched_spine) {
  paths <- jde_migration_raw_paths()

  load_ir_wave <- function(yr) {
    p <- paths$ir[[as.character(yr)]]
    hdr <- names(haven::read_dta(p, n_max = 1))
    req <- c("v001", "v002", "v003", "v005", "v006", "v012", "v021", "v024", "v025",
             "v135", "v201", "v202", "v203", "v204", "v205", "v206", "v207")
    opt <- intersect(c("v022", "v023", "v104", "v105", "v105a", "s104", "v504"), hdr)
    df <- haven::read_dta(p, col_select = all_of(c(req, opt))) |>
      filter(as.numeric(haven::zap_labels(v025)) == 2)

    has_mig <- yr %in% JDE_MIGRATION_DIRECT_WAVES
    strata_val <- if (yr == 1997L && "v022" %in% names(df)) {
      as.numeric(haven::zap_labels(df$v022))
    } else if ("v023" %in% names(df)) {
      as.numeric(haven::zap_labels(df$v023))
    } else {
      NA_real_
    }

    dur_raw <- if (has_mig && "v104" %in% names(df)) as.numeric(haven::zap_labels(df$v104)) else NA_real_
    dur <- if (has_mig) clean_duration_mig(dur_raw) else NA_real_

    prev_type <- if (!has_mig) {
      NA_character_
    } else if (yr == 1997L) {
      ifelse(dur_raw %in% c(95, 96), NA_character_, recode_prev_type_1997(df$s104, chef_firaisana_urban = FALSE))
    } else {
      ifelse(dur_raw %in% c(95, 96), NA_character_, recode_prev_type_dhs(df$v105))
    }

    prev_type_alt97 <- if (yr == 1997L) {
      ifelse(dur_raw %in% c(95, 96), NA_character_, recode_prev_type_1997(df$s104, chef_firaisana_urban = TRUE))
    } else {
      prev_type
    }

    prev_reg <- if (yr == 2021L && "v105a" %in% names(df)) {
      ifelse(dur_raw %in% c(95, 96), NA_real_, as.numeric(haven::zap_labels(df$v105a)))
    } else {
      NA_real_
    }

    out <- tibble(
      DHSYEAR = as.integer(yr),
      hv001 = as.numeric(df$v001),
      hv002 = as.numeric(df$v002),
      person_line = as.numeric(df$v003),
      w_ind_svy = as.numeric(df$v005) / 1e6,
      interview_month = as.numeric(df$v006),
      v012 = as.numeric(df$v012),
      psu = as.numeric(df$v021),
      stratum = strata_val,
      curr_region = as.numeric(haven::zap_labels(df$v024)),
      v135 = as.numeric(haven::zap_labels(df$v135)),
      v504 = if ("v504" %in% names(df)) as.numeric(haven::zap_labels(df$v504)) else NA_real_,
      has_mig_module = has_mig,
      dur_raw = dur_raw,
      dur = dur,
      prev_type = prev_type,
      prev_type_alt97 = prev_type_alt97,
      prev_region = prev_reg,
      ceb = as.numeric(df$v201),
      n_ch_home = as.numeric(df$v202) + as.numeric(df$v203),
      n_ch_else = as.numeric(df$v204) + as.numeric(df$v205),
      n_ch_dead = as.numeric(df$v206) + as.numeric(df$v207)
    )
    out
  }

  load_wm_2018 <- function() {
    df <- haven::read_sav(
      paths$wm_2018,
      col_select = c(
        "HH1", "HH2", "LN", "HH6", "HH7", "stratum", "wmweight", "WM6M", "WM17",
        "WB4", "WB15", "WB16A", "WB17",
        "CM1", "CM2", "CM3", "CM4", "CM5", "CM6", "CM7", "CM8", "CM9", "CM10", "CM11"
      )
    ) |>
      filter(
        as.numeric(haven::zap_labels(HH6)) == 2,
        as.numeric(haven::zap_labels(WM17)) == 1
      )

    dur_raw <- as.numeric(haven::zap_labels(df$WB15))
    dur <- clean_duration_mig(dur_raw)
    prev_type <- ifelse(dur_raw %in% c(95, 96), NA_character_, recode_prev_type_mics(df$WB16A, df$WB17))
    prev_reg <- ifelse(dur_raw %in% c(95, 96), NA_real_, as.numeric(haven::zap_labels(df$WB17)))

    cm1 <- as.numeric(haven::zap_labels(df$CM1))
    cm2 <- as.numeric(haven::zap_labels(df$CM2))
    cm5 <- as.numeric(haven::zap_labels(df$CM5))
    cm8 <- as.numeric(haven::zap_labels(df$CM8))

    tibble(
      DHSYEAR = 2018L,
      hv001 = as.numeric(df$HH1),
      hv002 = as.numeric(df$HH2),
      person_line = as.numeric(df$LN),
      w_ind_svy = as.numeric(df$wmweight),
      interview_month = as.numeric(df$WM6M),
      v012 = as.numeric(df$WB4),
      psu = as.numeric(df$HH1),
      stratum = as.numeric(haven::zap_labels(df$stratum)),
      curr_region = as.numeric(haven::zap_labels(df$HH7)),
      v135 = NA_real_,
      v504 = NA_real_,
      has_mig_module = TRUE,
      dur_raw = dur_raw,
      dur = dur,
      prev_type = prev_type,
      prev_type_alt97 = prev_type,
      prev_region = prev_reg,
      ceb = if_else(cm1 == 2, 0, as.numeric(df$CM11)),
      n_ch_home = case_when(cm1 == 2 ~ 0, cm2 == 2 ~ 0, TRUE ~ as.numeric(df$CM3) + as.numeric(df$CM4)),
      n_ch_else = case_when(cm1 == 2 ~ 0, cm5 == 2 ~ 0, TRUE ~ as.numeric(df$CM6) + as.numeric(df$CM7)),
      n_ch_dead = case_when(cm1 == 2 ~ 0, cm8 == 2 ~ 0, TRUE ~ as.numeric(df$CM9) + as.numeric(df$CM10))
    )
  }

  raw_women <- bind_rows(
    map_dfr(c(1997L, 2008L, 2011L, 2013L, 2016L, 2021L), load_ir_wave),
    load_wm_2018()
  )

  # Key uniqueness & age-range assertions before join
  stopifnot(
    anyDuplicated(raw_women[c("DHSYEAR", "hv001", "hv002", "person_line")]) == 0L,
    all(raw_women$v012 >= 15 & raw_women$v012 <= 49),
    all(is.finite(raw_women$w_ind_svy) & raw_women$w_ind_svy > 0),
    all(raw_women$ceb == raw_women$n_ch_home + raw_women$n_ch_else + raw_women$n_ch_dead)
  )

  # Inner join onto matched 10 km spine (retains matched households only)
  joined <- raw_women |>
    inner_join(matched_spine, by = c("DHSYEAR", "hv001", "hv002")) |>
    mutate(
      w_ind = w_ind_svy * w_match,
      res_status = case_when(
        !has_mig_module          ~ "module_absent",
        is.na(dur)               ~ "missing_or_dk",
        dur == 96                ~ "visitor",
        dur == 95                ~ "always_here",
        dur >= 0 & dur < 95      ~ "known_duration",
        TRUE                     ~ "missing_or_dk"
      ),
      is_visitor = if_else(has_mig_module, as.integer(!is.na(dur) & dur == 96), NA_integer_),
      migrant_ever = case_when(
        !has_mig_module          ~ NA_integer_,
        is.na(dur) | dur == 96   ~ NA_integer_,
        dur == 95                ~ 0L,
        dur >= 0 & dur < 95      ~ 1L
      ),
      migrant_recent = case_when(
        !has_mig_module                ~ NA_integer_,
        is.na(dur) | dur == 96         ~ NA_integer_,
        dur >= 0 & dur <= 5            ~ 1L,
        dur == 95 | (dur > 5 & dur < 95) ~ 0L
      ),
      arr_year = if_else(has_mig_module & !is.na(dur) & dur < 95, DHSYEAR - dur, NA_real_),
      arrived_post_2008 = case_when(
        !has_mig_module | is.na(dur) | dur == 96 ~ NA_integer_,
        dur == 95                                ~ 0L,
        arr_year > 2008                          ~ 1L,
        TRUE                                     ~ 0L
      ),
      migrant_recent_urban = case_when(
        is.na(migrant_recent)                    ~ NA_integer_,
        migrant_recent == 0L                     ~ 0L,
        migrant_recent == 1L & prev_type == "urban" ~ 1L,
        migrant_recent == 1L & prev_type %in% c("rural", "abroad") ~ 0L,
        TRUE                                     ~ NA_integer_
      ),
      migrant_recent_urban_alt97 = case_when(
        is.na(migrant_recent)                    ~ NA_integer_,
        migrant_recent == 0L                     ~ 0L,
        migrant_recent == 1L & prev_type_alt97 == "urban" ~ 1L,
        migrant_recent == 1L & prev_type_alt97 %in% c("rural", "abroad") ~ 0L,
        TRUE                                     ~ NA_integer_
      ),
      origin_region_cat = case_when(
        !(DHSYEAR %in% c(2018L, 2021L))          ~ NA_character_,
        is.na(dur) | dur == 96                   ~ NA_character_,
        dur == 95                                ~ "non_migrant",
        prev_region == 96                        ~ "abroad",
        prev_region == 99 | is.na(prev_region)   ~ "dk_nr",
        DHSYEAR == 2021L & prev_region == 10 & curr_region != 10 ~ "antananarivo_extra",
        prev_region == curr_region               ~ "same_region",
        TRUE                                     ~ "other_region"
      ),
      inter_regional = case_when(
        is.na(origin_region_cat) | origin_region_cat == "dk_nr" ~ NA_integer_,
        origin_region_cat %in% c("other_region", "antananarivo_extra", "abroad") ~ 1L,
        TRUE ~ 0L
      ),
      n_ch_surv = n_ch_home + n_ch_else,
      any_ch_else = as.integer(n_ch_else > 0),
      has_surv_child = as.integer(n_ch_surv > 0),
      share_ch_else = if_else(n_ch_surv > 0, n_ch_else / n_ch_surv, NA_real_),
      spouse_away = case_when(
        is.na(v504) ~ NA_integer_,
        v504 == 2   ~ 1L,
        v504 == 1   ~ 0L,
        TRUE        ~ NA_integer_
      )
    )

  stopifnot(
    all(is.finite(joined$w_ind) & joined$w_ind > 0),
    all(joined$ceb == joined$n_ch_home + joined$n_ch_else + joined$n_ch_dead)
  )
  joined
}

# ---------------------------------------------------------------------
# 4. Descriptive age-specific birth-history separation (BR + bh.sav)
#    4 waves: 1997, 2008, 2018, 2021 (descriptive only)
# ---------------------------------------------------------------------
build_descriptive_birth_history <- function(matched_spine) {
  paths <- jde_migration_raw_paths()

  load_br_wave <- function(yr) {
    p <- paths$br[[as.character(yr)]]
    df <- haven::read_dta(p, col_select = c("v001", "v002", "v003", "bidx", "v005", "v025", "b4", "b5", "b8", "b9")) |>
      filter(
        as.numeric(haven::zap_labels(v025)) == 2,
        as.numeric(haven::zap_labels(b5)) == 1
      )
    b9_num <- as.numeric(haven::zap_labels(df$b9))
    tibble(
      DHSYEAR = as.integer(yr),
      hv001 = as.numeric(df$v001),
      hv002 = as.numeric(df$v002),
      mother_line = as.numeric(df$v003),
      bidx = as.numeric(df$bidx),
      w_ind_svy = as.numeric(df$v005) / 1e6,
      child_sex = factor(as.numeric(haven::zap_labels(df$b4)), levels = c(1, 2), labels = c("Male", "Female")),
      child_age = as.numeric(df$b8),
      lives_elsewhere = as.integer(b9_num != 0),
      b9_detail = case_when(
        b9_num == 0 ~ "With respondent",
        b9_num == 1 ~ "With father",
        b9_num == 2 ~ "Other relative",
        b9_num == 3 ~ "Someone else",
        b9_num == 4 ~ "Elsewhere",
        TRUE        ~ NA_character_
      )
    )
  }

  load_bh_2018 <- function() {
    wm_ok <- haven::read_sav(paths$wm_2018, col_select = c("HH1", "HH2", "LN", "HH6", "WM17")) |>
      filter(as.numeric(haven::zap_labels(HH6)) == 2, as.numeric(haven::zap_labels(WM17)) == 1) |>
      transmute(HH1 = as.numeric(HH1), HH2 = as.numeric(HH2), LN = as.numeric(LN))

    df <- haven::read_sav(
      paths$bh_2018,
      col_select = c("HH1", "HH2", "LN", "BHLN", "HH6", "BH3", "BH5", "BH6", "BH7", "wmweight")
    ) |>
      filter(
        as.numeric(haven::zap_labels(HH6)) == 2,
        as.numeric(haven::zap_labels(BH5)) == 1
      ) |>
      mutate(HH1 = as.numeric(HH1), HH2 = as.numeric(HH2), LN = as.numeric(LN)) |>
      semi_join(wm_ok, by = c("HH1", "HH2", "LN"))

    bh7_num <- as.numeric(haven::zap_labels(df$BH7))
    tibble(
      DHSYEAR = 2018L,
      hv001 = df$HH1,
      hv002 = df$HH2,
      mother_line = df$LN,
      bidx = as.numeric(df$BHLN),
      w_ind_svy = as.numeric(df$wmweight),
      child_sex = factor(as.numeric(haven::zap_labels(df$BH3)), levels = c(1, 2), labels = c("Male", "Female")),
      child_age = as.numeric(df$BH6),
      lives_elsewhere = case_when(bh7_num == 2 ~ 1L, bh7_num == 1 ~ 0L, TRUE ~ NA_integer_),
      b9_detail = case_when(bh7_num == 1 ~ "With respondent", bh7_num == 2 ~ "Not with respondent", TRUE ~ NA_character_)
    )
  }

  br_all <- bind_rows(
    map_dfr(c(1997L, 2008L, 2021L), load_br_wave),
    load_bh_2018()
  ) |>
    mutate(
      child_age_grp = factor(
        case_when(
          child_age < 5   ~ "0-4",
          child_age < 15  ~ "5-14",
          child_age < 18  ~ "15-17",
          TRUE            ~ "18+"
        ),
        levels = c("0-4", "5-14", "15-17", "18+")
      )
    ) |>
    inner_join(matched_spine, by = c("DHSYEAR", "hv001", "hv002")) |>
    mutate(w_ind = w_ind_svy * w_match)

  stopifnot(
    anyDuplicated(br_all[c("DHSYEAR", "hv001", "hv002", "mother_line", "bidx")]) == 0L,
    all(is.finite(br_all$w_ind) & br_all$w_ind > 0),
    all(!is.na(br_all$lives_elsewhere))
  )
  br_all
}

# ---------------------------------------------------------------------
# 5. Household roster & demographic proxy outcomes (PR + hl.sav)
#    All 7 waves, 100% of matched households (11,214 HHs)
# ---------------------------------------------------------------------
build_household_roster_outcomes <- function(matched_spine) {
  paths <- jde_migration_raw_paths()

  agg_pr_wave <- function(yr) {
    p <- paths$pr[[as.character(yr)]]
    df <- haven::read_dta(p, col_select = c("hv001", "hv002", "hv025", "hv102", "hv103", "hv104", "hv105")) |>
      filter(as.numeric(haven::zap_labels(hv025)) == 2) |>
      transmute(
        DHSYEAR = as.integer(yr),
        hv001 = as.numeric(hv001),
        hv002 = as.numeric(hv002),
        dejure = as.numeric(haven::zap_labels(hv102)) == 1,
        slept = as.numeric(haven::zap_labels(hv103)) == 1,
        sex = as.numeric(haven::zap_labels(hv104)),
        age = {
          a <- as.numeric(haven::zap_labels(hv105))
          ifelse(a >= 98, NA_real_, a)
        }
      )

    df |>
      group_by(DHSYEAR, hv001, hv002) |>
      summarise(
        n_listed = n(),
        n_dejure = sum(dejure, na.rm = TRUE),
        n_defacto = sum(slept, na.rm = TRUE),
        n_absent_dejure = sum(dejure & !slept, na.rm = TRUE),
        n_visitor = sum(!dejure & slept, na.rm = TRUE),
        n_prime_15_49 = sum(dejure & !is.na(age) & age >= 15 & age <= 49, na.rm = TRUE),
        n_prime_m = sum(dejure & sex == 1 & !is.na(age) & age >= 15 & age <= 49, na.rm = TRUE),
        n_prime_f = sum(dejure & sex == 2 & !is.na(age) & age >= 15 & age <= 49, na.rm = TRUE),
        n_child_0_14 = sum(dejure & !is.na(age) & age < 15, na.rm = TRUE),
        n_youth_15_29 = sum(dejure & !is.na(age) & age >= 15 & age <= 29, na.rm = TRUE),
        n_elderly_50_plus = sum(dejure & !is.na(age) & age >= 50, na.rm = TRUE),
        .groups = "drop"
      )
  }

  agg_hl_2018 <- function() {
    # MICS hl.sav lists usual household members only (HL3 has no visitor code);
    # HL7 == 2 identifies usual members absent the previous night.
    df <- haven::read_sav(paths$hl_2018, col_select = c("HH1", "HH2", "HH6", "HL4", "HL6", "HL7")) |>
      filter(as.numeric(haven::zap_labels(HH6)) == 2) |>
      transmute(
        DHSYEAR = 2018L,
        hv001 = as.numeric(HH1),
        hv002 = as.numeric(HH2),
        dejure = TRUE,
        slept = as.numeric(haven::zap_labels(HL7)) == 1,
        sex = as.numeric(haven::zap_labels(HL4)),
        age = {
          a <- as.numeric(haven::zap_labels(HL6))
          ifelse(a >= 98, NA_real_, a)
        }
      )

    df |>
      group_by(DHSYEAR, hv001, hv002) |>
      summarise(
        n_listed = n(),
        n_dejure = n(),
        n_defacto = sum(slept, na.rm = TRUE),
        n_absent_dejure = sum(!slept, na.rm = TRUE),
        n_visitor = NA_integer_,
        n_prime_15_49 = sum(!is.na(age) & age >= 15 & age <= 49, na.rm = TRUE),
        n_prime_m = sum(sex == 1 & !is.na(age) & age >= 15 & age <= 49, na.rm = TRUE),
        n_prime_f = sum(sex == 2 & !is.na(age) & age >= 15 & age <= 49, na.rm = TRUE),
        n_child_0_14 = sum(!is.na(age) & age < 15, na.rm = TRUE),
        n_youth_15_29 = sum(!is.na(age) & age >= 15 & age <= 29, na.rm = TRUE),
        n_elderly_50_plus = sum(!is.na(age) & age >= 50, na.rm = TRUE),
        .groups = "drop"
      )
  }

  roster_hh <- bind_rows(
    map_dfr(c(1997L, 2008L, 2011L, 2013L, 2016L, 2021L), agg_pr_wave),
    agg_hl_2018()
  )

  stopifnot(anyDuplicated(roster_hh[c("DHSYEAR", "hv001", "hv002")]) == 0L)
  stopifnot(nrow(anti_join(matched_spine, roster_hh, by = c("DHSYEAR", "hv001", "hv002"))) == 0L)

  out <- matched_spine |>
    left_join(roster_hh, by = c("DHSYEAR", "hv001", "hv002")) |>
    mutate(
      prop_male_15_49 = if_else(n_prime_15_49 > 0, n_prime_m / n_prime_15_49, NA_real_),
      any_absent_dejure = if_else(n_dejure > 0, as.integer(n_absent_dejure > 0), NA_integer_),
      share_absent_dejure = if_else(n_dejure > 0, n_absent_dejure / n_dejure, NA_real_),
      female_head = as.integer(hv219 == "Femme")
    )

  stopifnot(nrow(out) == nrow(matched_spine))
  out
}

# ---------------------------------------------------------------------
# 6. Descriptive MICS 2018 parental migration & child fostering (hl.sav)
# ---------------------------------------------------------------------
build_descriptive_mics_parental <- function(matched_spine) {
  paths <- jde_migration_raw_paths()
  sp18 <- matched_spine |> filter(DHSYEAR == 2018L)

  hl <- haven::read_sav(
    paths$hl_2018,
    col_select = c(
      "HH1", "HH2", "HL1", "HH6", "HL6", "HL11",
      "HL12", "HL13", "HL15", "HL16", "HL17", "HL19", "HL20A", "HL20BB"
    )
  ) |>
    filter(
      as.numeric(haven::zap_labels(HH6)) == 2,
      as.numeric(haven::zap_labels(HL11)) == 1
    ) |>
    transmute(
      DHSYEAR = 2018L,
      hv001 = as.numeric(HH1),
      hv002 = as.numeric(HH2),
      person_line = as.numeric(HL1),
      child_age = as.numeric(HL6),
      mother_alive = as.numeric(haven::zap_labels(HL12)) == 1,
      mother_in_hh = as.numeric(haven::zap_labels(HL13)) == 1,
      mother_loc = as.numeric(haven::zap_labels(HL15)),
      father_alive = as.numeric(haven::zap_labels(HL16)) == 1,
      father_in_hh = as.numeric(haven::zap_labels(HL17)) == 1,
      father_loc = as.numeric(haven::zap_labels(HL19)),
      neither_parent_in_hh = as.numeric(haven::zap_labels(HL20A)) == 1,
      reason_parent_migration = trimws(as.character(HL20BB)) == "B"
    ) |>
    inner_join(sp18, by = c("DHSYEAR", "hv001", "hv002"))

  stopifnot(anyDuplicated(hl[c("hv001", "hv002", "person_line")]) == 0L)
  hl
}

# ---------------------------------------------------------------------
# 7. Household residence-history indicators for H1 stayer sensitivity
#    Explicitly separates missing residence information from lifelong
#    residence (dur == 95). Does NOT identify causal effects on stayers.
# ---------------------------------------------------------------------
build_household_stayer_indicators <- function(matched_spine, mig_women) {
  stopifnot(all(c("DHSYEAR", "hv001", "hv002", "has_mig_module", "dur", "is_visitor",
                  "migrant_recent", "arrived_post_2008") %in% names(mig_women)))

  hh_agg <- mig_women |>
    group_by(DHSYEAR, hv001, hv002) |>
    summarise(
      n_women_ir = n(),
      n_women_visitor = sum(is_visitor == 1L, na.rm = TRUE),
      n_women_missing_dur = sum(has_mig_module & is.na(dur), na.rm = TRUE),
      n_women_mig_known = sum(has_mig_module & !is.na(dur) & dur != 96L),
      n_women_always = sum(has_mig_module & !is.na(dur) & dur == 95L),
      n_women_recent5 = sum(migrant_recent == 1L, na.rm = TRUE),
      n_women_post2008 = sum(arrived_post_2008 == 1L, na.rm = TRUE),
      .groups = "drop"
    )

  out <- matched_spine |>
    left_join(hh_agg, by = c("DHSYEAR", "hv001", "hv002")) |>
    mutate(
      has_mig_module = DHSYEAR %in% JDE_MIGRATION_DIRECT_WAVES,
      n_women_ir = coalesce(n_women_ir, 0L),
      has_ir = n_women_ir > 0L,
      n_women_visitor = coalesce(n_women_visitor, 0L),
      n_women_missing_dur = coalesce(n_women_missing_dur, 0L),
      n_women_mig_known = coalesce(n_women_mig_known, 0L),
      n_women_always = coalesce(n_women_always, 0L),
      n_women_recent5 = coalesce(n_women_recent5, 0L),
      n_women_post2008 = coalesce(n_women_post2008, 0L),
      hh_res_status = case_when(
        !has_mig_module         ~ "no_migration_module",
        !has_ir                 ~ "no_eligible_woman_interviewed",
        n_women_mig_known == 0L ~ "only_visitors_or_missing_dur",
        n_women_always == n_women_mig_known ~ "all_always_here",
        n_women_post2008 == 0L  ~ "pre_2008_migrants_only",
        TRUE                    ~ "has_post_2008_migrant"
      ),
      # Logical indicators are NA whenever residence info is unavailable
      # (either module absent, no IR woman in HH, or all women visitors/NA)
      hh_all_always = if_else(
        has_mig_module & n_women_mig_known > 0L,
        n_women_always == n_women_mig_known,
        NA
      ),
      hh_all_always_strict = if_else(
        has_mig_module & has_ir & n_women_visitor == 0L & n_women_missing_dur == 0L,
        n_women_always == n_women_ir,
        NA
      ),
      hh_no_recent5 = if_else(
        has_mig_module & n_women_mig_known > 0L,
        n_women_recent5 == 0L,
        NA
      ),
      hh_no_post2008 = if_else(
        has_mig_module & n_women_mig_known > 0L,
        n_women_post2008 == 0L,
        NA
      )
    )

  stopifnot(
    nrow(out) == nrow(matched_spine),
    all(!is.na(out$hh_res_status))
  )
  out
}
