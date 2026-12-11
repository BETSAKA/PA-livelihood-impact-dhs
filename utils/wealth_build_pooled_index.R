# Final WI_03 production subset. Recodes and PCA copied unchanged.
# No matched data, treatment-group comparisons or sensitivity variants.

suppressPackageStartupMessages({
  library(haven)
  library(dplyr)
  library(tidyr)
  library(purrr)
  library(readr)
  library(survey)
  library(tibble)
  library(stringr)
})

paths <- list(
  `1997` = "data/raw/dhs/DHS_1997/MDHR31DT/MDHR31FL.DTA",
  `2008` = "data/raw/dhs/DHS_2008/MDHR51DT/MDHR51FL.DTA",
  `2011` = "data/raw/dhs/DHS_2011/MDHR61DT/MDHR61FL.DTA",
  `2013` = "data/raw/dhs/DHS_2013/MDHR6ADT/MDHR6AFL.DTA",
  `2016` = "data/raw/dhs/DHS_2016/MDHR71DT/MDHR71FL.DTA",
  `2021` = "data/raw/dhs/DHS_2021/MDHR81DT/MDHR81FL.DTA"
)

# production centile construction, replicated exactly
centile_thresholds <- function(score, cluster, w) {
  des <- svydesign(
    ids = ~cluster,
    weights = ~w,
    data = data.frame(score, cluster, w)
  )
  qs <- svyquantile(
    ~score,
    des,
    quantiles = seq(0.01, 1, 0.01),
    ci = FALSE,
    na.rm = TRUE
  )
  as.numeric(qs[[1]]) + seq_along(qs[[1]]) * 1e-10
}
centile_from_thr <- function(score, thr) {
  as.integer(cut(
    score,
    breaks = c(-Inf, thr),
    labels = 1:100,
    include.lowest = TRUE,
    right = TRUE
  ))
}

scores <- read_csv(file.path(OUT, "household_scores_historical_corrected.csv"), show_col_types = FALSE)
rural <- scores %>%
  filter(hv025 == 2) %>%
  select(wave, hv001, hv002, hv005, hv271, hv271a, corrected_rural_score)

thr_recon <- list()
thr_pub <- list()
cmp_rows <- list()
ref_sample_rows <- list()

for (w in sort(unique(rural$wave))) {
  d <- rural %>% filter(wave == w) %>% mutate(w = hv005 / 1e6)
  stopifnot(all(is.finite(d$corrected_rural_score)))
  thr_recon[[as.character(w)]] <- centile_thresholds(
    d$corrected_rural_score,
    d$hv001,
    d$w
  )
  d$recon_centile <- centile_from_thr(
    d$corrected_rural_score,
    thr_recon[[as.character(w)]]
  )

  # published rural-specific reference, where available
  if (w %in% c(2016, 2021)) {
    dp <- d %>% filter(is.finite(hv271a))
    thr_pub[[as.character(w)]] <- centile_thresholds(dp$hv271a, dp$hv001, dp$w)
    d$pub_centile <- centile_from_thr(d$hv271a, thr_pub[[as.character(w)]])
  } else {
    d$pub_centile <- NA_real_
  }
  cmp_rows[[as.character(w)]] <- d %>%
    select(
      wave,
      hv001,
      hv002,
      hv005,
      recon = corrected_rural_score,
      recon_centile,
      pub_centile
    )
}

cmp <- bind_rows(cmp_rows)

MICS_HH <- "data/raw/mics/2018/SPSS datasets/hh.sav"
mics_raw <- read_spss(MICS_HH, user_na = TRUE)

mics_completed <- mics_raw %>%
  transmute(
    hv001 = as.numeric(PSU),
    hv002 = as.numeric(HH2),
    hv005 = as.numeric(hhweight),
    HH46 = as.numeric(HH46),
    HH6 = as.numeric(HH6),
    wscore = as.numeric(wscore),
    wscorer = as.numeric(wscorer)
  )
stopifnot(!any(duplicated(mics_completed[, c("hv001", "hv002")])))

mics_rural_completed <- mics_completed %>%
  filter(HH46 == 1, HH6 == 2, is.finite(wscorer))

d18 <- mics_rural_completed %>% mutate(w = hv005)
thr_pub[["2018"]] <- centile_thresholds(d18$wscorer, d18$hv001, d18$w)
d18$pub_centile <- centile_from_thr(d18$wscorer, thr_pub[["2018"]])

cmp18 <- d18 %>%
  transmute(
    wave = 2018L,
    hv001,
    hv002,
    hv005,
    recon = NA_real_,
    recon_centile = NA_real_,
    pub_centile
  ) %>%
  bind_rows()

cmp_all <- bind_rows(cmp, cmp18)
ref_samples <- cmp_all %>% count(wave, name = "n_eligible_recon")

`%||%` <- function(a, b) if (is.null(a)) b else a

mk_rule <- function(
  dhs97 = NULL,
  dhs08 = NULL,
  dhs16 = NULL,
  mics = NULL,
  dhs11 = NULL,
  dhs13 = NULL
) {
  out <- list()
  if (!is.null(dhs97)) {
    out[["1997"]] <- dhs97
  }
  out[["2008"]] <- dhs08
  out[["2011"]] <- dhs11 %||% dhs08
  out[["2013"]] <- dhs13 %||% dhs08
  out[["2016"]] <- dhs16 %||% dhs08
  out[["2021"]] <- dhs16 %||% dhs08
  if (!is.null(mics)) {
    out[["2018"]] <- mics
  }
  out
}

WAVES2 <- c("1997", "2008", "2011", "2013", "2016", "2018", "2021")

# ---------------------------------------------------------------------
# C.1  wave data: read once, clean non-response codes BEFORE rules
# ---------------------------------------------------------------------
pool_needed <- c(
  "hv001",
  "hv002",
  "hv005",
  "hv012",
  "hv015",
  "hv025",
  "hv201",
  "hv205",
  "hv206",
  "hv207",
  "hv208",
  "hv209",
  "hv210",
  "hv211",
  "hv212",
  "hv213",
  "hv214",
  "hv215",
  "hv216",
  "hv221",
  "hv225",
  "hv226",
  "hv243a",
  "hv243b",
  "hv243c",
  "hv243d",
  "hv247",
  "hv271",
  "hv271a"
)

# 1997 official score lives in MDWI31FL (same merge as production)
wi97 <- read_dta("data/raw/dhs/DHS_1997/MDWI31DT/MDWI31FL.DTA") %>%
  select(whhid, hv271 = wlthindf) %>%
  mutate(whhid = str_trim(whhid, side = "left"))
add_whhid <- function(d) {
  d %>%
    mutate(
      whhid = paste0(
        hv001,
        str_pad(as.character(hv002), 2, side = "left", pad = " ")
      )
    )
}

clean_dhs_pool <- function(d) {
  d %>%
    mutate(
      # yes/no assets: 9 = non-response -> NA (WI_02 rules coded these 0)
      across(
        any_of(c(
          "hv206",
          "hv207",
          "hv208",
          "hv209",
          "hv210",
          "hv211",
          "hv212",
          "hv221",
          "hv243a",
          "hv243b",
          "hv243c",
          "hv243d",
          "hv247"
        )),
        ~ ifelse(.x == 9, NA, .x)
      ),
      # hv225 (shared toilet) does not exist in the 1997 recode
      across(any_of("hv225"), ~ ifelse(.x == 9, NA, .x)),
      # hv226 (cooking fuel) does not exist in the 1997 recode
      across(any_of("hv226"), ~ ifelse(.x >= 98, NA, .x)),
      across(
        any_of(c("hv201", "hv205", "hv213", "hv214", "hv215")),
        ~ ifelse(.x >= 98, NA, .x)
      )
    )
}

# MICS 2018 cleaning: HH46 == 1 completion, EU4 added, HC19 added
mics_hl <- read_spss("data/raw/mics/2018/SPSS datasets/hl.sav", user_na = TRUE)
hhsize18 <- mics_hl %>% count(HH1, HH2, name = "hhsize")
mics_clean <- mics_raw %>%
  filter(HH46 == 1, HH6 == 2) %>% # completed interviews, rural
  left_join(hhsize18, by = c("HH1", "HH2")) %>%
  transmute(
    hv001 = as.numeric(PSU),
    hv002 = as.numeric(HH2),
    hv005 = as.numeric(hhweight),
    hhsize,
    HC3,
    hv271 = as.numeric(wscore),
    hv271r = as.numeric(wscorer),
    across(c(HC4, HC5, HC6, WS1, WS11), ~ ifelse(.x >= 99, NA, .x)),
    # HC9A-E asked only of households with electricity; the structural
    # skip is coded as non-ownership (DHS diagnostics in Part B)
    across(
      c(HC9A, HC9B, HC9C, HC9D, HC9E),
      ~ ifelse(HC8 == 3 & is.na(.x), 0, .x)
    ),
    across(
      c(
        HC7A,
        HC7B,
        HC7C,
        HC7D,
        HC7E,
        HC7F,
        HC8,
        HC12,
        HC9A,
        HC9B,
        HC9C,
        HC9D,
        HC9E,
        HC10A,
        HC10B,
        HC10C,
        HC10D,
        HC10E,
        HC10G,
        HC10H,
        HC10I,
        HC11,
        HC13,
        HC15,
        HC17,
        WS15,
        HC19
      ),
      ~ ifelse(.x == 9, NA, .x)
    ),
    HC10F = ifelse(HC10F == 9, NA, HC10F), # diagnostics only, not in rules
    EU1 = ifelse(EU1 >= 99, NA, EU1),
    EU4 = ifelse(EU4 >= 99, NA, EU4),
    HC16 = ifelse(HC16 >= 98, NA, HC16),
    across(all_of(paste0("HC18", LETTERS[1:8])), ~ ifelse(.x >= 98, NA, .x))
  )
mics_labels <- lapply(mics_raw, function(x) attr(x, "labels"))

wave_data <- list()
wave_labels <- list()
for (w in setdiff(WAVES2, "2018")) {
  raw <- read_dta(paths[[w]], col_select = any_of(pool_needed))
  wave_labels[[w]] <- lapply(raw, function(x) attr(x, "labels"))
  d <- clean_dhs_pool(raw %>% filter(hv015 == 1, hv025 == 2))
  if (w == "1997") {
    d <- add_whhid(d) %>%
      left_join(wi97, by = "whhid") %>%
      select(-whhid)
  }
  wave_data[[w]] <- d
}
wave_data[["2018"]] <- mics_clean
wave_labels[["2018"]] <- mics_labels

# ---------------------------------------------------------------------
# C.2  pooled rules (revised only where documented problems were found)
# ---------------------------------------------------------------------
# members per sleeping room
rpp_dhs <- paste(
  "(function() {",
  "  r <- ifelse(hv216 == 0 | is.na(hv216), hv012, hv216);",
  "  ifelse(is.na(r) | r >= 99, NA_real_, ifelse(hv012 / r >= 98, NA_real_, hv012 / r))",
  "})()"
)
rpp_mics <- paste(
  "(function() {",
  "  ifelse(is.na(HC3) | HC3 >= 99, NA_real_, ifelse(hhsize / HC3 >= 98, NA_real_, hhsize / HC3))",
  "})()"
)

poolA_rules <- list(
  asset_electricity = mk_rule(
    "hv206 == 1",
    "hv206 == 1",
    mics = "HC8 %in% c(1, 2)"
  ),
  asset_radio = mk_rule("hv207 == 1", "hv207 == 1", mics = "HC7B == 1"),
  asset_television = mk_rule("hv208 == 1", "hv208 == 1", mics = "HC9A == 1"),
  asset_refrigerator = mk_rule("hv209 == 1", "hv209 == 1", mics = "HC9B == 1"),
  asset_bicycle = mk_rule("hv210 == 1", "hv210 == 1", mics = "HC10B == 1"),
  asset_motorcycle = mk_rule("hv211 == 1", "hv211 == 1", mics = "HC10C == 1"),
  asset_car_truck = mk_rule("hv212 == 1", "hv212 == 1", mics = "HC10E == 1"),
  asset_telephone_fixed = mk_rule(
    "hv221 == 1",
    "hv221 == 1",
    mics = "HC7A == 1"
  ),
  water_piped_in = mk_rule("hv201 == 11", "hv201 == 11", mics = "WS1 == 11"),
  water_piped_yard = mk_rule("hv201 == 12", "hv201 == 12", mics = "WS1 == 12"),
  water_piped_public = mk_rule(
    "hv201 == 13",
    "hv201 %in% c(13, 14)",
    mics = "WS1 %in% c(13, 14)"
  ),
  water_borehole = mk_rule(
    "hv201 %in% c(21, 24)",
    "hv201 == 21",
    mics = "WS1 == 21"
  ),
  water_well = mk_rule(
    "hv201 %in% c(22, 23, 25, 26)",
    "hv201 %in% c(31, 32)",
    mics = "WS1 %in% c(31, 32)"
  ),
  water_spring = mk_rule(
    "hv201 == 31",
    "hv201 %in% c(41, 42)",
    mics = "WS1 %in% c(41, 42)"
  ),
  water_surface = mk_rule(
    "hv201 %in% c(32, 33, 34)",
    "hv201 == 43",
    mics = "WS1 == 81"
  ),
  water_rain = mk_rule("hv201 == 41", "hv201 == 51", mics = "WS1 == 51"),
  water_tanker_cart = mk_rule(
    "hv201 == 51",
    "hv201 %in% c(61, 62)",
    mics = "WS1 %in% c(61, 71)"
  ),
  water_bottled = mk_rule(
    "hv201 == 61",
    "hv201 == 71",
    mics = "WS1 %in% c(91, 92)"
  ),
  water_other = mk_rule("hv201 == 96", "hv201 == 96", mics = "WS1 == 96"),
  toilet_flush = mk_rule(
    "hv205 %in% c(10, 11)",
    "hv205 %in% 10:15",
    mics = "WS11 %in% c(11, 12, 13, 14, 18)"
  ),
  toilet_vip = mk_rule("hv205 == 22", "hv205 == 21", mics = "WS11 == 21"),
  toilet_pit = mk_rule(
    "hv205 %in% c(20, 21)",
    "hv205 %in% c(22, 23, 24)",
    dhs16 = "hv205 %in% c(22, 23)",
    mics = "WS11 %in% c(22, 23, 24)"
  ),
  toilet_none_bush = mk_rule(
    "hv205 %in% c(30, 31)",
    "hv205 %in% c(30, 31)",
    mics = "WS11 == 95"
  ),
  # WI_02 revision: composting / bucket / hanging were unmapped in 2008+
  # (3.1% of rural MIS 2016) and broke exhaustiveness of the poolA
  # toilet family; they now fall into the residual category
  toilet_other = mk_rule(
    "hv205 == 96",
    "hv205 %in% c(41, 42, 43, 96)",
    mics = "WS11 %in% c(31, 41, 51, 96)"
  ),
  floor_earth_dung = mk_rule(
    "hv213 %in% c(11, 12)",
    "hv213 %in% c(11, 12)",
    mics = "HC4 %in% c(11, 12)"
  ),
  floor_wood = mk_rule("hv213 == 21", "hv213 == 21", mics = "HC4 == 21"),
  floor_palm_bamboo_mat = mk_rule(
    "hv213 == 22",
    "hv213 %in% c(22, 23)",
    mics = "HC4 %in% c(22, 23)"
  ),
  floor_parquet = mk_rule("hv213 == 31", "hv213 == 31", mics = "HC4 == 31"),
  floor_vinyl = mk_rule("hv213 == 32", "hv213 == 32", mics = "HC4 == 32"),
  floor_tiles = mk_rule("hv213 == 33", "hv213 == 33", mics = "HC4 == 33"),
  floor_cement = mk_rule("hv213 == 34", "hv213 == 34", mics = "HC4 == 34"),
  floor_carpet = mk_rule("hv213 == 35", "hv213 == 35", mics = "HC4 == 35"),
  floor_other = mk_rule("hv213 == 96", "hv213 == 96", mics = "HC4 == 96"),
  cont_persons_per_room = mk_rule(rpp_dhs, rpp_dhs, mics = rpp_mics)
)

poolB_rules <- poolA_rules
# final specification: coarse toilet dummies (flush / VIP / pit) are
# collinear with the shared/private split dummies and are dropped from
# Index B; the disaggregated sanitation indicators are retained
poolB_rules$toilet_flush <- NULL
poolB_rules$toilet_vip <- NULL
poolB_rules$toilet_pit <- NULL
# poolB keeps composting / bucket / hanging as separate categories, so
# its residual toilet category must NOT absorb them (avoid overlap with
# the poolA revision above)
poolB_rules$toilet_other <- mk_rule(dhs08 = "hv205 == 96", mics = "WS11 == 96")
poolB_rules <- c(
  poolB_rules,
  list(
    asset_mobile_phone = mk_rule(dhs08 = "hv243a == 1", mics = "HC12 == 1"),
    asset_watch = mk_rule(dhs08 = "hv243b == 1", mics = "HC10A == 1"),
    asset_animal_cart = mk_rule(dhs08 = "hv243c == 1", mics = "HC10D == 1"),
    # WI_02 revision: HC19 verified to exist -> bank account now pooled
    asset_bank = mk_rule(dhs08 = "hv247 == 1", mics = "HC19 == 1"),
    # WI_02 revision: fuel from EU4 (actual cooking fuel), wood and
    # charcoal now separated; gas/electricity remain stove-type based
    # because EU4 has no such categories
    fuel_electricity = mk_rule(
      dhs08 = "hv226 == 1",
      mics = "ifelse(is.na(EU1), NA_real_, as.numeric(EU1 == 1))"
    ),
    fuel_gas = mk_rule(
      dhs08 = "hv226 %in% c(2, 3, 4)",
      mics = "ifelse(is.na(EU1), NA_real_, ifelse(is.na(EU4), as.numeric(EU1 %in% c(3, 4, 5)), 0))"
    ),
    fuel_kerosene_liquid = mk_rule(
      dhs08 = "hv226 == 5",
      mics = "ifelse(is.na(EU1), NA_real_, ifelse(is.na(EU4), 0, as.numeric(EU4 %in% c(1, 2, 3))))"
    ),
    fuel_charcoal = mk_rule(
      dhs08 = "hv226 == 7",
      mics = "ifelse(is.na(EU1), NA_real_, ifelse(is.na(EU4), 0, as.numeric(EU4 == 5)))"
    ),
    fuel_wood = mk_rule(
      dhs08 = "hv226 == 8",
      mics = "ifelse(is.na(EU1), NA_real_, ifelse(is.na(EU4), 0, as.numeric(EU4 == 6)))"
    ),
    fuel_solid_other = mk_rule(
      dhs08 = "hv226 %in% c(6, 9, 10, 11)",
      mics = "ifelse(is.na(EU1), NA_real_, ifelse(is.na(EU4), 0, as.numeric(EU4 %in% c(4, 7, 8, 9, 10, 11))))"
    ),
    fuel_none = mk_rule(
      dhs08 = "hv226 == 95",
      mics = "ifelse(is.na(EU1), NA_real_, ifelse(is.na(EU4), as.numeric(EU1 == 97), 0))"
    ),
    fuel_other = mk_rule(
      dhs08 = "hv226 == 96",
      mics = "ifelse(is.na(EU1), NA_real_, ifelse(is.na(EU4), as.numeric(EU1 == 2), as.numeric(EU4 == 96)))"
    ),
    toilet_flush_shared = mk_rule(
      dhs08 = "hv205 %in% 10:15 & hv225 == 1",
      mics = "WS11 %in% c(11, 12, 13, 14, 18) & WS15 == 1"
    ),
    toilet_flush_private = mk_rule(
      dhs08 = "hv205 %in% 10:15 & hv225 == 0",
      mics = "WS11 %in% c(11, 12, 13, 14, 18) & WS15 == 2"
    ),
    toilet_vip_shared = mk_rule(
      dhs08 = "hv205 == 21 & hv225 == 1",
      mics = "WS11 == 21 & WS15 == 1"
    ),
    toilet_vip_private = mk_rule(
      dhs08 = "hv205 == 21 & hv225 == 0",
      mics = "WS11 == 21 & WS15 == 2"
    ),
    toilet_pit_slab_shared = mk_rule(
      dhs08 = "hv205 %in% c(22, 23) & hv225 == 1",
      dhs16 = "hv205 == 22 & hv225 == 1",
      mics = "WS11 %in% c(22, 24) & WS15 == 1"
    ),
    toilet_pit_slab_private = mk_rule(
      dhs08 = "hv205 %in% c(22, 23) & hv225 == 0",
      dhs16 = "hv205 == 22 & hv225 == 0",
      mics = "WS11 %in% c(22, 24) & WS15 == 2"
    ),
    toilet_pit_open = mk_rule(
      dhs08 = "hv205 == 24",
      dhs16 = "hv205 == 23",
      mics = "WS11 == 23"
    ),
    toilet_compost = mk_rule(dhs08 = "hv205 == 41", mics = "WS11 == 31"),
    toilet_bucket = mk_rule(dhs08 = "hv205 == 42", mics = "WS11 == 41"),
    toilet_hanging = mk_rule(dhs08 = "hv205 == 43", mics = "WS11 == 51"),
    wall_none = mk_rule(dhs08 = "hv214 == 11", mics = "HC6 == 11"),
    wall_bamboo_palm = mk_rule(dhs08 = "hv214 == 12", mics = "HC6 == 12"),
    wall_earth = mk_rule(dhs08 = "hv214 == 13", mics = "HC6 == 13"),
    wall_mud_stone = mk_rule(
      dhs08 = "hv214 %in% c(21, 22)",
      mics = "HC6 %in% c(21, 22)"
    ),
    wall_salvage_mix = mk_rule(
      dhs08 = "hv214 %in% c(23, 24, 25, 26, 35)",
      dhs11 = "hv214 %in% c(23, 24, 25)",
      dhs13 = "hv214 %in% c(23, 24, 25)",
      mics = "HC6 %in% c(23, 24, 25, 26, 35)"
    ),
    wall_wood_planks = mk_rule(
      dhs08 = "hv214 == 36",
      dhs11 = "hv214 == 35",
      dhs13 = "hv214 == 35",
      mics = "HC6 == 36"
    ),
    wall_metal = mk_rule(
      dhs08 = "hv214 == 37",
      dhs11 = "hv214 == 36",
      dhs13 = "hv214 == 37",
      dhs16 = "hv214 == 37",
      mics = "HC6 == 37"
    ),
    wall_finished = mk_rule(
      dhs08 = "hv214 %in% c(31, 32, 33, 34)",
      dhs11 = "hv214 %in% c(31, 32, 33, 34, 37)", # 2011: 37 = tiles/ceramic
      mics = "HC6 %in% c(31, 32, 33, 34)"
    ),
    wall_other = mk_rule(dhs08 = "hv214 == 96", mics = "HC6 == 96"),
    wall_undetailed = mk_rule(
      dhs08 = "hv214 %in% c(10, 20, 30)",
      mics = "HC6 %in% c(10, 20, 30)"
    ),
    roof_none = mk_rule(dhs08 = "hv215 == 11", mics = "HC5 == 11"),
    roof_natural = mk_rule(
      dhs08 = "hv215 %in% c(12, 13)",
      mics = "HC5 %in% c(12, 13)"
    ),
    roof_mat_palm = mk_rule(
      dhs08 = "hv215 %in% c(21, 22)",
      mics = "HC5 %in% c(21, 22)"
    ),
    roof_planks_cardboard = mk_rule(
      dhs08 = "hv215 %in% c(23, 24)",
      mics = "HC5 %in% c(23, 24)"
    ),
    roof_metal = mk_rule(dhs08 = "hv215 == 31", mics = "HC5 == 31"),
    roof_wood = mk_rule(dhs08 = "hv215 == 32", mics = "HC5 == 32"),
    roof_zinc_fiber = mk_rule(dhs08 = "hv215 == 33", mics = "HC5 == 33"),
    roof_tiles = mk_rule(
      dhs08 = "hv215 %in% c(34, 36)",
      mics = "HC5 %in% c(34, 36)"
    ),
    roof_cement = mk_rule(dhs08 = "hv215 == 35", mics = "HC5 == 35"),
    roof_other = mk_rule(
      dhs08 = "hv215 %in% c(95, 96)",
      mics = "HC5 %in% c(95, 96)"
    ),
    roof_undetailed = mk_rule(
      dhs08 = "hv215 %in% c(10, 20, 30)",
      mics = "HC5 %in% c(10, 20, 30)"
    )
  )
)
# WI_02 revision: hv243d = boat WITH MOTOR in DHS, HC10F = any boat or
# pirogue in MICS 2018 -> not comparable, dropped from the pooled set
poolB_rules$asset_boat_motor <- NULL

# ---------------------------------------------------------------------
# C.3  harmonization
# ---------------------------------------------------------------------
# NA-propagating comparison helpers: `==` and `%in%` differ in their NA
# semantics (NA == 1 is NA but NA %in% c(1) is FALSE), which made rows
# with missing sources look partially mapped. Rules are normalized so
# that any missing source yields NA for every rule that references it.
eq <- function(x, v) ifelse(is.na(x), NA_real_, as.numeric(x == v))
inq <- function(x, v) ifelse(is.na(x), NA_real_, as.numeric(x %in% v))
na_safe_rule <- function(r) {
  r <- gsub(
    "([A-Za-z_][A-Za-z0-9_.]*)\\s*%in%\\s*(c\\([^)]*\\)|[0-9]+:[0-9]+)",
    "inq(\\1, \\2)",
    r
  )
  gsub("([A-Za-z_][A-Za-z0-9_.]*)\\s*==\\s*([0-9]+)", "eq(\\1, \\2)", r)
}

harm_from <- function(d, w, rules) {
  X <- imap_dfc(rules, function(rs, v) {
    r <- rs[[w]]
    val <- if (is.null(r)) {
      rep(NA_real_, nrow(d))
    } else {
      as.numeric(eval(parse(text = na_safe_rule(r)), envir = d))
    }
    tibble(!!v := val)
  })
  bind_cols(
    d %>%
      transmute(wave = as.integer(w), hv001, hv002, hv005) %>%
      bind_cols(d %>% select(any_of(c("hv271", "hv271a", "hv271r")))),
    X
  )
}

cat("-- harmonizing waves (a few minutes) --\n")
poolA_df <- bind_rows(map(
  WAVES2,
  ~ harm_from(wave_data[[.x]], .x, poolA_rules)
))
poolB_df <- bind_rows(map(
  setdiff(WAVES2, "1997"),
  ~ harm_from(wave_data[[.x]], .x, poolB_rules)
))

# ---------------------------------------------------------------------
# C.4  corrected pooled PCA with numerical assertions
# ---------------------------------------------------------------------
pooled_pca1 <- function(pool_df, vars) {
  n0 <- pool_df %>% count(wave, name = "n_rural_completed")
  miss_by_var <- pool_df %>%
    group_by(wave) %>%
    summarise(across(all_of(vars), ~ sum(!is.finite(.x))), .groups = "drop") %>%
    pivot_longer(-wave, names_to = "variable", values_to = "n_missing")
  d <- pool_df %>% filter(if_all(all_of(vars), is.finite))
  d <- d %>%
    group_by(wave) %>%
    mutate(w_norm = hv005 / sum(hv005)) %>%
    ungroup()
  X <- as.matrix(d[, vars])
  wv <- d$w_norm
  sw <- sum(wv)

  checks <- list()
  # positive and finite household weights (raw hv005 and normalized)
  checks$weights_positive_finite <-
    all(is.finite(d$hv005)) &&
    all(d$hv005 > 0) &&
    all(is.finite(wv)) &&
    all(wv > 0)
  # equal total PCA weights across survey waves
  w_wave <- d %>%
    group_by(wave) %>%
    summarise(sw = sum(w_norm), .groups = "drop")
  checks$max_wave_weight_deviation <- max(abs(w_wave$sw - 1))
  checks$wave_weights_equal <- checks$max_wave_weight_deviation < 1e-10

  # CORRECTED standardization (WI_02 `X - mu` recycled column means
  # through the flattened matrix whenever nrow %% ncol != 0)
  mu <- colSums(wv * X) / sw
  Xc <- sweep(X, 2, mu, "-")
  sdv <- sqrt(colSums(wv * Xc^2) / sw)
  dropped <- vars[sdv <= 1e-12]
  vars_keep <- setdiff(vars, dropped)
  Xk <- X[, vars_keep, drop = FALSE]
  mu <- mu[vars_keep]
  sdv <- sdv[vars_keep]
  Z <- sweep(sweep(Xk, 2, mu, "-"), 2, sdv, "/")
  R <- crossprod(Z, Z * wv) / sw

  checks$max_abs_pooled_mean_Z <- max(abs(colSums(wv * Z) / sw))
  checks$pooled_means_zero <- checks$max_abs_pooled_mean_Z < 1e-8
  checks$max_abs_pooled_var_dev <- max(abs(colSums(wv * Z^2) / sw - 1))
  checks$pooled_variances_one <- checks$max_abs_pooled_var_dev < 1e-8
  checks$max_abs_diag_dev <- max(abs(diag(R) - 1))
  checks$correlation_diag_one <- checks$max_abs_diag_dev < 1e-8

  # binary variables: weighted variance == p(1-p) on the RAW scale
  is_bin <- apply(Xk, 2, function(x) all(x %in% c(0, 1)))
  bin_vars <- vars_keep[is_bin]
  if (length(bin_vars) > 0) {
    Xb <- Xk[, bin_vars, drop = FALSE]
    pb <- colSums(wv * Xb) / sw
    vb <- colSums(wv * sweep(Xb, 2, pb, "-")^2) / sw
    checks$max_abs_binary_p1p_dev <- max(abs(vb - pb * (1 - pb)))
    checks$binary_variance_p1p <- checks$max_abs_binary_p1p_dev < 1e-10
    checks$n_binary_vars <- length(bin_vars)
  }

  ev <- eigen(R, symmetric = TRUE)
  l <- ev$vectors[, 1]
  i_el <- match("asset_electricity", vars_keep)
  if (!is.na(i_el) && l[i_el] < 0) {
    l <- -l
  }
  # PC1 scores taken directly from the first eigenvector
  score_raw <- as.vector(Z %*% l)
  wm <- sum(wv * score_raw) / sw
  vsd <- sqrt(sum(wv * (score_raw - wm)^2) / sw)
  checks$rel_vardev_unnorm_pc1 <- abs(vsd^2 - ev$values[1]) / ev$values[1]
  checks$unnorm_pc1_variance_equals_eigenvalue <- checks$rel_vardev_unnorm_pc1 <
    1e-6

  # single fixed normalization: pooled weighted SD units for all waves
  d$score <- (score_raw - wm) / vsd
  checks$abs_pooled_mean_score <- abs(sum(wv * d$score) / sw)
  checks$abs_pooled_var_dev_score <- abs(sum(wv * d$score^2) / sw - 1)
  checks$final_scores_standardized <- checks$abs_pooled_mean_score < 1e-8 &&
    checks$abs_pooled_var_dev_score < 1e-8

  stopifnot(
    checks$weights_positive_finite,
    checks$wave_weights_equal,
    checks$pooled_means_zero,
    checks$pooled_variances_one,
    checks$correlation_diag_one,
    checks$unnorm_pc1_variance_equals_eigenvalue,
    checks$final_scores_standardized
  )
  if (length(bin_vars) > 0) {
    stopifnot(checks$binary_variance_p1p)
  }

  list(
    scored = d,
    fit = list(
      vars = vars_keep,
      loading = l,
      coef_std = l / vsd, # coefficient on the standardized variable
      coef_raw = l / (vsd * sdv), # coefficient on the raw 0/1 variable
      mu = mu,
      sd = sdv,
      score_sd = vsd,
      dropped_constant = dropped,
      eigenvalues = ev$values,
      var_explained = ev$values[1] / sum(ev$values)
    ),
    checks = checks,
    n0 = n0,
    miss_by_var = miss_by_var
  )
}

fitA <- pooled_pca1(poolA_df, names(poolA_rules))
fitB <- pooled_pca1(poolB_df, names(poolB_rules))

cat(
  "Index A: vars kept =",
  length(fitA$fit$vars),
  "; variance explained =",
  round(fitA$fit$var_explained, 4),
  "\n"
)
cat(
  "Index B: vars kept =",
  length(fitB$fit$vars),
  "; variance explained =",
  round(fitB$fit$var_explained, 4),
  "\n"
)

# ---------------------------------------------------------------------
# C.5  pooled outputs (full precision)
# ---------------------------------------------------------------------
coef_out <- bind_rows(
  tibble(
    index = "A",
    variable = fitA$fit$vars,
    loading = fitA$fit$loading,
    coef_std = fitA$fit$coef_std,
    coef_raw = fitA$fit$coef_raw,
    pooled_mean = fitA$fit$mu,
    pooled_sd = fitA$fit$sd
  ),
  tibble(
    index = "B",
    variable = fitB$fit$vars,
    loading = fitB$fit$loading,
    coef_std = fitB$fit$coef_std,
    coef_raw = fitB$fit$coef_raw,
    pooled_mean = fitB$fit$mu,
    pooled_sd = fitB$fit$sd
  )
) %>%
  bind_rows(tibble(
    index = c("A", "B"),
    variable = "(variance explained by PC1)",
    loading = NA_real_,
    coef_std = NA_real_,
    coef_raw = NA_real_,
    pooled_mean = c(fitA$fit$var_explained, fitB$fit$var_explained),
    pooled_sd = c(fitA$fit$score_sd, fitB$fit$score_sd)
  ))
write_csv(coef_out, file.path(OUT, "pooled_index_coefficients.csv"))

scores_out <- bind_rows(
  fitA$scored %>%
    transmute(wave, hv001, hv002, index = "A", score, w_raw = hv005, w_norm),
  fitB$scored %>%
    transmute(wave, hv001, hv002, index = "B", score, w_raw = hv005, w_norm)
)
write_csv(scores_out, file.path(OUT, "pooled_indices_scores.csv"))

excl_out <- bind_rows(
  fitA$n0 %>% mutate(index = "A"),
  fitB$n0 %>% mutate(index = "B")
) %>%
  left_join(
    bind_rows(
      fitA$scored %>% count(wave, index = "A", name = "n_scored"),
      fitB$scored %>% count(wave, index = "B", name = "n_scored")
    ),
    by = c("wave", "index")
  ) %>%
  mutate(n_excluded = n_rural_completed - n_scored)
miss_out <- bind_rows(
  fitA$miss_by_var %>% mutate(index = "A"),
  fitB$miss_by_var %>% mutate(index = "B")
) %>%
  filter(n_missing > 0)
write_csv(excl_out, file.path(OUT, "WI03_pooled_exclusions.csv"))
write_csv(miss_out, file.path(OUT, "WI03_pooled_missing_by_variable.csv"))

# ---------------------------------------------------------------------
# C.5b  household-level export: identifiers + rural-specific centiles +
#       pooled index scores (wide format, one row per household)
# ---------------------------------------------------------------------
hh_export <- cmp_all %>%
  transmute(
    wave,
    hv001,
    hv002,
    hv005,
    recon_rural_centile = recon_centile,
    published_rural_centile = pub_centile
  ) %>%
  left_join(
    fitA$scored %>%
      transmute(
        wave,
        hv001 = as.integer(hv001),
        hv002 = as.integer(hv002),
        score_A = score
      ),
    by = c("wave", "hv001", "hv002")
  ) %>%
  left_join(
    fitB$scored %>%
      transmute(
        wave,
        hv001 = as.integer(hv001),
        hv002 = as.integer(hv002),
        score_B = score
      ),
    by = c("wave", "hv001", "hv002")
  )

# identifier validity and uniqueness before export
stopifnot(!anyNA(hh_export[c("wave", "hv001", "hv002")]))
stopifnot(!any(duplicated(hh_export[c("wave", "hv001", "hv002")])))
stopifnot(all(hh_export$wave %in% as.integer(WAVES2)))
# coverage: one row per eligible rural household in every wave
n_by_wave <- hh_export %>% count(wave)
stopifnot(all(
  n_by_wave$n ==
    ref_samples$n_eligible_recon[match(n_by_wave$wave, ref_samples$wave)]
))
# centile availability: reconstructed everywhere except 2018 (no published
# rural reference exists to threshold against); published only 2016/2018/2021
stopifnot(all(is.finite(hh_export$recon_rural_centile[hh_export$wave != 2018])))
stopifnot(all(is.na(hh_export$recon_rural_centile[hh_export$wave == 2018])))
stopifnot(all(
  is.finite(hh_export$published_rural_centile[
    hh_export$wave %in% c(2016, 2018, 2021)
  ])
))
stopifnot(all(
  is.na(hh_export$published_rural_centile[
    !(hh_export$wave %in% c(2016, 2018, 2021))
  ])
))
# score coverage must equal the complete-case scored counts per index/wave
for (ii in c("A", "B")) {
  sc <- hh_export %>%
    filter(!is.na(.data[[paste0("score_", ii)]])) %>%
    count(wave, name = "n_score")
  ex <- excl_out %>% filter(index == ii) %>% select(wave, n_scored)
  stopifnot(all(sc$n_score == ex$n_scored[match(sc$wave, ex$wave)]))
}
write_csv(hh_export, file.path(OUT, "WI03_household_scores_export.csv"))
cat(
  "\n-- household export: rows =",
  nrow(hh_export),
  "; scored A =",
  sum(!is.na(hh_export$score_A)),
  "; scored B =",
  sum(!is.na(hh_export$score_B)),
  "--\n"
)


# PCA assertion record
assertions_out <- bind_rows(
  tibble(index = "A", check = names(fitA$checks), value = unlist(fitA$checks)),
  tibble(index = "B", check = names(fitB$checks), value = unlist(fitB$checks))
)
write_csv(assertions_out, file.path(OUT, "WI03_pca_assertions.csv"))
stopifnot(length(fitA$fit$vars) == 34L, length(fitB$fit$vars) == 72L)
