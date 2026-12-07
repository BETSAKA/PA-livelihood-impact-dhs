# Within-wave rural-only PCA wealth score construction from raw DHS/MICS files.
# Produces data/derived/wealth_indices/household_scores_historical_corrected.csv.
# No exploratory comparisons or obsolete BEFORE PCA variants.

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(psych)
  library(labelled)
  library(readxl)
})

paths <- list(
  `1997` = "data/raw/dhs/DHS_1997/MDHR31DT/MDHR31FL.DTA",
  `2008` = "data/raw/dhs/DHS_2008/MDHR51DT/MDHR51FL.DTA",
  `2011` = "data/raw/dhs/DHS_2011/MDHR61DT/MDHR61FL.DTA",
  `2013` = "data/raw/dhs/DHS_2013/MDHR6ADT/MDHR6AFL.DTA",
  `2016` = "data/raw/dhs/DHS_2016/MDHR71DT/MDHR71FL.DTA",
  `2021` = "data/raw/dhs/DHS_2021/MDHR81DT/MDHR81FL.DTA"
)

# ---------------------------------------------------------------------
# Helpers
# ---------------------------------------------------------------------

extract_variable_names <- function(file_path, line_range) {
  read_lines(file_path) %>%
    .[line_range[1]:line_range[2]] %>%
    str_c(collapse = " ") %>%
    str_split("\\s+") %>%
    unlist() %>%
    discard(~ .x == "")
}

remove_zero_var <- function(data, var_list) {
  keep <- intersect(var_list, names(data))
  if (length(keep) == 0) {
    return(character(0))
  }
  zv <- data %>%
    select(all_of(keep)) %>%
    summarise(across(everything(), ~ var(.x, na.rm = TRUE))) %>%
    pivot_longer(everything(), names_to = "v", values_to = "var") %>%
    filter(!is.finite(var) | var == 0) %>%
    pull(v)
  setdiff(keep, zv)
}

# [C2] vector-safe availability guard (replaces the scalar-ifelse pattern)
avail01 <- function(data, var) {
  if (var %in% names(data)) {
    dplyr::coalesce(as.integer(data[[var]] == 1), 0L)
  } else {
    NA_integer_
  } # not surveyed: left missing, dropped later (never 0)
}

# [C7] fit 1-component PCA on a correlation matrix; regression coefficients
# b = R^-1 l (SPSS /SAVE REG). The correlation matrix is near-singular
# (mutually exclusive dummy sets summing to ~1), so the solve is ridge-
# regularized; this reproduces the DHS published coefficients to r ~ 0.998.
fit_pca_1 <- function(X) {
  R <- cor(X)
  p <- psych::principal(R, nfactors = 1, rotate = "none")
  l <- as.vector(p$loadings[, 1])
  b <- tryCatch(
    as.vector(solve(R + diag(1e-8, ncol(R))) %*% l),
    error = function(e) as.vector(MASS::ginv(R) %*% l)
  )
  list(loadings = l, coef = b, R = R, vars = colnames(X))
}

orient_sign <- function(fit, anchor) {
  i <- match(anchor, fit$vars)
  if (!is.na(i) && fit$coef[i] < 0) {
    fit$loadings <- -fit$loadings
    fit$coef <- -fit$coef
  }
  fit
}

# [C1][C6][C7] corrected analysis: impute (0 for dummies, mean for
# memsleep) within the ANALYSIS sample, fit PCA, score with regression
# coefficients standardized within the analysis sample.
run_analysis <- function(data, vars, rows, anchor = "electric") {
  vars <- intersect(vars, names(data))
  X <- data[rows, vars, drop = FALSE] %>%
    mutate(across(everything(), as.numeric))
  # memsleep: DHS /MISSING MEANSUB behaviour
  if ("memsleep" %in% names(X)) {
    m <- mean(X$memsleep, na.rm = TRUE)
    X$memsleep[is.na(X$memsleep)] <- if (is.finite(m)) m else 0
  }
  X <- X %>% mutate(across(everything(), ~ replace_na(.x, 0)))
  vars <- remove_zero_var(X, vars) # [C2] not-surveyed/constant vars drop out
  X <- X[, vars, drop = FALSE]
  fit <- orient_sign(fit_pca_1(X), anchor)
  z <- scale(X)
  score <- rep(NA_real_, nrow(data))
  score[rows] <- as.vector(z %*% fit$coef)
  list(fit = fit, score = score)
}

hh_2021 <- read_dta(paths[["2021"]]) %>% filter(hv015 == 1)

dichotomize <- function(data, var, condition, new_var, new_var_label) {
  data %>%
    mutate({{ new_var }} := if_else({{ condition }}, 1, 0, missing = 0)) %>%
    set_variable_labels(!!rlang::ensym(new_var) := new_var_label) %>%
    set_value_labels(!!rlang::ensym(new_var) := c("No" = 0, "Yes" = 1))
}
shared_fac <- function(data, var, new_var, new_var_label) {
  data %>%
    mutate(
      {{ new_var }} := if_else(hv225 == 1 & {{ var }} == 1, 1, 0, missing = 0),
      {{ var }} := if_else(hv225 == 1, 0, {{ var }}, missing = 0)
    ) %>%
    set_variable_labels(!!rlang::ensym(new_var) := new_var_label) %>%
    set_value_labels(!!rlang::ensym(new_var) := c("No" = 0, "Yes" = 1))
}
categorize_livestock <- function(
  data,
  var,
  prefix,
  category_ranges,
  category_labels
) {
  data <- data %>%
    mutate({{ var }} := if_else(is.na({{ var }}) | hv246 != 1, 0, {{ var }}))
  for (i in seq_along(category_ranges)) {
    new_var <- paste0(prefix, "_", i)
    data <- data %>%
      mutate(
        !!sym(new_var) := as.integer(
          {{ var }} >= category_ranges[[i]][1] &
            {{ var }} <= category_ranges[[i]][2]
        )
      ) %>%
      set_variable_labels(!!sym(new_var) := category_labels[i])
  }
  data
}
no2zero <- function(data, new_var, old_var) {
  data %>%
    rename({{ new_var }} := {{ old_var }}) %>%
    mutate({{ new_var }} := if_else(is.na({{ new_var }}), 0, {{ new_var }}))
}

hh_2021_base <- hh_2021 %>%
  # water (per Madagascar DHS 2021 SPSS)
  dichotomize(hv201, hv201 == 11, QH101_11, "Water: piped in dwelling") %>%
  dichotomize(hv201, hv201 == 12, QH101_12, "Water: piped in yard") %>%
  dichotomize(hv201, hv201 == 13, QH101_13, "Water: piped neighbour") %>%
  dichotomize(hv201, hv201 == 14, QH101_14, "Water: public tap") %>%
  dichotomize(hv201, hv201 == 21, QH101_21, "Water: borehole/pump") %>%
  dichotomize(hv201, hv201 == 31, QH101_31, "Water: protected well") %>%
  dichotomize(hv201, hv201 == 32, QH101_32, "Water: unprotected well") %>%
  dichotomize(hv201, hv201 == 41, QH101_41, "Water: protected source") %>%
  dichotomize(hv201, hv201 == 42, QH101_42, "Water: unprotected source") %>%
  dichotomize(hv201, hv201 == 51, QH101_51, "Water: rain") %>%
  dichotomize(hv201, hv201 == 61, QH101_61, "Water: tanker truck") %>%
  dichotomize(hv201, hv201 == 62, QH101_71, "Water: cart with tank") %>%
  dichotomize(hv201, hv201 == 43, QH101_81, "Water: surface") %>%
  dichotomize(hv201, hv201 == 71, QH101_91, "Water: bottled") %>%
  dichotomize(hv201, hv201 == 96, QH101_96, "Water: other") %>%
  dichotomize(hv236, hv236 == 1, QH104A_1, "Water fetcher: adult woman") %>%
  dichotomize(hv236, hv236 == 2, QH104A_2, "Water fetcher: adult man") %>%
  dichotomize(hv236, hv236 == 3, QH104A_3, "Water fetcher: girl") %>%
  dichotomize(hv236, hv236 == 4, QH104A_4, "Water fetcher: boy") %>%
  # toilets
  dichotomize(hv205, hv205 == 11, QH109_11, "Toilet: flush sewer") %>%
  dichotomize(hv205, hv205 == 12, QH109_12, "Toilet: flush septic") %>%
  dichotomize(hv205, hv205 == 13, QH109_13, "Toilet: flush pit") %>%
  dichotomize(hv205, hv205 == 14, QH109_14, "Toilet: flush other") %>%
  dichotomize(hv205, hv205 == 15, QH109_15, "Toilet: flush dk") %>%
  dichotomize(hv205, hv205 == 21, QH109_21, "Toilet: VIP") %>%
  dichotomize(hv205, hv205 == 22, QH109_22, "Toilet: latrine slab") %>%
  dichotomize(hv205, hv205 == 23, QH109_23, "Toilet: latrine open") %>%
  dichotomize(hv205, hv205 == 41, QH109_31, "Toilet: compost") %>%
  dichotomize(hv205, hv205 == 42, QH109_41, "Toilet: bucket") %>%
  dichotomize(hv205, hv205 == 43, QH109_51, "Toilet: suspended") %>%
  dichotomize(hv205, hv205 == 31, QH109_61, "Toilet: none/bush") %>%
  dichotomize(hv205, hv205 == 96, QH109_96, "Toilet: other") %>%
  shared_fac(QH109_11, QH109_11_sh, "Toilet shared: flush sewer") %>%
  shared_fac(QH109_12, QH109_12_sh, "Toilet shared: flush septic") %>%
  shared_fac(QH109_13, QH109_13_sh, "Toilet shared: flush pit") %>%
  shared_fac(QH109_14, QH109_14_sh, "Toilet shared: flush other") %>%
  shared_fac(QH109_15, QH109_15_sh, "Toilet shared: flush dk") %>%
  shared_fac(QH109_21, QH109_21_sh, "Toilet shared: VIP") %>%
  shared_fac(QH109_22, QH109_22_sh, "Toilet shared: slab") %>%
  shared_fac(QH109_23, QH109_23_sh, "Toilet shared: open") %>%
  shared_fac(QH109_31, QH109_31_sh, "Toilet shared: compost") %>%
  shared_fac(QH109_41, QH109_41_sh, "Toilet shared: bucket") %>%
  shared_fac(QH109_51, QH109_51_sh, "Toilet shared: suspended") %>%
  shared_fac(QH109_96, QH109_96_sh, "Toilet shared: other") %>%
  # cooking fuel
  dichotomize(hv226, hv226 == 1, QH113_1, "Fuel: electricity") %>%
  dichotomize(hv226, hv226 == 2, QH113_2, "Fuel: LPG") %>%
  dichotomize(hv226, hv226 == 3, QH113_3, "Fuel: natural gas") %>%
  dichotomize(hv226, hv226 == 4, QH113_4, "Fuel: biogas") %>%
  dichotomize(hv226, hv226 == 5, QH113_5, "Fuel: kerosene") %>%
  dichotomize(hv226, hv226 == 6, QH113_6, "Fuel: coal") %>%
  dichotomize(hv226, hv226 == 7, QH113_7, "Fuel: charcoal") %>%
  dichotomize(hv226, hv226 == 8, QH113_8, "Fuel: wood") %>%
  dichotomize(hv226, hv226 == 9, QH113_9, "Fuel: straw") %>%
  dichotomize(hv226, hv226 == 10, QH113_10, "Fuel: agricultural crop") %>%
  dichotomize(hv226, hv226 == 95, QH113_95, "Fuel: no food cooked") %>%
  dichotomize(
    hv226,
    hv226 == 11 | hv226 == 96,
    QH113_96,
    "Fuel: other/dung"
  ) %>%
  # livestock
  categorize_livestock(
    hv246b,
    "QH118A",
    list(c(1, 4), c(5, 9), c(10, 98)),
    c("Cows 1-4", "Cows 5-9", "Cows 10+")
  ) %>%
  categorize_livestock(
    hv246g,
    "QH118B",
    list(c(1, 4), c(5, 9), c(10, 98)),
    c("Zebu 1-4", "Zebu 5-9", "Zebu 10+")
  ) %>%
  categorize_livestock(
    hv246c,
    "QH118C",
    list(c(1, 4), c(5, 9), c(10, 98)),
    c("Horses 1-4", "Horses 5-9", "Horses 10+")
  ) %>%
  categorize_livestock(
    hv246d,
    "QH118D",
    list(c(1, 4), c(5, 9), c(10, 98)),
    c("Goats 1-4", "Goats 5-9", "Goats 10+")
  ) %>%
  categorize_livestock(
    hv246e,
    "QH118E",
    list(c(1, 4), c(5, 9), c(10, 98)),
    c("Sheep 1-4", "Sheep 5-9", "Sheep 10+")
  ) %>%
  categorize_livestock(
    hv246f,
    "QH118F",
    list(c(1, 9), c(10, 29), c(30, 98)),
    c("Poultry 1-9", "Poultry 10-29", "Poultry 30+")
  ) %>%
  categorize_livestock(
    hv246h,
    "QH118G",
    list(c(1, 4), c(5, 9), c(10, 98)),
    c("Ducks 1-4", "Ducks 5-9", "Ducks 10+")
  ) %>%
  categorize_livestock(
    hv246i,
    "QH118H",
    list(c(1, 4), c(5, 9), c(10, 98)),
    c("Pigs 1-4", "Pigs 5-9", "Pigs 10+")
  ) %>%
  # land
  mutate(
    landarea = hv245,
    landarea = if_else(is.na(hv245) | hv245 >= 99.8, 99.9, landarea),
    landarea = if_else(is.na(hv244) | hv244 != 1, 0, landarea)
  ) %>%
  # household assets
  no2zero(QH121A, hv206) %>%
  no2zero(QH121B, hv207) %>%
  no2zero(QH121C, hv208) %>%
  no2zero(QH121D, hv221) %>%
  no2zero(QH121E, hv243e) %>%
  no2zero(QH121F, hv209) %>%
  no2zero(QH121G, sh121g) %>%
  no2zero(QH121H, sh121h) %>%
  no2zero(QH121I, sh121i) %>%
  no2zero(QH121J, sh121j) %>%
  no2zero(QH121K, sh121k) %>%
  no2zero(QH121L, sh121l) %>%
  no2zero(QH121M, sh121m) %>%
  no2zero(QH121N, sh121n) %>%
  # personal assets
  no2zero(QH122A, hv243b) %>% # watch
  no2zero(QH122B, hv243a) %>% # mobile telephone
  no2zero(QH122C, hv210) %>%
  no2zero(QH122D, hv211) %>%
  no2zero(QH122E, hv243c) %>%
  no2zero(QH122F, hv212) %>%
  no2zero(QH122G, hv243d) %>%
  no2zero(QH123, hv247) %>%
  # materials
  dichotomize(hv213, hv213 == 11, QH142_11, "Floor: earth/sand") %>%
  dichotomize(hv213, hv213 == 12, QH142_12, "Floor: dung") %>%
  dichotomize(hv213, hv213 == 21, QH142_21, "Floor: wood planks") %>%
  dichotomize(hv213, hv213 == 22, QH142_22, "Floor: palm/bamboo") %>%
  dichotomize(hv213, hv213 == 23, QH142_23, "Floor: mats") %>%
  dichotomize(hv213, hv213 == 31, QH142_31, "Floor: parquet") %>%
  dichotomize(hv213, hv213 == 32, QH142_32, "Floor: vinyl") %>%
  dichotomize(hv213, hv213 == 33, QH142_33, "Floor: tiles") %>%
  dichotomize(hv213, hv213 == 34, QH142_34, "Floor: cement") %>%
  dichotomize(hv213, hv213 == 35, QH142_35, "Floor: carpet") %>%
  dichotomize(hv213, hv213 == 96, QH142_96, "Floor: other") %>%
  dichotomize(hv215, hv215 == 11, QH143_11, "Roof: none") %>%
  dichotomize(hv215, hv215 == 12, QH143_12, "Roof: thatch") %>%
  dichotomize(hv215, hv215 == 13, QH143_13, "Roof: earth bumps") %>%
  dichotomize(hv215, hv215 == 21, QH143_21, "Roof: mat") %>%
  dichotomize(hv215, hv215 == 22, QH143_22, "Roof: palm/bamboo") %>%
  dichotomize(hv215, hv215 == 23, QH143_23, "Roof: wood planks") %>%
  dichotomize(hv215, hv215 == 24, QH143_24, "Roof: cardboard") %>%
  dichotomize(hv215, hv215 == 31, QH143_31, "Roof: sheet metal") %>%
  dichotomize(hv215, hv215 == 32, QH143_32, "Roof: wood") %>%
  dichotomize(hv215, hv215 == 33, QH143_33, "Roof: zinc/fibre") %>%
  dichotomize(hv215, hv215 == 34, QH143_34, "Roof: tiles") %>%
  dichotomize(hv215, hv215 == 35, QH143_35, "Roof: cement") %>%
  dichotomize(hv215, hv215 == 36, QH143_36, "Roof: shingles") %>%
  dichotomize(hv215, hv215 == 96, QH143_96, "Roof: other") %>%
  dichotomize(hv214, hv214 == 11, QH144_11, "Wall: none") %>%
  dichotomize(hv214, hv214 == 12, QH144_12, "Wall: bamboo/palm") %>%
  dichotomize(hv214, hv214 == 13, QH144_13, "Wall: earth") %>%
  dichotomize(hv214, hv214 == 21, QH144_21, "Wall: bamboo w/ mud") %>%
  dichotomize(hv214, hv214 == 22, QH144_22, "Wall: stone w/ mud") %>%
  dichotomize(hv214, hv214 == 23, QH144_23, "Wall: uncovered adobe") %>%
  dichotomize(hv214, hv214 == 24, QH144_24, "Wall: plywood") %>%
  dichotomize(hv214, hv214 == 25, QH144_25, "Wall: cardboard") %>%
  dichotomize(hv214, hv214 == 26, QH144_26, "Wall: salvaged wood") %>%
  dichotomize(hv214, hv214 == 31, QH144_31, "Wall: cement") %>%
  dichotomize(hv214, hv214 == 32, QH144_32, "Wall: stone w/ lime") %>%
  dichotomize(hv214, hv214 == 33, QH144_33, "Wall: bricks") %>%
  dichotomize(hv214, hv214 == 34, QH144_34, "Wall: cement blocks") %>%
  dichotomize(hv214, hv214 == 35, QH144_35, "Wall: covered adobe") %>%
  dichotomize(hv214, hv214 == 36, QH144_36, "Wall: wood planks") %>%
  dichotomize(hv214, hv214 == 37, QH144_37, "Wall: sheet metal") %>%
  dichotomize(hv214, hv214 == 96, QH144_96, "Wall: other") %>%
  mutate(
    hv216 = if_else(is.na(hv216) | hv216 == 0, hv012, hv216),
    memsleep = trunc(hv012 / hv216),
    memsleep = if_else(
      is.na(hv216) | hv216 >= 99 | memsleep >= 98,
      NA_real_,
      memsleep
    ),
    urban = as.integer(hv025 == 1),
    rural = as.integer(hv025 == 2),
    LAND = if_else(is.na(hv244), 0, hv244)
  )

# DOMESTIC / HOUSE from IR and MR (as in the historical notebook)
ir_2021 <- read_dta(
  "data/raw/dhs/DHS_2021/MDIR81DT/MDIR81FL.DTA",
  col_select = c("v000", "v001", "v002", "v150", "v717", "v745a")
)
mr_2021 <- read_dta(
  "data/raw/dhs/DHS_2021/MDMR81DT/MDMR81FL.DTA",
  col_select = c("mv000", "mv001", "mv002", "mv150", "mv717", "mv745a")
)
domestic_ir <- ir_2021 %>%
  filter(v150 == 12) %>%
  group_by(v001, v002) %>%
  summarise(
    DOMESTIC_IR = as.integer(any(v717 == 6, na.rm = TRUE)),
    .groups = "drop"
  )
domestic_mr <- mr_2021 %>%
  filter(mv150 == 12) %>%
  group_by(mv001, mv002) %>%
  summarise(
    DOMESTIC_MR = as.integer(any(mv717 == 6, na.rm = TRUE)),
    .groups = "drop"
  )
house_ir <- ir_2021 %>%
  group_by(v001, v002) %>%
  summarise(
    HOUSE_IR = as.integer(any(v745a > 0, na.rm = TRUE)),
    .groups = "drop"
  )
house_mr <- mr_2021 %>%
  group_by(mv001, mv002) %>%
  summarise(
    HOUSE_MR = as.integer(any(mv745a > 0, na.rm = TRUE)),
    .groups = "drop"
  )
rm(ir_2021, mr_2021)

hh_2021_rec <- hh_2021_base %>%
  mutate(DOMESTIC = 0L) %>%
  left_join(domestic_ir, by = c("hv001" = "v001", "hv002" = "v002")) %>%
  left_join(domestic_mr, by = c("hv001" = "mv001", "hv002" = "mv002")) %>%
  mutate(
    DOMESTIC = as.integer(
      coalesce(DOMESTIC_IR, 0L) + coalesce(DOMESTIC_MR, 0L) > 0
    )
  ) %>%
  dplyr::select(-starts_with("DOMESTIC_")) %>%
  left_join(house_ir, by = c("hv001" = "v001", "hv002" = "v002")) %>%
  left_join(house_mr, by = c("hv001" = "mv001", "hv002" = "mv002")) %>%
  mutate(
    HOUSE = as.integer(coalesce(HOUSE_IR, 0L) + coalesce(HOUSE_MR, 0L) > 0)
  ) %>%
  dplyr::select(-starts_with("HOUSE_"))

dhs_spss_path <- "data/raw/dhs/DHS_wealth_index/Madagascar DHS 2021.sps.txt"
common_pca_vars <- extract_variable_names(dhs_spss_path, c(407, 415))
urban_pca_vars <- extract_variable_names(dhs_spss_path, c(445, 457))
rural_pca_vars <- extract_variable_names(dhs_spss_path, c(487, 499))

nat21 <- run_analysis(
  hh_2021_rec,
  common_pca_vars,
  seq_len(nrow(hh_2021_rec)),
  anchor = "QH121A"
)
hh21a <- hh_2021_rec %>% mutate(factor_score = nat21$score)
rur21 <- run_analysis(
  hh_2021_rec,
  rural_pca_vars,
  which(hh_2021_rec$hv025 == 2),
  anchor = "QH121A"
)
urb21 <- run_analysis(
  hh_2021_rec,
  urban_pca_vars,
  which(hh_2021_rec$hv025 == 1),
  anchor = "QH121A"
)
hh21a <- hh21a %>% mutate(rurscore = rur21$score, urbscore = urb21$score)

hh_2008 <- read_dta(paths[["2008"]]) %>% filter(hv015 == 1)

recode_2008 <- function(hh) {
  hh %>%
    mutate(
      h2oires = if_else(hv201 == 11, 1, 0),
      h2oyard = if_else(hv201 == 12, 1, 0),
      h2opub = if_else(hv201 == 13, 1, 0),
      h2owell = if_else(hv201 == 21, 1, 0),
      h2opwell = if_else(hv201 == 31, 1, 0),
      h2ouwell = if_else(hv201 == 32, 1, 0),
      h2spring = if_else(hv201 %in% c(41, 42), 1, 0),
      h2osurf = if_else(hv201 == 43, 1, 0),
      h2ooth = if_else(hv201 > 50 & hv201 < 97, 1, 0),
      flushp = if_else((hv205 > 10 & hv205 < 15) & hv225 == 0, 1, 0),
      flushs = if_else((hv205 > 10 & hv205 < 15) & hv225 == 1, 1, 0),
      latvipp = if_else(hv205 == 21 & hv225 == 0, 1, 0),
      latvips = if_else(hv205 == 21 & hv225 == 1, 1, 0),
      latslbp = if_else(hv205 %in% c(22, 23) & hv225 == 0, 1, 0),
      latslbs = if_else(hv205 %in% c(22, 23) & hv225 == 1, 1, 0),
      latopp = if_else(hv205 == 24 & hv225 == 0, 1, 0),
      latops = if_else(hv205 == 24 & hv225 == 1, 1, 0),
      latbush = if_else(hv205 == 31, 1, 0),
      latothp = if_else((hv205 > 40 & hv205 < 44) & hv225 == 0, 1, 0),
      latoths = if_else((hv205 > 40 & hv205 < 44) & hv225 == 1, 1, 0),
      electric = if_else(hv206 == 1, 1, 0),
      radio = if_else(hv207 == 1, 1, 0),
      tv = if_else(hv208 == 1, 1, 0),
      fridge = if_else(hv209 == 1, 1, 0),
      bicycle = if_else(hv210 == 1, 1, 0),
      motobk = if_else(hv211 == 1, 1, 0),
      car = if_else(hv212 == 1, 1, 0),
      mphone = if_else(hv243a == 1, 1, 0),
      watch = if_else(hv243b == 1, 1, 0),
      bank = if_else(hv247 == 1, 1, 0),
      dirtfloo = if_else(hv213 %in% c(11, 12), 1, 0),
      plnkfloo = if_else(hv213 == 21, 1, 0),
      palmfloo = if_else(hv213 == 22, 1, 0),
      matfloo = if_else(hv213 %in% c(23, 96), 1, 0),
      parqfloo = if_else(hv213 == 31, 1, 0),
      vinfloo = if_else(hv213 == 32, 1, 0),
      tilefloo = if_else(hv213 == 33, 1, 0),
      cemtfloo = if_else(hv213 == 34, 1, 0),
      carpfloo = if_else(hv213 == 35, 1, 0),
      cookelec = if_else(hv226 == 1, 1, 0),
      cooklpg = if_else(hv226 %in% c(2, 3, 4, 5), 1, 0),
      cookcoal = if_else(hv226 %in% c(6, 7), 1, 0),
      cookwood = if_else(hv226 == 8, 1, 0),
      cookstrw = if_else(hv226 %in% c(9, 10, 11), 1, 0),
      cooknone = if_else(hv226 %in% c(95, 96), 1, 0),
      grnwall = if_else(hv214 == 12, 1, 0),
      dirtwall = if_else(hv214 %in% c(11, 13), 1, 0),
      bamwall = if_else(hv214 %in% c(21, 22), 1, 0),
      rwdwall = if_else(hv214 %in% c(23, 24, 25, 26), 1, 0),
      cmtwall = if_else(hv214 == 31, 1, 0),
      stncwall = if_else(hv214 == 32, 1, 0),
      brckwall = if_else(hv214 == 33, 1, 0),
      blckwall = if_else(hv214 == 34, 1, 0),
      woodwall = if_else(hv214 == 36, 1, 0),
      othwall = if_else(hv214 == 96, 1, 0),
      natroof = if_else(hv215 %in% c(11, 12), 1, 0),
      sodroof = if_else(hv215 == 13, 1, 0),
      rudroof = if_else(hv215 %in% c(21, 22, 24), 1, 0),
      plnkroof = if_else(hv215 == 23, 1, 0),
      ironroof = if_else(hv215 %in% c(31, 95, 96), 1, 0),
      woodroof = if_else(hv215 == 32, 1, 0),
      cemtroof = if_else(hv215 %in% c(33, 35, 36), 1, 0),
      tileroof = if_else(hv215 == 34, 1, 0),
      hv216 = if_else(is.na(hv216) | hv216 == 0, hv012, hv216),
      memsleep = if_else(
        is.na(hv216) | hv216 >= 99 | (hv012 / hv216) >= 98,
        NA_real_,
        trunc(hv012 / hv216)
      ),
      hhmemwt = hv005 / 1e6 * hv012,
      wt = hv005 / 1e6
    )
}
hh_2008_rec <- recode_2008(hh_2008)

dich_vars_2008 <- c(
  "h2oires",
  "h2oyard",
  "h2opub",
  "h2owell",
  "h2opwell",
  "h2ouwell",
  "h2spring",
  "h2osurf",
  "h2ooth",
  "flushp",
  "flushs",
  "latvipp",
  "latvips",
  "latslbp",
  "latslbs",
  "latopp",
  "latops",
  "latbush",
  "latothp",
  "latoths",
  "electric",
  "radio",
  "tv",
  "fridge",
  "bicycle",
  "motobk",
  "car",
  "mphone",
  "watch",
  "bank",
  "memsleep",
  "dirtfloo",
  "plnkfloo",
  "palmfloo",
  "matfloo",
  "parqfloo",
  "vinfloo",
  "tilefloo",
  "cemtfloo",
  "carpfloo",
  "cookelec",
  "cooklpg",
  "cookcoal",
  "cookwood",
  "cookstrw",
  "cooknone",
  "grnwall",
  "dirtwall",
  "bamwall",
  "rwdwall",
  "cmtwall",
  "stncwall",
  "brckwall",
  "blckwall",
  "woodwall",
  "othwall",
  "natroof",
  "sodroof",
  "rudroof",
  "plnkroof",
  "ironroof",
  "woodroof",
  "cemtroof",
  "tileroof"
)
animal_vars_2008 <- c(
  "hv246a",
  "hv246b",
  "hv246c",
  "hv246d",
  "hv246e",
  "hv246f",
  "hv246g",
  "hv246h"
)
all_vars_2008 <- c(dich_vars_2008, animal_vars_2008)

# livestock missing -> 0 (DHS 2008 SPSS rule), same in both variants
hh_2008_rec <- hh_2008_rec %>%
  mutate(across(
    all_of(intersect(animal_vars_2008, names(.))),
    ~ if_else(is.na(.x), 0, .x)
  ))


nat08 <- run_analysis(
  hh_2008_rec,
  all_vars_2008,
  seq_len(nrow(hh_2008_rec)),
  anchor = "electric"
)
hh08a <- hh_2008_rec %>% mutate(factor_score = nat08$score)
rur08 <- run_analysis(
  hh_2008_rec,
  all_vars_2008,
  which(hh_2008_rec$hv025 == 2),
  anchor = "electric"
)
hh08a <- hh08a %>% mutate(rurscore = rur08$score)

hh_1997_raw <- read_dta(paths[["1997"]])

recode_1997 <- function(hh) {
  hh %>%
    mutate(
      fown = if_else(hv205 %in% c(10, 11), 1, 0),
      latpit = if_else(hv205 %in% c(20, 21), 1, 0),
      latvip = if_else(hv205 == 22, 1, 0),
      latother = if_else(hv205 == 96, 1, 0),
      latbush = if_else(hv205 == 31, 1, 0),
      phone = if_else(hv221 == 1, 1, 0),
      h2oires = if_else(hv201 == 11, 1, 0),
      h2oiwell = if_else(hv201 == 22, 1, 0),
      h2osurf = if_else(hv201 %in% c(31, 32, 33, 34), 1, 0),
      h2ooth = if_else(hv201 > 51, 1, 0),
      h2ocessi = if_else(hv201 == 23, 1, 0),
      h2orain = if_else(hv201 == 41, 1, 0),
      h2opub = if_else(hv201 == 13, 1, 0),
      h2ocesso = if_else(hv201 == 26, 1, 0),
      h2oores = if_else(hv201 == 12, 1, 0),
      h2bores = if_else(hv201 == 21, 1, 0),
      h2oboout = if_else(hv201 == 24, 1, 0),
      h2oowell = if_else(hv201 == 25, 1, 0),
      h2otruck = if_else(hv201 == 51, 1, 0),
      electric = if_else(hv206 == 1, 1, 0),
      radio = if_else(hv207 == 1, 1, 0),
      tv = if_else(hv208 == 1, 1, 0),
      fridge = if_else(hv209 == 1, 1, 0),
      bicycle = if_else(hv210 == 1, 1, 0),
      motobk = if_else(hv211 == 1, 1, 0),
      car = if_else(hv212 == 1, 1, 0),
      dirtfloo = if_else(hv213 %in% c(11, 12), 1, 0),
      woodfloo = if_else(hv213 == 21, 1, 0),
      palmfloo = if_else(hv213 == 22, 1, 0),
      parqfloo = if_else(hv213 == 31, 1, 0),
      vinfloo = if_else(hv213 == 32, 1, 0),
      tilefloo = if_else(hv213 == 33, 1, 0),
      cemtfloo = if_else(hv213 == 34, 1, 0),
      carpfloo = if_else(hv213 == 35, 1, 0),
      othfloor = if_else(hv213 == 96, 1, 0),
      hv216 = if_else(is.na(hv216) | hv216 == 0, hv012, hv216),
      memsleep = if_else(
        is.na(hv216) | hv216 >= 99 | (hv012 / hv216) >= 98,
        NA_real_,
        trunc(hv012 / hv216)
      ),
      hhmemwt = hv005 / 1e6 * hv012,
      wt = hv005 / 1e6
    )
}

# ownland from the IR (historical construction, kept)
ir_1997 <- read_dta(
  "data/raw/dhs/DHS_1997/MDIR31DT/MDIR31FL.DTA",
  col_select = c("v000", "v001", "v002", "v707", "v740")
)
ownland_hh <- ir_1997 %>%
  transmute(
    v001,
    v002,
    own_land_partner = if_else(v707 %in% c(1, 2), 1L, 0L),
    own_land_resp = if_else(v740 %in% c(1, 2), 1L, 0L)
  ) %>%
  group_by(v001, v002) %>%
  summarise(
    ownland = as.integer(
      sum(own_land_partner + own_land_resp, na.rm = TRUE) > 0
    ),
    .groups = "drop"
  )
rm(ir_1997)

pca_loading_dhs_1997 <- tibble::tribble(
  ~code      , ~dhs_coef ,
  "electric" ,  0.15080  , "radio"    ,  0.10360 , "tv"       ,  0.13631 , "fridge"   ,  0.08574 ,
  "bicycle"  ,  0.04035  , "motobk"   ,  0.04297 , "car"      ,  0.07643 , "phone"    ,  0.06839 ,
  "ownland"  , -0.09713  , "memsleep" , -0.05370 ,
  "h2oires"  ,  0.11394  , "h2oiwell" ,  0.01202 , "h2osurf"  , -0.10437 , "h2ooth"   , -0.00177 ,
  "fown"     ,  0.09723  , "h2ocessi" ,  0.00524 , "latbush"  , -0.12692 , "latother" ,  0.00208 ,
  "dirtfloo" , -0.00042  , "woodfloo" ,  0.03547 , "cemtfloo" ,  0.08999 , "othfloor" , -0.00141 ,
  "h2orain"  , -0.00163  , "h2opub"   ,  0.08025 , "h2ocesso" , -0.02915 ,
  "latpit"   ,  0.08954  , "latvip"   ,  0.00948 , "parqfloo" ,  0.07280 , "tilefloo" ,  0.03367 ,
  "palmfloo" , -0.12683  , "carpfloo" ,  0.01799 , "h2oores"  ,  0.01861 , "h2bores"  ,  0.01642 ,
  "h2oboout" , -0.01110  , "h2oowell" , -0.00205 , "h2otruck" , -0.00265
)
vars_1997 <- pca_loading_dhs_1997$code

hh_1997_rec <- recode_1997(hh_1997_raw %>% filter(hv015 == 1)) %>%
  left_join(ownland_hh, by = c("hv001" = "v001", "hv002" = "v002")) %>%
  mutate(ownland = if_else(is.na(ownland), 0, ownland))
nat97 <- run_analysis(
  hh_1997_rec,
  vars_1997,
  seq_len(nrow(hh_1997_rec)),
  anchor = "electric"
)
hh97a <- hh_1997_rec %>% mutate(factor_score = nat97$score)
rur97 <- run_analysis(
  hh_1997_rec,
  vars_1997,
  which(hh_1997_rec$hv025 == 2),
  anchor = "electric"
)
hh97a <- hh97a %>% mutate(rurscore = rur97$score)

hh_2016_raw <- read_dta(paths[["2016"]])

common_pca_vars_2016 <- c(
  "QH101_11",
  "QH101_12",
  "QH101_13",
  "QH101_14",
  "QH101_21",
  "QH101_31",
  "QH101_32",
  "QH101_41",
  "QH101_42",
  "QH101_71",
  "QH101_81",
  "QH101_96",
  "QH109_11",
  "QH109_12",
  "QH109_13",
  "QH109_14",
  "QH109_21",
  "QH109_22",
  "QH109_23",
  "QH109_31",
  "QH109_41",
  "QH109_51",
  "QH109_61",
  "QH109_11_sh",
  "QH109_12_sh",
  "QH109_13_sh",
  "QH109_14_sh",
  "QH109_21_sh",
  "QH109_22_sh",
  "QH109_23_sh",
  "QH109_31_sh",
  "QH109_41_sh",
  "QH109_51_sh",
  "QH113_1",
  "QH113_2",
  "QH113_4",
  "QH113_6",
  "QH113_7",
  "QH113_8",
  "QH113_9",
  "QH113_10",
  "QH113_95",
  "QH119A",
  "QH119B",
  "QH119C",
  "QH119D",
  "QH119E",
  "QH119F",
  "QH120A",
  "QH120B",
  "QH120C",
  "QH120D",
  "QH120E",
  "QH120F",
  "QH120G",
  "QH121",
  "QH148_11",
  "QH148_12",
  "QH148_21",
  "QH148_22",
  "QH148_23",
  "QH148_31",
  "QH148_32",
  "QH148_33",
  "QH148_34",
  "QH148_35",
  "QH148_96",
  "QH149_12",
  "QH149_13",
  "QH149_21",
  "QH149_22",
  "QH149_23",
  "QH149_31",
  "QH149_32",
  "QH149_33",
  "QH149_34",
  "QH149_35",
  "QH149_96",
  "QH150_12",
  "QH150_13",
  "QH150_21",
  "QH150_22",
  "QH150_23",
  "QH150_24",
  "QH150_26",
  "QH150_31",
  "QH150_32",
  "QH150_33",
  "QH150_34",
  "QH150_35",
  "QH150_36",
  "QH150_37",
  "QH150_96",
  "LAND",
  "memsleep"
)
urban_pca_vars_2016 <- c(common_pca_vars_2016, "landarea")
rural_pca_vars_2016 <- c(common_pca_vars_2016, "landarea")

recode_2011_2013_after <- function(hh) {
  hh %>%
    filter(hv015 == 1) %>%
    mutate(
      h2oires = as.integer(hv201 == 11),
      h2oyard = as.integer(hv201 == 12),
      h2opub = as.integer(hv201 == 13),
      h2owell = as.integer(hv201 == 21),
      h2opwell = as.integer(hv201 == 31),
      h2ouwell = as.integer(hv201 == 32),
      h2osurf = as.integer(hv201 %in% c(43, 41, 42)),
      h2ooth = as.integer(hv201 > 50 & hv201 < 97),
      flushp = as.integer((hv205 %in% 11:14) & hv225 == 0),
      flushs = as.integer((hv205 %in% 11:14) & hv225 == 1),
      latvipp = as.integer(hv205 == 21 & hv225 == 0),
      latvips = as.integer(hv205 == 21 & hv225 == 1),
      latslbp = as.integer(hv205 %in% c(22, 23) & hv225 == 0),
      latslbs = as.integer(hv205 %in% c(22, 23) & hv225 == 1),
      latopp = as.integer(hv205 == 24 & hv225 == 0),
      latops = as.integer(hv205 == 24 & hv225 == 1),
      latbush = as.integer(hv205 == 31),
      latothp = as.integer((hv205 %in% 41:43) & hv225 == 0),
      latoths = as.integer((hv205 %in% 41:43) & hv225 == 1),
      electric = as.integer(hv206 == 1),
      radio = as.integer(hv207 == 1),
      tv = as.integer(hv208 == 1),
      fridge = as.integer(hv209 == 1),
      bicycle = as.integer(hv210 == 1),
      motobk = as.integer(hv211 == 1),
      car = as.integer(hv212 == 1),
      mphone = avail01(., "hv243a"),
      watch = avail01(., "hv243b"),
      bank = avail01(., "hv247"),
      dirtfloo = as.integer(hv213 %in% c(11, 12)),
      plnkfloo = as.integer(hv213 == 21),
      palmfloo = as.integer(hv213 == 22),
      matfloo = as.integer(hv213 %in% c(23, 96)),
      parqfloo = as.integer(hv213 == 31),
      vinfloo = as.integer(hv213 == 32),
      tilefloo = as.integer(hv213 == 33),
      cemtfloo = as.integer(hv213 == 34),
      carpfloo = as.integer(hv213 == 35),
      cookelec = as.integer(hv226 == 1),
      cooklpg = as.integer(hv226 %in% c(2, 3, 4, 5)),
      cookcoal = as.integer(hv226 %in% c(6, 7)),
      cookwood = as.integer(hv226 == 8),
      cookstrw = as.integer(hv226 %in% c(9, 10, 11)),
      cooknone = as.integer(hv226 %in% c(95, 96)),
      grnwall = as.integer(hv214 == 12),
      dirtwall = as.integer(hv214 %in% c(11, 13)),
      bamwall = as.integer(hv214 %in% c(21, 22)),
      rwdwall = as.integer(hv214 %in% c(23, 24, 25, 26)),
      cmtwall = as.integer(hv214 == 31),
      stncwall = as.integer(hv214 == 32),
      brckwall = as.integer(hv214 == 33),
      blckwall = as.integer(hv214 == 34),
      woodwall = as.integer(hv214 == 36),
      othwall = as.integer(hv214 == 96),
      natroof = as.integer(hv215 %in% c(11, 12)),
      sodroof = as.integer(hv215 == 13),
      rudroof = as.integer(hv215 %in% c(21, 22, 24)),
      plnkroof = as.integer(hv215 == 23),
      ironroof = as.integer(hv215 %in% c(31, 95, 96)),
      woodroof = as.integer(hv215 == 32),
      cemtroof = as.integer(hv215 %in% c(33, 35, 36)),
      tileroof = as.integer(hv215 == 34),
      hv216 = if_else(is.na(hv216) | hv216 == 0, hv012, hv216),
      memsleep = if_else(
        is.na(hv216) | hv216 >= 99 | (hv012 / hv216) >= 98,
        NA_real_,
        trunc(hv012 / hv216)
      ),
      wt = hv005 / 1e6
    ) %>%
    mutate(across(
      all_of(intersect(
        c(
          "hv246a",
          "hv246b",
          "hv246c",
          "hv246d",
          "hv246e",
          "hv246f",
          "hv246g",
          "hv246h"
        ),
        names(.)
      )),
      ~ if_else(is.na(.x) | hv246 != 1, 0, .x)
    ))
}

vars_recodeVI <- c(
  "h2oires",
  "h2oyard",
  "h2opub",
  "h2owell",
  "h2opwell",
  "h2ouwell",
  "h2osurf",
  "h2ooth",
  "flushp",
  "flushs",
  "latvipp",
  "latvips",
  "latslbp",
  "latslbs",
  "latopp",
  "latops",
  "latbush",
  "latothp",
  "latoths",
  "electric",
  "radio",
  "tv",
  "fridge",
  "bicycle",
  "motobk",
  "car",
  "mphone",
  "watch",
  "bank",
  "dirtfloo",
  "plnkfloo",
  "palmfloo",
  "matfloo",
  "parqfloo",
  "vinfloo",
  "tilefloo",
  "cemtfloo",
  "carpfloo",
  "cookelec",
  "cooklpg",
  "cookcoal",
  "cookwood",
  "cookstrw",
  "cooknone",
  "grnwall",
  "dirtwall",
  "bamwall",
  "rwdwall",
  "cmtwall",
  "stncwall",
  "brckwall",
  "blckwall",
  "woodwall",
  "othwall",
  "natroof",
  "sodroof",
  "rudroof",
  "plnkroof",
  "ironroof",
  "woodroof",
  "cemtroof",
  "tileroof",
  "memsleep",
  "hv246a",
  "hv246b",
  "hv246c",
  "hv246d",
  "hv246e",
  "hv246f",
  "hv246g",
  "hv246h"
)

mk_11_13 <- function(path) {
  hh_raw <- read_dta(path)
  hha <- recode_2011_2013_after(hh_raw)
  # AFTER (corrected): national score + rural-specific score
  nat <- run_analysis(
    hha,
    vars_recodeVI,
    seq_len(nrow(hha)),
    anchor = "electric"
  )
  hha <- hha %>% mutate(factor_score = nat$score)
  rur <- run_analysis(
    hha,
    vars_recodeVI,
    which(hha$hv025 == 2),
    anchor = "electric"
  )
  hha <- hha %>% mutate(rurscore = rur$score)
  list(hha = hha, rur = rur)
}

w11 <- mk_11_13(paths[["2011"]])
w13 <- mk_11_13(paths[["2013"]])
hh11a <- w11$hha
hh13a <- w13$hha

recode_2016_after2 <- function(hh) {
  hh %>%
    filter(hv015 == 1) %>%
    mutate(
      QH101_11 = as.integer(hv201 == 11),
      QH101_12 = as.integer(hv201 == 12),
      QH101_13 = as.integer(hv201 == 13),
      QH101_14 = as.integer(hv201 == 14),
      QH101_21 = as.integer(hv201 == 21),
      QH101_31 = as.integer(hv201 == 31),
      QH101_32 = as.integer(hv201 == 32),
      QH101_41 = as.integer(hv201 == 41),
      QH101_42 = as.integer(hv201 == 42),
      QH101_71 = as.integer(hv201 %in% c(61, 62)), # [C8]
      QH101_81 = as.integer(hv201 == 43), # [C8]
      QH101_96 = as.integer(hv201 %in% c(96, 51)),
      QH109_11 = as.integer(hv205 == 11),
      QH109_12 = as.integer(hv205 == 12),
      QH109_13 = as.integer(hv205 == 13),
      QH109_14 = as.integer(hv205 %in% c(14, 15)),
      QH109_21 = as.integer(hv205 == 21),
      QH109_22 = as.integer(hv205 == 22),
      QH109_23 = as.integer(hv205 == 23),
      QH109_31 = as.integer(hv205 == 41), # [C9]
      QH109_41 = as.integer(hv205 == 42), # [C9]
      QH109_51 = as.integer(hv205 == 43), # [C9]
      QH109_61 = as.integer(hv205 == 31), # [C9]
      QH109_11_sh = as.integer(hv225 == 1 & QH109_11 == 1),
      QH109_12_sh = as.integer(hv225 == 1 & QH109_12 == 1),
      QH109_13_sh = as.integer(hv225 == 1 & QH109_13 == 1),
      QH109_14_sh = as.integer(hv225 == 1 & QH109_14 == 1),
      QH109_21_sh = as.integer(hv225 == 1 & QH109_21 == 1),
      QH109_22_sh = as.integer(hv225 == 1 & QH109_22 == 1),
      QH109_23_sh = as.integer(hv225 == 1 & QH109_23 == 1),
      QH109_31_sh = as.integer(hv225 == 1 & QH109_31 == 1),
      QH109_41_sh = as.integer(hv225 == 1 & QH109_41 == 1),
      QH109_51_sh = as.integer(hv225 == 1 & QH109_51 == 1),
      QH113_1 = as.integer(hv226 == 1),
      QH113_2 = as.integer(hv226 %in% c(2, 3)),
      QH113_4 = as.integer(hv226 == 4),
      QH113_6 = as.integer(hv226 == 6),
      QH113_7 = as.integer(hv226 == 7),
      QH113_8 = as.integer(hv226 == 8),
      QH113_9 = as.integer(hv226 == 9),
      QH113_10 = as.integer(hv226 %in% c(10, 11)),
      QH113_95 = as.integer(hv226 == 95),
      QH119A = as.integer(hv206 == 1),
      QH119B = as.integer(hv207 == 1),
      QH119C = as.integer(hv208 == 1),
      QH119D = avail01(., "hv221"),
      QH119E = avail01(., "hv243e"),
      QH119F = as.integer(hv209 == 1),
      QH120A = avail01(., "hv243b"),
      QH120B = avail01(., "hv243a"),
      QH120C = as.integer(hv210 == 1),
      QH120D = as.integer(hv211 == 1),
      QH120E = avail01(., "hv243c"),
      QH120F = as.integer(hv212 == 1),
      QH120G = avail01(., "hv243d"),
      QH121 = avail01(., "hv247"),
      QH148_11 = as.integer(hv213 == 11),
      QH148_12 = as.integer(hv213 == 12),
      QH148_21 = as.integer(hv213 == 21),
      QH148_22 = as.integer(hv213 == 22),
      QH148_23 = as.integer(hv213 == 23),
      QH148_31 = as.integer(hv213 == 31),
      QH148_32 = as.integer(hv213 == 32),
      QH148_33 = as.integer(hv213 == 33),
      QH148_34 = as.integer(hv213 == 34),
      QH148_35 = as.integer(hv213 == 35),
      QH148_96 = as.integer(hv213 == 96),
      QH149_12 = as.integer(hv215 == 12),
      QH149_13 = as.integer(hv215 == 13),
      QH149_21 = as.integer(hv215 == 21),
      QH149_22 = as.integer(hv215 == 22),
      QH149_23 = as.integer(hv215 == 23),
      QH149_31 = as.integer(hv215 == 31),
      QH149_32 = as.integer(hv215 == 32),
      QH149_33 = as.integer(hv215 == 33),
      QH149_34 = as.integer(hv215 %in% c(34, 36)),
      QH149_35 = as.integer(hv215 == 35),
      QH149_96 = as.integer(hv215 == 96),
      QH150_12 = as.integer(hv214 == 12),
      QH150_13 = as.integer(hv214 == 13),
      QH150_21 = as.integer(hv214 == 21),
      QH150_22 = as.integer(hv214 == 22),
      QH150_23 = as.integer(hv214 == 23),
      QH150_24 = as.integer(hv214 %in% c(24, 25)),
      QH150_26 = as.integer(hv214 == 26),
      QH150_31 = as.integer(hv214 == 31),
      QH150_32 = as.integer(hv214 == 32),
      QH150_33 = as.integer(hv214 == 33),
      QH150_34 = as.integer(hv214 == 34),
      QH150_35 = as.integer(hv214 == 35),
      QH150_36 = as.integer(hv214 == 36),
      QH150_37 = as.integer(hv214 == 37),
      QH150_96 = as.integer(hv214 == 96),
      LAND = avail01(., "hv244"),
      landarea = dplyr::case_when(
        !"hv245" %in% names(hh) ~ NA_real_,
        is.na(hv245) | hv245 >= 99.8 ~ 99.9,
        hv244 != 1 ~ 0,
        TRUE ~ hv245
      ),
      hv216 = if_else(is.na(hv216) | hv216 == 0, hv012, hv216),
      memsleep = if_else(
        is.na(hv216) | hv216 >= 99 | (hv012 / hv216) >= 98,
        NA_real_,
        trunc(hv012 / hv216)
      ),
      wt = hv005 / 1e6
    ) %>%
    # [C10] livestock count dummies (SPSS rule: 0 if hv246 != 1 or missing)
    mutate(
      cntA = if_else(is.na(hv246b) | hv246 != 1, 0, hv246b), # cows/bulls
      cntB = if_else(is.na(hv246a) | hv246 != 1, 0, hv246a), # other cattle
      QH116A_0 = as.integer(cntA == 0),
      QH116A_1 = as.integer(cntA >= 1 & cntA <= 4),
      QH116A_2 = as.integer(cntA >= 5 & cntA <= 9),
      QH116A_3 = as.integer(cntA >= 10 & cntA <= 98),
      QH116B_0 = as.integer(cntB == 0),
      QH116B_1 = as.integer(cntB >= 1 & cntB <= 4),
      QH116B_2 = as.integer(cntB >= 5 & cntB <= 9),
      QH116B_3 = as.integer(cntB >= 10 & cntB <= 98)
    ) %>%
    select(-cntA, -cntB)
}

hh16a <- recode_2016_after2(hh_2016_raw)
rural_vars_2016 <- c(
  rural_pca_vars_2016,
  paste0("QH116A_", 0:3),
  paste0("QH116B_", 0:3)
)
urban_vars_2016 <- urban_pca_vars_2016 # published urban list has no QH116

nat16 <- run_analysis(
  hh16a,
  common_pca_vars_2016,
  seq_len(nrow(hh16a)),
  anchor = "QH119A"
)
hh16a <- hh16a %>% mutate(score_nat = nat16$score)
rur16 <- run_analysis(
  hh16a,
  rural_vars_2016,
  which(hh16a$hv025 == 2),
  anchor = "QH119A"
)
urb16 <- run_analysis(
  hh16a,
  urban_vars_2016,
  which(hh16a$hv025 == 1),
  anchor = "QH119A"
)
hh16a <- hh16a %>% mutate(rurscore = rur16$score, urbscore = urb16$score)

# 1997 official wealth score lives in MDWI31FL, merged like production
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

# Export only the corrected fields consumed by WI_03.
score_export <- function(year, corrected) {
  out <- corrected %>%
    mutate(
      corrected_score = if ("factor_score" %in% names(.)) {
        factor_score
      } else {
        score_nat
      }
    ) %>%
    select(
      hv001,
      hv002,
      hv025,
      hv005,
      any_of(c("hv271", "hv271a")),
      corrected_score,
      corrected_rural_score = rurscore
    )
  if (year == 1997) {
    out <- add_whhid(out) %>% left_join(wi97, by = "whhid") %>% select(-whhid)
  }
  out %>% mutate(wave = year) %>% relocate(wave)
}
scores_all <- bind_rows(
  score_export(1997, hh97a),
  score_export(2008, hh08a),
  score_export(2011, hh11a),
  score_export(2013, hh13a),
  score_export(2016, hh16a),
  score_export(2021, hh21a)
)
stopifnot(!anyDuplicated(scores_all[c("wave", "hv001", "hv002")]))
write_csv(
  scores_all,
  file.path(OUT, "household_scores_historical_corrected.csv")
)
