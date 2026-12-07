# Diagnostics and alternative estimators for the manuscript.
# This script uses archived derived data; it does not rerun geospatial work or matching.

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(fixest)
  library(WeightIt)
  library(broom)
})

yrs <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)
matching_vars <- c("treecover_area_2000", "slope_2000", "elevation_2000",
                   "population_count_2000", "traveltime_2000_2000")

ess <- function(w) sum(w, na.rm = TRUE)^2 / sum(w^2, na.rm = TRUE)

# Sample retention, balance, and effective sample size by wave.
retention <- map_dfr(yrs, function(y) {
  mr <- readRDS(sprintf("data/derived/matching_result_%s.rds", y))
  dm <- readRDS(sprintf("data/derived/data_matched_%s.rds", y)) |>
    mutate(w_all = hv005 / 1e6 * weights)
  tibble(
    year = y,
    eligible = mr$meta$n_eligible,
    treated_available = mr$meta$n_treated,
    controls_available = mr$meta$n_control,
    treated_matched = mr$meta$n_matched / 2,
    controls_used = mr$meta$n_matched / 2,
    treated_retained_pct = 100 * treated_matched / treated_available,
    max_abs_smd_before = max(abs(mr$meta$smd_before)),
    max_abs_smd_after = max(abs(mr$meta$smd_after)),
    caliper_multiplier = mr$meta$caliper_widen,
    ess_treated = ess(dm$w_all[dm$GROUP == "Treatment"]),
    ess_control = ess(dm$w_all[dm$GROUP == "Control"]),
    treated_clusters = n_distinct(dm$hv001[dm$GROUP == "Treatment"]),
    control_clusters = n_distinct(dm$hv001[dm$GROUP == "Control"])
  )
})
write_csv(retention, "paper/tables/matching_retention.csv")

# Assemble matched and eligible data with common variables.
add_spei <- function(d, y) {
  d$spei_wc_n_1 <- d[[paste0("spei_wc_", y - 1L)]]
  d
}
matched <- map2_dfr(yrs, yrs, ~ add_spei(
  readRDS(sprintf("data/derived/data_matched_%s.rds", .x)), .y)) |>
  mutate(
    treat = as.integer(GROUP == "Treatment"),
    hv219 = factor(zap_labels(hv219)), hv220 = as.numeric(zap_labels(hv220)),
    w_svy = hv005 / 1e6, w_all = w_svy * weights,
    cluster_uid = interaction(DHSYEAR, hv001, drop = TRUE))

eligible <- map2_dfr(yrs, yrs, ~ add_spei(
  readRDS(sprintf("data/derived/hr_%s_final.rds", .x)) |>
    filter(GROUP %in% c("Treatment", "Control")), .y)) |>
  mutate(
    treat = as.integer(GROUP == "Treatment"),
    hv219 = factor(zap_labels(hv219)), hv220 = as.numeric(zap_labels(hv220)),
    w_svy = hv005 / 1e6,
    cluster_uid = interaction(DHSYEAR, hv001, drop = TRUE))

controls <- paste(c("spei_wc_n_1", "hv219", "hv220", matching_vars), collapse = " + ")
fit_did <- function(d, w, cluster = "cluster_uid") {
  d <- d |> filter(DHSYEAR %in% c(2008, 2021)) |>
    mutate(post = as.integer(DHSYEAR == 2021), treat_post = treat * post)
  f <- as.formula(paste("wealth_centile_rural_weighted ~ treat + post + treat_post +", controls))
  feols(f, data = d, weights = as.formula(paste0("~", w)),
        cluster = as.formula(paste0("~", cluster)))
}

# Registered wave-specific matching design.
m_matched <- fit_did(matched, "w_all")
# Same observations, coarser geographic inference.
m_region <- fit_did(matched, "w_all", "DHSREGNA")
# Full eligible sample with survey weights and regression adjustment.
m_unmatched <- fit_did(eligible, "w_svy")

# Pooled entropy balancing: one stable weighting rule across endpoint waves.
ep <- eligible |> filter(DHSYEAR %in% c(2008, 2021)) |>
  mutate(wave = factor(DHSYEAR))
wobj <- weightit(
  reformulate(c(matching_vars, "wave"), response = "treat"),
  data = ep, method = "ebal", estimand = "ATT", s.weights = ep$w_svy)
ep$w_entropy <- weights(wobj) * ep$w_svy
m_entropy <- fit_did(ep, "w_entropy")

# Stable treated-PA support: retain treated PAs represented at both endpoints.
common_pas <- matched |> filter(DHSYEAR %in% c(2008, 2021), treat == 1) |>
  distinct(DHSYEAR, WDPAID) |> count(WDPAID) |> filter(n == 2) |> pull(WDPAID)
stable <- matched |> filter(treat == 0 | WDPAID %in% common_pas)
m_stable <- fit_did(stable, "w_all")

models <- list(
  "Registered matched DID" = m_matched,
  "Region-clustered inference" = m_region,
  "Unmatched adjusted DID" = m_unmatched,
  "Pooled entropy balancing" = m_entropy,
  "Common treated-PA support" = m_stable)

robustness <- imap_dfr(models, function(m, specification) {
  tidy(m, conf.int = TRUE) |> filter(term == "treat_post") |>
    transmute(specification, estimate, std_error = std.error,
              conf_low = conf.low, conf_high = conf.high,
              n = nobs(m))
})
write_csv(robustness, "paper/tables/design_robustness.csv")
# Raw fixest model objects are intentionally NOT serialized to paper/tables/
# because fixest vcov/formula environments retain household-level data frames.

# Overlap in estimated treatment propensity, shown by wave before matching.
overlap <- eligible |> group_by(DHSYEAR) |> group_modify(function(d, key) {
  ps <- glm(reformulate(matching_vars, response = "treat"),
            data = d, family = binomial(), weights = w_svy)
  d |> mutate(propensity = predict(ps, type = "response"))
}) |> ungroup()

p_overlap <- ggplot(overlap, aes(propensity, colour = GROUP, fill = GROUP)) +
  geom_density(alpha = .15, linewidth = .55) +
  facet_wrap(~DHSYEAR, ncol = 4, scales = "free_y") +
  scale_colour_manual(values = c(Control = "#0072B2", Treatment = "#D55E00")) +
  scale_fill_manual(values = c(Control = "#0072B2", Treatment = "#D55E00")) +
  labs(x = "Estimated probability of treatment-group membership", y = "Density",
       colour = NULL, fill = NULL,
       title = "Observed common support before matching") +
  theme_minimal(base_size = 11) +
  theme(legend.position = "top", panel.grid.minor = element_blank())
ggsave("paper/figures/propensity_overlap.png", p_overlap,
       width = 10, height = 6, dpi = 300, bg = "white")
# ggplot object intentionally NOT saved as RDS because @data holds household records.

message("Wrote design diagnostics: retention, design robustness, and overlap plot.")
