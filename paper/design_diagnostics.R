# Diagnostics and alternative estimators for the manuscript and supplement.
# This script uses archived derived data; it does not rerun geospatial work or matching.

suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(fixest)
  library(WeightIt)
  library(broom)
})

yrs <- c(1997L, 2008L, 2011L, 2013L, 2016L, 2018L, 2021L)
matching_vars <- c("treecover_area_2000", "slope_2000", "elevation_2000",
                   "population_count_2000", "traveltime_2000_2000")

ess <- function(w) sum(w, na.rm = TRUE)^2 / sum(w^2, na.rm = TRUE)

# 1. Sample retention, balance, calipers, and effective sample size by wave.
retention <- map_dfr(yrs, function(y) {
  mr <- readRDS(sprintf("data/derived/matching_result_%s.rds", y))
  dm <- readRDS(sprintf("data/derived/data_matched_%s.rds", y)) |>
    mutate(w_all = hv005 / 1e6 * weights)
  cal_fac <- as.numeric(mr$meta$caliper_factor)
  cal_wid <- as.numeric(mr$meta$caliper_widen)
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
    caliper_factor = cal_fac,
    caliper_widen = cal_wid,
    caliper_multiplier = (cal_fac / 0.25) * cal_wid,
    caliper_sd_units = cal_fac * cal_wid,
    ess_treated = ess(dm$w_all[dm$GROUP == "Treatment"]),
    ess_control = ess(dm$w_all[dm$GROUP == "Control"]),
    treated_clusters = n_distinct(dm$hv001[dm$GROUP == "Treatment"]),
    control_clusters = n_distinct(dm$hv001[dm$GROUP == "Control"])
  )
})
write_csv(retention, "paper/tables/matching_retention.csv")

# 2. Assemble matched and eligible data with common variables (prior-year SPEI only).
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
    cluster_uid = interaction(DHSYEAR, hv001, drop = TRUE)
  )

eligible <- map2_dfr(yrs, yrs, ~ add_spei(
  readRDS(sprintf("data/derived/hr_%s_final.rds", .x)) |>
    filter(GROUP %in% c("Treatment", "Control")) |>
    tidyr::drop_na(all_of(matching_vars)), .y)) |>
  mutate(
    treat = as.integer(GROUP == "Treatment"),
    hv219 = factor(zap_labels(hv219)), hv220 = as.numeric(zap_labels(hv220)),
    w_svy = hv005 / 1e6,
    cluster_uid = interaction(DHSYEAR, hv001, drop = TRUE)
  )

controls <- paste(c("spei_wc_n_1", "hv219", "hv220", matching_vars), collapse = " + ")
fit_did <- function(d, w, cluster = "cluster_uid") {
  d <- d |> filter(DHSYEAR %in% c(2008L, 2021L)) |>
    mutate(post = as.integer(DHSYEAR == 2021L), treat_post = treat * post)
  f <- as.formula(paste("wealth_centile_rural_weighted ~ treat + post + treat_post +", controls))
  m <- feols(f, data = d, weights = as.formula(paste0("~", w)),
             cluster = as.formula(paste0("~", cluster)))
  list(
    model = m,
    n_clusters = n_distinct(d[[cluster]]),
    n_treated_eas = n_distinct(d$cluster_uid[d$GROUP == "Treatment"]),
    n_control_eas = n_distinct(d$cluster_uid[d$GROUP == "Control"]),
    n_treated_pas = n_distinct(d$WDPAID[d$GROUP == "Treatment" & !is.na(d$WDPAID)])
  )
}

# Registered wave-specific matching design.
m_matched <- fit_did(matched, "w_all")
# Same observations, coarser geographic inference.
m_region <- fit_did(matched, "w_all", "DHSREGNA")
# Full eligible sample with survey weights and regression adjustment.
m_unmatched <- fit_did(eligible, "w_svy")

# Pooled entropy balancing: one stable weighting rule across 2008 and 2021 waves.
ep <- eligible |> filter(DHSYEAR %in% c(2008L, 2021L)) |>
  mutate(wave = factor(DHSYEAR))
wobj <- weightit(
  reformulate(c(matching_vars, "wave"), response = "treat"),
  data = ep, method = "ebal", estimand = "ATT", s.weights = ep$w_svy)
ep$w_entropy <- weights(wobj) * ep$w_svy
m_entropy <- fit_did(ep, "w_entropy")

# Stable treated-PA support: restriction on the existing 2008-2021 matched sample
# retaining treated PAs sampled in both DHS 2008 and DHS 2021 (controls unchanged).
common_pas <- matched |> filter(DHSYEAR %in% c(2008L, 2021L), treat == 1L) |>
  distinct(DHSYEAR, WDPAID) |> count(WDPAID) |> filter(n == 2L) |> pull(WDPAID)
stable <- matched |> filter(treat == 0L | WDPAID %in% common_pas)
m_stable <- fit_did(stable, "w_all")

models <- list(
  "Registered matched DID" = m_matched,
  "Region-clustered inference" = m_region,
  "Unmatched adjusted DID" = m_unmatched,
  "Pooled entropy balancing" = m_entropy,
  "Common treated-PA support" = m_stable
)

robustness <- imap_dfr(models, function(obj, specification) {
  tidy(obj$model, conf.int = TRUE) |> filter(term == "treat_post") |>
    transmute(
      specification,
      estimate,
      std_error = std.error,
      conf_low = conf.low,
      conf_high = conf.high,
      p_value = p.value,
      n = nobs(obj$model),
      n_clusters = obj$n_clusters,
      n_treated_eas = obj$n_treated_eas,
      n_control_eas = obj$n_control_eas,
      n_treated_pas = obj$n_treated_pas
    )
})
write_csv(robustness, "paper/tables/design_robustness.csv")

# 3. Propensity-score overlap diagnostics (Supplementary Figure S1):
#    Estimate propensity score ONCE per wave on the eligible sample before matching
#    and carry those exact scores across three distributions:
#      (1) Before matching (eligible sample, unweighted)
#      (2) After genetic matching (matched sample, matching weights = 1)
#      (3) Combined estimation weights (matched sample, w_all = w_svy * w_match)
ps_eligible <- eligible |>
  group_by(DHSYEAR) |>
  group_modify(function(d, key) {
    ps <- glm(reformulate(matching_vars, response = "treat"),
              data = d, family = binomial(), weights = w_svy)
    d |> mutate(propensity = as.numeric(predict(ps, type = "response")))
  }) |>
  ungroup()

ps_lookup <- ps_eligible |>
  select(DHSYEAR, hv001, hv002, propensity)

ps_matched <- matched |>
  left_join(ps_lookup, by = c("DHSYEAR", "hv001", "hv002"))
stopifnot("Missing propensity scores in matched sample" = !anyNA(ps_matched$propensity))

# Normalize weights within each wave x stage x group so densities integrate to 1
mk_stage <- function(df, stage_lbl, w_vec) {
  df |>
    transmute(DHSYEAR = factor(DHSYEAR), GROUP, propensity, w_raw = as.numeric(w_vec), stage = stage_lbl) |>
    group_by(DHSYEAR, stage, GROUP) |>
    mutate(w_norm = w_raw / sum(w_raw)) |>
    ungroup()
}

overlap_3stage <- bind_rows(
  mk_stage(ps_eligible, "1. Before matching (eligible)", rep(1, nrow(ps_eligible))),
  mk_stage(ps_matched,  "2. After matching (match weights)", ps_matched$weights),
  mk_stage(ps_matched,  "3. Combined weights (survey \u00d7 match)", ps_matched$w_all)
) |>
  mutate(
    stage = factor(stage, levels = c(
      "1. Before matching (eligible)",
      "2. After matching (match weights)",
      "3. Combined weights (survey \u00d7 match)"
    )),
    GROUP = factor(GROUP, levels = c("Control", "Treatment"))
  )

# Quantitative overlap & tail summary CSV
dir.create("output/diagnostics", recursive = TRUE, showWarnings = FALSE)
overlap_summary <- overlap_3stage |>
  group_by(DHSYEAR, stage, GROUP) |>
  summarise(
    n = n(),
    w_mean = sum(w_norm * propensity),
    p05 = quantile(propensity, 0.05),
    median = median(propensity),
    p95 = quantile(propensity, 0.95),
    max = max(propensity),
    .groups = "drop"
  ) |>
  pivot_wider(names_from = GROUP, values_from = c(n, w_mean, p05, median, p95, max)) |>
  mutate(mean_diff = w_mean_Treatment - w_mean_Control)

# Also compute fraction of treated households above Control p99 before matching
tail_check <- ps_eligible |>
  group_by(DHSYEAR) |>
  summarise(
    ctrl_p95 = quantile(propensity[GROUP == "Control"], 0.95),
    ctrl_p99 = quantile(propensity[GROUP == "Control"], 0.99),
    ctrl_max = max(propensity[GROUP == "Control"]),
    pct_trt_above_ctrl_p95 = 100 * mean(propensity[GROUP == "Treatment"] > ctrl_p95),
    pct_trt_above_ctrl_p99 = 100 * mean(propensity[GROUP == "Treatment"] > ctrl_p99),
    pct_trt_above_ctrl_max = 100 * mean(propensity[GROUP == "Treatment"] > ctrl_max),
    .groups = "drop"
  )
write_csv(overlap_summary, "output/diagnostics/propensity_overlap_summary.csv")
write_csv(tail_check, "output/diagnostics/propensity_overlap_tails.csv")

p_overlap <- ggplot(overlap_3stage, aes(x = propensity, weight = w_norm, colour = GROUP, fill = GROUP)) +
  geom_density(alpha = 0.18, linewidth = 0.50, adjust = 1.0) +
  facet_grid(DHSYEAR ~ stage, scales = "free_y") +
  scale_colour_manual(values = c(Control = "#0072B2", Treatment = "#D55E00")) +
  scale_fill_manual(values = c(Control = "#0072B2", Treatment = "#D55E00")) +
  scale_x_continuous(limits = c(0, 1), breaks = c(0, 0.25, 0.5, 0.75, 1.0),
                     labels = c("0", "0.25", "0.50", "0.75", "1")) +
  labs(
    x = "Pre-matching estimated probability of treatment-group membership (held fixed across columns)",
    y = "Density",
    colour = NULL, fill = NULL
  ) +
  theme_minimal(base_size = 9.5) +
  theme(
    legend.position = "top",
    legend.text = element_text(size = 9.5, face = "bold"),
    strip.text.x = element_text(face = "bold", size = 8.8),
    strip.text.y = element_text(face = "bold", size = 9.0, angle = 0),
    strip.background = element_rect(fill = "#F3F5F7", colour = NA),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(0.45, "lines"),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    plot.background = element_rect(fill = "white", colour = NA),
    panel.background = element_rect(fill = "white", colour = NA)
  )

ggsave("paper/figures/propensity_overlap.png", p_overlap,
       width = 9.4, height = 10.2, dpi = 300, bg = "white")
ggsave("paper/figures/propensity_overlap.pdf", p_overlap,
       width = 9.4, height = 10.2, device = cairo_pdf, bg = "white")

message("Wrote design diagnostics: retention, design robustness, and 3-stage overlap plot.")
