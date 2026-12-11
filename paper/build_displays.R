# ==============================================================================
# Publication Figure & Table Builder (Assignment E4b)
# ==============================================================================
# Single canonical generator for all manuscript and supplementary displays.
# Reads ONLY finalized aggregate exports in output/ (plus cached public spatial
# layers for Figures 1-2 and matched-sample covariates strictly to verify and
# plot combined-weight SMDs matching output/main_results/h1_weighting_diagnostics.csv).
# No models are re-estimated. All numeric outputs are programmatically asserted
# against canonical CSVs before saving.
#
# Run from project root:
#   Rscript --vanilla paper/build_displays.R
# ==============================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(terra)
  library(patchwork)
  library(scales)
})

dir.create("paper/figures", recursive = TRUE, showWarnings = FALSE)
dir.create("paper/tables", recursive = TRUE, showWarnings = FALSE)

# ------------------------------------------------------------------------------
# Shared Publication Theme & Okabe-Ito Color-Blind-Safe Palette
# ------------------------------------------------------------------------------
PAL <- list(
  navy     = "#0072B2",
  orange   = "#D55E00",
  teal     = "#009E73",
  purple   = "#7A5195",
  gold     = "#E69F00",
  dark     = "#222222",
  midgrey  = "#555555",
  lightgrey = "#BDBDBD",
  palebg   = "#F7F7F7",
  crimson  = "#B2182B"
)

theme_pub <- function(base_size = 10.5) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.title          = element_text(face = "bold", size = base_size + 1.5, colour = PAL$dark, margin = margin(b = 4)),
      plot.title.position = "plot",
      plot.subtitle       = element_text(size = base_size - 0.5, colour = PAL$midgrey, margin = margin(b = 8)),
      plot.caption        = element_text(size = base_size - 2, colour = PAL$midgrey, hjust = 0, margin = margin(t = 8)),
      plot.caption.position = "plot",
      axis.title          = element_text(size = base_size, colour = PAL$dark),
      axis.text           = element_text(size = base_size - 1, colour = "#333333"),
      strip.text          = element_text(face = "bold", size = base_size - 0.5, colour = PAL$dark),
      legend.title        = element_text(face = "bold", size = base_size - 0.5),
      legend.text         = element_text(size = base_size - 1),
      legend.position     = "bottom",
      panel.grid.minor    = element_blank(),
      panel.grid.major    = element_line(colour = "#EBEBEB", linewidth = 0.35),
      plot.background     = element_rect(fill = "white", colour = NA),
      panel.background    = element_rect(fill = "white", colour = NA)
    )
}

save_pub <- function(plot, stem, width, height) {
  png_path <- file.path("paper/figures", paste0(stem, ".png"))
  pdf_path <- file.path("paper/figures", paste0(stem, ".pdf"))
  ggsave(png_path, plot = plot, width = width, height = height, dpi = 300, bg = "white")
  ggsave(pdf_path, plot = plot, width = width, height = height, device = cairo_pdf, bg = "white")
  message(sprintf("Saved %s (.png & .pdf)", stem))
}

fmt_est_ci <- function(est, lo, hi, digits = 1) {
  sprintf(paste0("%+.", digits, "f [%+.", digits, "f, %+.", digits, "f]"), est, lo, hi)
}
fmt_p <- function(p) {
  ifelse(is.na(p), "—", ifelse(p < 0.001, "<0.001", sprintf("%.3f", p)))
}

# ------------------------------------------------------------------------------
# Load All Canonical Exports & Assert Core Integrity
# ------------------------------------------------------------------------------
h1_prim   <- read_csv("output/main_results/h1_wealth_primary_estimates.csv", show_col_types = FALSE)
h1_meas   <- read_csv("output/main_results/h1_wealth_measurement_and_weighting.csv", show_col_types = FALSE)
h1_counts <- read_csv("output/main_results/h1_wealth_sample_counts.csv", show_col_types = FALSE)
h1_wdiag  <- read_csv("output/main_results/h1_weighting_diagnostics.csv", show_col_types = FALSE)
h2_res    <- read_csv("output/main_results/h2_inequality_estimates.csv", show_col_types = FALSE)
h3_res    <- read_csv("output/main_results/h3_pa_type_estimates.csv", show_col_types = FALSE)
h3_es     <- read_csv("output/main_results/h3_pa_type_event_study.csv", show_col_types = FALSE)
mht_sec   <- read_csv("output/main_results/mht_secondary_registered_families.csv", show_col_types = FALSE)
buf_comp  <- read_csv("output/sensitivity/buffer_radius_comparison_5_10_15km.csv", show_col_types = FALSE)
buf_flags <- read_csv("output/sensitivity/buffer_radius_balance_flags.csv", show_col_types = FALSE)
alt_cf    <- read_csv("output/sensitivity/alternative_counterfactuals_estimates.csv", show_col_types = FALSE)
perm_dec  <- read_csv("output/sensitivity/permanent_decree_timing_h1.csv", show_col_types = FALSE)
coll_2008 <- read_csv("output/sensitivity/collective_2008_timing_h1.csv", show_col_types = FALSE)
rosen_sum <- read_csv("output/sensitivity/rosenbaum_bounds_summary.csv", show_col_types = FALSE)
rosen_gam <- read_csv("output/sensitivity/rosenbaum_bounds_by_gamma.csv", show_col_types = FALSE)
mig_wom   <- read_csv("output/migration/women_migration_estimates.csv", show_col_types = FALSE)
mig_hh    <- read_csv("output/migration/household_composition_estimates.csv", show_col_types = FALSE)
mig_stay  <- read_csv("output/migration/h1_stayer_sensitivity_estimates.csv", show_col_types = FALSE)
mig_mht   <- read_csv("output/migration/mht_exploratory_families.csv", show_col_types = FALSE)
obs_yr    <- read_csv("paper/tables/obs_by_year.csv", show_col_types = FALSE)
match_ret <- read_csv("paper/tables/matching_retention.csv", show_col_types = FALSE)
design_rb <- read_csv("paper/tables/design_robustness.csv", show_col_types = FALSE)

# Programmatic integrity checks on headline H1 estimates
c01_est <- h1_prim |> filter(spec_id == "C01", term == "treat_post") |> pull(estimate)
c02_est <- h1_prim |> filter(spec_id == "C02", term == "treat_post") |> pull(estimate)
c03_est <- h1_prim |> filter(spec_id == "C03", term == "treat_on::1") |> pull(estimate)
stopifnot(
  length(c01_est) == 1L, is.finite(c01_est),
  length(c02_est) == 1L, is.finite(c02_est),
  length(c03_est) == 1L, is.finite(c03_est)
)
message(sprintf("Headline H1 anchors verified: C01=%+.2f, C02=%+.2f, C03=%+.2f.", c01_est, c02_est, c03_est))

# Refresh key_results.csv via export_key_results.R
source("paper/export_key_results.R", local = new.env())

# ==============================================================================
# FIGURE 1: Protected-Area Expansion Timeline (English SAPM cumulative area)
# ==============================================================================
source("utils/pa_iucn_categories.R")
sapm <- readRDS("data/PA_creation/sapm_2017.rds")
strict_sapm <- c(iucn_sets$strict, "I")

pa_creations <- sapm |>
  st_drop_geometry() |>
  mutate(
    year = as.integer(format(as.Date(DATE_CREAT), "%Y")),
    area_km2 = HECTARES / 100,
    iucn_group = ifelse(CATEG_IUCN %in% strict_sapm, "Strict (IUCN I-IV)", "Multiple-use (IUCN V-VI)")
  ) |>
  group_by(iucn_group, year) |>
  summarise(area_km2 = sum(area_km2, na.rm = TRUE), .groups = "drop")

pa_cumul <- expand_grid(
  year = 1927:2025,
  iucn_group = c("Strict (IUCN I-IV)", "Multiple-use (IUCN V-VI)")
) |>
  left_join(pa_creations, by = c("year", "iucn_group")) |>
  mutate(area_km2 = replace_na(area_km2, 0)) |>
  group_by(iucn_group) |>
  arrange(year, .by_group = TRUE) |>
  mutate(cumul_km2 = cumsum(area_km2)) |>
  ungroup() |>
  mutate(iucn_group = factor(iucn_group, levels = c("Strict (IUCN I-IV)", "Multiple-use (IUCN V-VI)")))

survey_waves <- tibble(
  year   = c(1997, 2008, 2011, 2013, 2016, 2018, 2021),
  survey = factor(c("DHS", "DHS", "MIS", "MIS", "MIS", "MICS", "DHS"), levels = c("DHS", "MIS", "MICS")),
  label  = c("1997", "2008", "2011", "2013", "2016", "2018", "2021"),
  y_mult = c(1.045, 1.045, 1.115, 1.045, 1.115, 1.045, 1.115)
)

ymax_pa <- pa_cumul |> group_by(year) |> summarise(tot = sum(cumul_km2)) |> pull(tot) |> max()

fig1 <- ggplot(pa_cumul, aes(x = year, y = cumul_km2)) +
  geom_area(
    aes(fill = iucn_group),
    colour = "#2B2B2B", linewidth = 0.25,
    position = position_stack(reverse = TRUE)
  ) +
  geom_vline(
    data = survey_waves,
    aes(xintercept = year, linetype = survey, colour = survey),
    linewidth = 0.55
  ) +
  geom_label(
    data = survey_waves,
    aes(x = year, y = ymax_pa * y_mult, label = label, colour = survey),
    size = 2.7, fontface = "bold", fill = "white",
    linewidth = 0, label.padding = unit(0.08, "lines"),
    vjust = 0, show.legend = FALSE
  ) +
  scale_fill_manual(
    values = c("Strict (IUCN I-IV)" = "#2B4C7E", "Multiple-use (IUCN V-VI)" = "#A6CEE3"),
    name = "Protected-area category"
  ) +
  scale_linetype_manual(
    values = c(DHS = "solid", MIS = "longdash", MICS = "dotted"),
    name = "Household survey"
  ) +
  scale_colour_manual(
    values = c(DHS = "#111111", MIS = "#D55E00", MICS = "#009E73"),
    name = "Household survey"
  ) +
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.16))
  ) +
  scale_x_continuous(breaks = seq(1930, 2020, by = 10)) +
  coord_cartesian(xlim = c(1927, 2025)) +
  labs(
    x = "Year of creation",
    y = expression("Cumulative terrestrial protected area (" * km^2 * ")")
  ) +
  theme_pub(10.5) +
  theme(
    panel.grid.major.x = element_blank(),
    legend.box = "vertical",
    legend.spacing.y = unit(0.10, "cm"),
    legend.margin = margin(t = 2, b = 2)
  )

save_pub(fig1, "fig1_pa_expansion_timeline", width = 8.4, height = 4.8)

# ==============================================================================
# FIGURE 2: 7-Wave Survey & Exposure Map (2x4 Layout with Legend Top-Right)
# ==============================================================================
contour_mada <- readRDS("data/raw/gadm/gadm41_MDG_0_pk.rds") |>
  terra::unwrap() |>
  st_as_sf() |>
  st_transform(29702) |>
  st_simplify(dTolerance = 1500, preserveTopology = TRUE) |>
  st_transform(4326)

dyn_wdpa <- st_read("data/PA_creation/dynamic_wdpa.gpkg", quiet = TRUE) |>
  filter(zone_type == "external_boundary") |>
  mutate(WDPAID = as.character(WDPAID), valid_from_chr = as.character(valid_from))

wdpa_pre_ids  <- read_csv("data/derived/wdpa_before_2008.csv", show_col_types = FALSE) |>
  mutate(WDPAID = as.character(WDPAID), valid_from_chr = as.character(valid_from)) |>
  distinct(WDPAID, valid_from_chr)
wdpa_post_ids <- read_csv("data/derived/wdpa_from_2008.csv", show_col_types = FALSE) |>
  mutate(WDPAID = as.character(WDPAID), valid_from_chr = as.character(valid_from)) |>
  distinct(WDPAID, valid_from_chr)

pa_pre_sf  <- dyn_wdpa |>
  semi_join(wdpa_pre_ids, by = c("WDPAID", "valid_from_chr")) |>
  st_make_valid() |>
  st_transform(29702) |>
  st_simplify(dTolerance = 600, preserveTopology = TRUE) |>
  st_transform(4326)
pa_post_sf <- dyn_wdpa |>
  semi_join(wdpa_post_ids, by = c("WDPAID", "valid_from_chr")) |>
  st_make_valid() |>
  st_transform(29702) |>
  st_simplify(dTolerance = 600, preserveTopology = TRUE) |>
  st_transform(4326)

# Load public DHS/MIS/MICS displaced cluster centroids and join canonical 10 km classification
read_dhs_gps <- function(path) {
  st_read(path, quiet = TRUE) |>
    transmute(DHSYEAR = as.integer(DHSYEAR), DHSCLUST = as.integer(DHSCLUST), LONGNUM, LATNUM) |>
    filter(LONGNUM != 0 | LATNUM != 0)
}
gps_mics <- st_read("data/raw/mics/2018/GPS Datasets/MadagascarMICS2018GPS.shp", quiet = TRUE) |>
  transmute(DHSYEAR = as.integer(SVYYEARS), DHSCLUST = as.integer(HH1),
            LONGNUM = LONGITUDE, LATNUM = LATITUDE) |>
  filter(LONGNUM != 0 | LATNUM != 0)

gps_all <- bind_rows(
  read_dhs_gps("data/raw/dhs/DHS_1997/MDGE32FL/MDGE32FL.shp"),
  read_dhs_gps("data/raw/dhs/DHS_2008/MDGE53FL/MDGE53FL.shp"),
  read_dhs_gps("data/raw/dhs/DHS_2011/MDGE61FL/MDGE61FL.shp"),
  read_dhs_gps("data/raw/dhs/DHS_2013/MDGE6AFL/MDGE6AFL.shp"),
  read_dhs_gps("data/raw/dhs/DHS_2016/MDGE71FL/MDGE71FL.shp"),
  gps_mics,
  read_dhs_gps("data/raw/dhs/DHS_2021/MDGE81FL/MDGE81FL.shp")
)

clust_class <- read_csv("data/derived/cluster_treatment_classification_staggered.csv", show_col_types = FALSE) |>
  transmute(DHSYEAR = as.integer(DHSYEAR), DHSCLUST = as.integer(DHSCLUST), GROUP)

gps_classified <- gps_all |>
  inner_join(clust_class, by = c("DHSYEAR", "DHSCLUST")) |>
  mutate(GROUP = factor(GROUP, levels = c("Excluded", "Control", "Treatment"))) |>
  arrange(GROUP) # draw Excluded underneath, Control middle, Treatment on top

stopifnot(nrow(gps_classified) == nrow(clust_class))

make_wave_map <- function(yr, panel_title) {
  d_wave <- gps_classified |> filter(DHSYEAR == yr)
  ggplot() +
    geom_sf(data = contour_mada, fill = "#F8F9FA", colour = "#444444", linewidth = 0.30) +
    geom_sf(data = pa_pre_sf, fill = "#1B5E20", colour = NA, alpha = 0.65) +
    geom_sf(data = pa_post_sf, fill = "#66C2A4", colour = "#238B45", linewidth = 0.12, alpha = 0.65) +
    geom_sf(
      data = d_wave,
      aes(fill = GROUP, size = GROUP),
      shape = 21, colour = "white", stroke = 0.16, alpha = 0.90
    ) +
    scale_fill_manual(
      values = c("Treatment" = PAL$orange, "Control" = PAL$navy, "Excluded" = "#B0B0B0"),
      drop = FALSE
    ) +
    scale_size_manual(
      values = c("Treatment" = 1.45, "Control" = 1.05, "Excluded" = 0.85),
      drop = FALSE
    ) +
    coord_sf(xlim = c(43.0, 50.6), ylim = c(-25.7, -11.8), expand = FALSE) +
    labs(title = panel_title) +
    theme_void(base_size = 10) +
    theme(
      plot.title = element_text(
        face = "bold", size = 10, hjust = 0.5, colour = PAL$dark,
        margin = margin(t = 2, b = 3)
      ),
      panel.border = element_blank(),
      legend.position = "none",
      plot.margin = margin(3, 3, 3, 3)
    )
}

# Clean standalone legend panel for top-right slot
legend_panel <- ggplot() +
  xlim(0, 10) + ylim(0, 10) +
  annotate("text", x = 0.6, y = 8.9, label = "Protected areas", fontface = "bold", size = 3.5, hjust = 0, colour = PAL$dark) +
  annotate("rect", xmin = 0.6, xmax = 1.6, ymin = 7.7, ymax = 8.3, fill = "#66C2A4", colour = "#238B45", linewidth = 0.35, alpha = 0.75) +
  annotate("text", x = 2.0, y = 8.0, label = "Created 2008-2021\n(study treatment)", size = 3.0, hjust = 0, lineheight = 1.05, colour = "#222222") +
  annotate("rect", xmin = 0.6, xmax = 1.6, ymin = 6.4, ymax = 7.0, fill = "#1B5E20", colour = NA, alpha = 0.75) +
  annotate("text", x = 2.0, y = 6.7, label = "Created before 2008\n(excluded zone)", size = 3.0, hjust = 0, lineheight = 1.05, colour = "#222222") +
  annotate("segment", x = 0.6, xend = 9.4, y = 5.5, yend = 5.5, colour = "#DDDDDD", linewidth = 0.4) +
  annotate("text", x = 0.6, y = 4.7, label = "Survey clusters (10 km)", fontface = "bold", size = 3.5, hjust = 0, colour = PAL$dark) +
  annotate("point", x = 1.1, y = 3.7, shape = 21, fill = PAL$orange, colour = "white", size = 3.4, stroke = 0.4) +
  annotate("text", x = 2.0, y = 3.7, label = "Treatment (rural \u2264 10 km)", size = 3.0, hjust = 0, colour = "#222222") +
  annotate("point", x = 1.1, y = 2.6, shape = 21, fill = PAL$navy, colour = "white", size = 3.0, stroke = 0.4) +
  annotate("text", x = 2.0, y = 2.6, label = "Eligible control (> 10 km)", size = 3.0, hjust = 0, colour = "#222222") +
  annotate("point", x = 1.1, y = 1.5, shape = 21, fill = "#B0B0B0", colour = "white", size = 2.7, stroke = 0.4) +
  annotate("text", x = 2.0, y = 1.5, label = "Excluded (urban or pre-2008)", size = 3.0, hjust = 0, colour = "#444444") +
  theme_void() +
  theme(
    panel.background = element_rect(fill = "#FAFAFA", colour = NA),
    plot.margin = margin(18, 4, 3, 4)
  )

row_label_panel <- function(txt) {
  ggplot() +
    annotate("text", x = 0.5, y = 0.5, label = txt, angle = 90, fontface = "bold",
             size = 3.7, colour = PAL$dark) +
    theme_void() +
    theme(plot.margin = margin(0, 0, 0, 0))
}

row1 <- (row_label_panel("Baseline design: 2\u00d72 DID") |
           make_wave_map(1997, "DHS 1997") |
           make_wave_map(2008, "DHS 2008") |
           make_wave_map(2021, "DHS 2021") |
           legend_panel) +
  plot_layout(widths = c(0.18, 1, 1, 1, 1.08))

row2 <- (row_label_panel("Added for staggered DID") |
           make_wave_map(2011, "MIS 2011") |
           make_wave_map(2013, "MIS 2013") |
           make_wave_map(2016, "MIS 2016") |
           make_wave_map(2018, "MICS 2018")) +
  plot_layout(widths = c(0.18, 1, 1, 1, 1.08))

fig2 <- (row1 / row2) +
  plot_annotation(
    theme = theme(plot.background = element_rect(fill = "white", colour = NA))
  )

save_pub(fig2, "fig2_survey_exposure_map", width = 9.4, height = 7.4)

# ==============================================================================
# FIGURE 3: Render Editable Draw.io SVG (.drawio.svg) -> PNG (300 DPI equivalent)
# ==============================================================================
fig3_src <- "paper/figures/fig3_theory_of_change.drawio.svg"
if (file.exists(fig3_src) && requireNamespace("webshot2", quietly = TRUE)) {
  svg_txt <- paste(readLines(fig3_src, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  # Strip optional XML/DOCTYPE prolog written by Draw.io before embedding in HTML
  svg_inline <- sub("^[\\s\\S]*?(<svg\\b)", "\\1", svg_txt, perl = TRUE)
  # Read intrinsic SVG dimensions (adapts automatically if resized in Draw.io)
  svg_tag <- regmatches(svg_inline, regexpr("<svg[^>]*>", svg_inline, perl = TRUE))
  w_m <- regmatches(svg_tag, regexpr('\\bwidth="([0-9.]+)', svg_tag, perl = TRUE))
  h_m <- regmatches(svg_tag, regexpr('\\bheight="([0-9.]+)', svg_tag, perl = TRUE))
  svg_w <- if (length(w_m) && nzchar(w_m)) ceiling(as.numeric(sub('^width="', "", w_m))) else 1120L
  svg_h <- if (length(h_m) && nzchar(h_m)) ceiling(as.numeric(sub('^height="', "", h_m))) else 700L

  html_txt <- paste0(
    "<!DOCTYPE html><html><head><meta charset='utf-8'>",
    "<style>html,body{margin:0;padding:0;background:#fff;overflow:hidden;}svg{display:block;}</style>",
    "</head><body>", svg_inline, "</body></html>"
  )
  tf_html <- tempfile(fileext = ".html")
  writeLines(html_txt, tf_html, useBytes = TRUE)
  webshot2::webshot(
    tf_html,
    "paper/figures/fig3_theory_of_change.png",
    vwidth = svg_w, vheight = svg_h, zoom = 2.5, cliprect = "viewport"
  )
  unlink(tf_html)
  stopifnot(file.exists("paper/figures/fig3_theory_of_change.png"),
            file.info("paper/figures/fig3_theory_of_change.png")$size > 10000)
  message(sprintf("Rendered fig3_theory_of_change.png (%dx%d @ 2.5x) from %s.", svg_w, svg_h, fig3_src))
}

# ==============================================================================
# FIGURE 4: Covariate Balance Love Plot (Raw, Matching-Only, Combined w_all)
# ==============================================================================
bal_match <- read_csv("data/derived/balance_long_all.csv", show_col_types = FALSE)
match_vars <- c("treecover_area_2000", "slope_2000", "elevation_2000",
                "population_count_2000", "traveltime_2000_2000")
yrs_all <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)

# Compute covariate-level combined-weight (w_all) SMDs using exact production
# convention (denominator = unweighted SD of treated group in eligible/matched sample)
bal_combined <- map_dfr(yrs_all, function(y) {
  dm <- readRDS(sprintf("data/derived/data_matched_%d.rds", y)) |>
    mutate(w_all = (hv005 / 1e6) * weights)
  tr <- dm |> filter(GROUP == "Treatment")
  ct <- dm |> filter(GROUP == "Control")
  map_dfr(match_vars, function(v) {
    den <- sd(tr[[v]], na.rm = TRUE)
    m_tr <- weighted.mean(tr[[v]], tr$w_all, na.rm = TRUE)
    m_ct <- weighted.mean(ct[[v]], ct$w_all, na.rm = TRUE)
    tibble(Year = y, Variable = v, SMD_w_all = abs(m_tr - m_ct) / den)
  })
})

# Programmatic check against canonical h1_weighting_diagnostics.csv
chk_wdiag <- bal_combined |>
  group_by(wave = Year) |>
  summarise(max_smd_calc = max(SMD_w_all), .groups = "drop") |>
  inner_join(h1_wdiag |> select(wave, max_abs_smd_original), by = "wave") |>
  mutate(diff = abs(max_smd_calc - max_abs_smd_original))
stopifnot(nrow(chk_wdiag) == 7L, max(chk_wdiag$diff) < 1e-8)
message("Combined-weight SMDs match canonical h1_weighting_diagnostics.csv (< 1e-8).")

var_labels <- c(
  "treecover_area_2000"  = "Forest cover (2000)",
  "elevation_2000"       = "Elevation",
  "slope_2000"           = "Slope",
  "population_count_2000" = "Population density (2000)",
  "traveltime_2000_2000" = "Travel time to city (2000)"
)

love_df <- bal_match |>
  left_join(bal_combined, by = c("Year", "Variable")) |>
  transmute(
    Year = factor(Year),
    Variable = factor(recode(Variable, !!!var_labels), levels = rev(unname(var_labels))),
    raw_smd = abs(SMD_before),
    match_smd = abs(SMD_after),
    comb_smd = SMD_w_all
  ) |>
  pivot_longer(-c(Year, Variable), names_to = "Weighting", values_to = "abs_smd") |>
  mutate(
    Weighting = recode(
      Weighting,
      raw_smd   = "Before matching (raw)",
      match_smd = "After matching (matching weights)",
      comb_smd  = "Combined estimation weights (survey \u00d7 matching)"
    ),
    Weighting = factor(
      Weighting,
      levels = c(
        "Before matching (raw)",
        "After matching (matching weights)",
        "Combined estimation weights (survey \u00d7 matching)"
      )
    )
  )

fig4 <- ggplot(love_df, aes(x = abs_smd, y = Variable, colour = Weighting, shape = Weighting)) +
  geom_vline(xintercept = 0.10, linetype = "dashed", colour = PAL$crimson, linewidth = 0.55) +
  geom_line(aes(group = interaction(Year, Variable)), colour = "#D5D5D5", linewidth = 0.45) +
  geom_point(size = 2.3, stroke = 0.75) +
  facet_wrap(~ Year, ncol = 4) +
  scale_x_continuous(
    trans = "sqrt",
    breaks = c(0, 0.10, 0.5, 1.5, 4, 7),
    labels = c("0", ".10", "0.5", "1.5", "4", "7")
  ) +
  scale_colour_manual(values = c(
    "Before matching (raw)" = "#8C8C8C",
    "After matching (matching weights)" = PAL$navy,
    "Combined estimation weights (survey \u00d7 matching)" = PAL$orange
  )) +
  scale_shape_manual(values = c(
    "Before matching (raw)" = 1,
    "After matching (matching weights)" = 16,
    "Combined estimation weights (survey \u00d7 matching)" = 17
  )) +
  labs(
    x = "Absolute standardized mean difference (square-root scale; dashed line = 0.10 target)",
    y = NULL, colour = NULL, shape = NULL
  ) +
  theme_pub(10) +
  theme(
    panel.grid.major.y = element_blank(),
    axis.text.x = element_text(size = 8.4),
    legend.position = "bottom"
  )

save_pub(fig4, "fig4_covariate_balance", width = 9.6, height = 5.4)

# ==============================================================================
# FIGURE 5: Main H1 Centerpiece (Panel A: Headline Estimates; Panel B: Event Study)
# ==============================================================================
h1_headline <- h1_prim |>
  filter(spec_id %in% c("C02", "C01", "C03"), term %in% c("treat_post", "treat_on::1")) |>
  mutate(
    label = case_when(
      spec_id == "C02" ~ "2x2 Placebo DID\n(1997-2008)\nn = 2,742\n(107 EAs)",
      spec_id == "C01" ~ "2x2 DID\n(2008-2021)\nn = 5,130\n(187 EAs)",
      spec_id == "C03" ~ "Staggered DID\n(7 waves)\nn = 11,214\n(437 EAs)"
    ),
    label = factor(label, levels = c(
      "2x2 Placebo DID\n(1997-2008)\nn = 2,742\n(107 EAs)",
      "2x2 DID\n(2008-2021)\nn = 5,130\n(187 EAs)",
      "Staggered DID\n(7 waves)\nn = 11,214\n(437 EAs)"
    )),
    role = ifelse(spec_id == "C02", "Placebo", "Treatment")
  )

# Event-study bin support derived strictly from canonical H3 dynamic support CSV
# (Multi + Strict = exact total treated sample per bin; cross-checked below)
es_support <- h3_es |>
  filter(category %in% c("Multi", "Strict")) |>
  group_by(k = as.character(rel_year_2yr)) |>
  summarise(
    n_hh  = sum(n_households, na.rm = TRUE),
    n_eas = sum(n_eas, na.rm = TRUE),
    n_pas = sum(n_pas, na.rm = TRUE),
    .groups = "drop"
  )
stopifnot(sum(es_support$n_hh[es_support$k == "3"]) == 1296L,
          sum(es_support$n_eas[es_support$k == "3"]) == 42L,
          sum(es_support$n_eas[es_support$k == "-1"]) == 30L)

bin_labels <- c(
  "-5" = "\u2264-9", "-4" = "-8/-7", "-3" = "-6/-5", "-2" = "-4/-3", "-1" = "-2/-1\n(ref)",
  "0"  = "0/+1",     "1"  = "+2/+3", "2"  = "+4/+5", "3"  = "+6/+7", "4"  = "+8/+9", "5" = "\u2265+10"
)

es_df <- h1_prim |>
  filter(spec_id == "C04") |>
  mutate(k = sub("^rel_year_2yr2::", "", term)) |>
  select(k, estimate, std.error, conf.low, conf.high, p.value) |>
  bind_rows(tibble(k = "-1", estimate = 0, std.error = NA_real_, conf.low = NA_real_, conf.high = NA_real_, p.value = NA_real_)) |>
  left_join(es_support, by = "k") |>
  mutate(
    k = factor(k, levels = names(bin_labels)),
    k_lab = factor(bin_labels[as.character(k)], levels = unname(bin_labels)),
    period = factor(
      case_when(
        k == "-1" ~ "Reference (-2/-1)",
        as.integer(as.character(k)) < -1 ~ "Pre-treatment (untreated sample vs -2/-1)",
        TRUE ~ "Post-treatment (BJS vs pooled untreated)"
      ),
      levels = c(
        "Pre-treatment (untreated sample vs -2/-1)",
        "Reference (-2/-1)",
        "Post-treatment (BJS vs pooled untreated)"
      )
    )
  ) |>
  arrange(k)

y_lims_h1 <- c(-26, 42)

p5a <- ggplot(h1_headline, aes(x = label, y = estimate, colour = role, shape = role)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#666666", linewidth = 0.45) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.16, linewidth = 0.7) +
  geom_point(size = 3.2) +
  geom_text(
    aes(label = sprintf("%+.1f", estimate), y = conf.high + 2.5),
    size = 3.1, fontface = "bold", show.legend = FALSE
  ) +
  scale_colour_manual(values = c(Placebo = "#666666", Treatment = PAL$navy)) +
  scale_shape_manual(values = c(Placebo = 15, Treatment = 16)) +
  coord_cartesian(ylim = y_lims_h1) +
  labs(title = "A. Headline average estimates", x = NULL, y = "Rural wealth rank (centile points)") +
  theme_pub(10) +
  theme(legend.position = "none", axis.text.x = element_text(size = 8.4, lineheight = 1.05))

p5b_top <- ggplot(es_df, aes(x = k_lab, y = estimate, colour = period, shape = period)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#666666", linewidth = 0.45) +
  geom_vline(xintercept = 5.5, linetype = "dotted", colour = PAL$crimson, linewidth = 0.6) +
  geom_errorbar(
    aes(ymin = conf.low, ymax = conf.high),
    width = 0.22, linewidth = 0.6, na.rm = TRUE
  ) +
  geom_point(size = 2.8, fill = "white", stroke = 0.85) +
  scale_x_discrete(limits = unname(bin_labels), drop = FALSE) +
  scale_colour_manual(values = c(
    "Pre-treatment (untreated sample vs -2/-1)" = "#666666",
    "Reference (-2/-1)" = PAL$dark,
    "Post-treatment (BJS vs pooled untreated)" = PAL$navy
  ), name = NULL) +
  scale_shape_manual(values = c(
    "Pre-treatment (untreated sample vs -2/-1)" = 21,
    "Reference (-2/-1)" = 23,
    "Post-treatment (BJS vs pooled untreated)" = 16
  ), name = NULL) +
  coord_cartesian(ylim = y_lims_h1) +
  labs(title = "B. Dynamic event study (BJS, 2-year nominal bins; pointwise 95% CIs)", x = NULL, y = NULL) +
  theme_pub(10) +
  theme(
    legend.position = c(0.32, 0.91),
    legend.background = element_rect(fill = alpha("white", 0.85), colour = NA),
    legend.text = element_text(size = 7.6),
    legend.key.height = unit(0.32, "cm"),
    axis.text.x = element_text(size = 8.0),
    plot.margin = margin(5, 5, 1, 5)
  )

# Aligned support strip beneath Panel B showing treated EAs and PAs per bin
p5b_strip <- ggplot(es_df, aes(x = k_lab)) +
  geom_text(aes(y = 2, label = n_eas), size = 2.6, colour = "#333333") +
  geom_text(aes(y = 1, label = n_pas), size = 2.6, colour = "#555555") +
  scale_x_discrete(limits = unname(bin_labels), drop = FALSE) +
  scale_y_continuous(breaks = c(1, 2), labels = c("PAs", "EAs"), limits = c(0.4, 2.6)) +
  labs(x = "Years relative to earliest legal protection instrument", y = NULL) +
  theme_minimal(base_size = 9) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_blank(),
    axis.text.y = element_text(face = "bold", size = 8, colour = PAL$midgrey),
    axis.title.x = element_text(size = 9.5, colour = PAL$dark, margin = margin(t = 2)),
    plot.margin = margin(0, 5, 4, 5),
    plot.background = element_rect(fill = "white", colour = NA)
  )

p5b <- p5b_top / p5b_strip + plot_layout(heights = c(5.2, 1.05))
fig5 <- (p5a | p5b) + plot_layout(widths = c(1.08, 2.05))

save_pub(fig5, "fig5_h1_main_results", width = 9.8, height = 5.0)

# ==============================================================================
# FIGURE 6: H1 Sensitivity Forest Plot (Panel A: Centiles; Panel B: Pooled SDs)
# ==============================================================================
pick_row <- function(df, cond_expr, spec_label, group_label, design_label) {
  r <- df |> filter({{ cond_expr }})
  stopifnot(nrow(r) == 1L)
  tibble(
    spec = spec_label, group = group_label, design = design_label,
    estimate = r$estimate, se = r$std.error,
    conf.low = r$conf.low, conf.high = r$conf.high, p.value = r$p.value
  )
}

sens_centiles <- bind_rows(
  # Group 1: Primary, wealth construct & weighting
  pick_row(h1_prim, spec_id == "C01" & term == "treat_post",   "Primary 10 km (benchmark)",           "1. Measurement, weighting & controls", "2x2 DID (2008-2021)"),
  pick_row(h1_prim, spec_id == "C03" & term == "treat_on::1",  "Primary 10 km (benchmark)",           "1. Measurement, weighting & controls", "Staggered DID"),
  pick_row(h1_meas, spec_id == "C05" & grepl("2x2 DID \\(2008-2021\\)", analysis) & term == "treat_post",  "PAP rural-specific PCA rank",  "1. Measurement, weighting & controls", "2x2 DID (2008-2021)"),
  pick_row(h1_meas, spec_id == "C05" & grepl("Staggered", analysis, ignore.case = TRUE) & term == "treat_on::1","PAP rural-specific PCA rank",  "1. Measurement, weighting & controls", "Staggered DID"),
  pick_row(h1_meas, spec_id == "C09" & grepl("2x2 DID \\(2008-2021\\)", analysis) & term == "treat_post",  "Fractional cluster weights",   "1. Measurement, weighting & controls", "2x2 DID (2008-2021)"),
  pick_row(h1_meas, spec_id == "C09" & grepl("Staggered", analysis, ignore.case = TRUE) & term == "treat_on::1","Fractional cluster weights",   "1. Measurement, weighting & controls", "Staggered DID"),
  pick_row(h1_meas, spec_id == "C10" & grepl("2x2 DID \\(2008-2021\\)", analysis) & term == "treat_post",  "Post-match calibration*",      "1. Measurement, weighting & controls", "2x2 DID (2008-2021)"),
  pick_row(h1_meas, spec_id == "C10" & grepl("Staggered", analysis, ignore.case = TRUE) & term == "treat_on::1","Post-match calibration*",      "1. Measurement, weighting & controls", "Staggered DID"),
  pick_row(h1_meas, spec_id == "C22" & term == "treat_post",   "No regression controls",              "1. Measurement, weighting & controls", "2x2 DID (2008-2021)"),
  pick_row(h1_meas, spec_id == "C24" & term == "treat_on::1",  "No regression controls",              "1. Measurement, weighting & controls", "Staggered DID"),

  # Group 2: Alternative counterfactuals & timing
  pick_row(alt_cf,  grepl("Unmatched", analysis) & term == "treat_post",        "Unmatched (regression-adjusted)", "2. Counterfactuals & legal timing", "2x2 DID (2008-2021)"),
  pick_row(alt_cf,  grepl("Entropy balancing", analysis) & term == "treat_post","Entropy balancing (no matching)",   "2. Counterfactuals & legal timing", "2x2 DID (2008-2021)"),
  pick_row(alt_cf,  grepl("Default GenMatch", analysis) & term == "treat_on::1", "Default GenMatch",         "2. Counterfactuals & legal timing", "Staggered DID"),
  pick_row(perm_dec,grepl("permanent staggered static", analysis) & term == "treat_on::1","Permanent decrees only",  "2. Counterfactuals & legal timing", "Staggered DID"),
  pick_row(coll_2008,grepl("2x2 DID", analysis) & term == "treat_post",                 "Collective 2008 order\u2020", "2. Counterfactuals & legal timing", "2x2 DID (2008-2021)"),
  pick_row(coll_2008,grepl("staggered static", analysis) & term == "treat_on::1",       "Collective 2008 order\u2020", "2. Counterfactuals & legal timing", "Staggered DID"),

  # Group 3: Spatial buffer width
  pick_row(buf_comp, radius == "15 km" & grepl("2x2 DID \\(2008-2021\\)", analysis),  "15 km buffer", "3. Spatial buffer width", "2x2 DID (2008-2021)"),
  pick_row(buf_comp, radius == "15 km" & term == "treat_on::1", "15 km buffer", "3. Spatial buffer width", "Staggered DID"),
  pick_row(buf_comp, radius == "5 km"  & grepl("2x2 DID \\(2008-2021\\)", analysis),  "5 km buffer",  "3. Spatial buffer width", "2x2 DID (2008-2021)"),
  pick_row(buf_comp, radius == "5 km"  & term == "treat_on::1", "5 km buffer",  "3. Spatial buffer width", "Staggered DID")
) |>
  mutate(
    spec = factor(spec, levels = rev(unique(spec))),
    design = factor(design, levels = c("2x2 DID (2008-2021)", "Staggered DID"))
  )

sens_pooled <- bind_rows(
  pick_row(h1_meas, spec_id == "C06" & row_type == "effect" & grepl("2x2 DID \\(2008-2021\\)", analysis) & term == "treat_post",
           "Pooled Index A (34 items, 7 waves)", "Fixed-scale pooled asset indices (SD units)", "2x2 DID (2008-2021)"),
  pick_row(h1_meas, spec_id == "C06" & row_type == "effect" & grepl("Staggered", analysis, ignore.case = TRUE) & term == "treat_on::1",
           "Pooled Index A (34 items, 7 waves)", "Fixed-scale pooled asset indices (SD units)", "Staggered DID"),
  pick_row(h1_meas, spec_id == "C08" & row_type == "effect" & outcome == "score_A" & term == "treat_on::1",
           "Pooled Index A (excl. MICS 2018)",   "Fixed-scale pooled asset indices (SD units)", "Staggered DID"),
  pick_row(h1_meas, spec_id == "C07" & row_type == "effect" & grepl("2x2 DID \\(2008-2021\\)", analysis) & term == "treat_post",
           "Pooled Index B (72 items, 6 waves)", "Fixed-scale pooled asset indices (SD units)", "2x2 DID (2008-2021)"),
  pick_row(h1_meas, spec_id == "C07" & row_type == "effect" & grepl("Staggered", analysis, ignore.case = TRUE) & term == "treat_on::1",
           "Pooled Index B (72 items, 6 waves)", "Fixed-scale pooled asset indices (SD units)", "Staggered DID")
) |>
  mutate(
    spec = factor(spec, levels = rev(unique(spec))),
    design = factor(design, levels = c("2x2 DID (2008-2021)", "Staggered DID"))
  )

pd <- position_dodge(width = 0.55)

p6a <- ggplot(sens_centiles, aes(x = estimate, y = spec, colour = design, shape = design)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "#555555", linewidth = 0.45) +
  geom_vline(xintercept = c01_est, linetype = "dotted", colour = PAL$navy, alpha = 0.45, linewidth = 0.45) +
  geom_vline(xintercept = c03_est, linetype = "dotted", colour = PAL$orange, alpha = 0.45, linewidth = 0.45) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.22, linewidth = 0.6, position = pd, orientation = "y") +
  geom_point(size = 2.5, position = pd) +
  facet_grid(group ~ ., scales = "free_y", space = "free_y", switch = "y") +
  scale_colour_manual(values = c("2x2 DID (2008-2021)" = PAL$navy, "Staggered DID" = PAL$orange)) +
  scale_shape_manual(values = c("2x2 DID (2008-2021)" = 16, "Staggered DID" = 18)) +
  coord_cartesian(xlim = c(-18, 28)) +
  labs(
    title = "A. Relative rural wealth rank (centile points, 0-100)",
    x = "Estimated effect (wealth centile points; pointwise 95% cluster-robust CI)",
    y = NULL, colour = NULL, shape = NULL
  ) +
  theme_pub(9.8) +
  theme(
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 0, hjust = 0, face = "bold", size = 8.8),
    strip.background = element_rect(fill = "#F3F5F7", colour = NA),
    panel.grid.major.y = element_blank(),
    legend.position = "top"
  )

p6b <- ggplot(sens_pooled, aes(x = estimate, y = spec, colour = design, shape = design)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "#555555", linewidth = 0.45) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.22, linewidth = 0.6, position = pd, orientation = "y") +
  geom_point(size = 2.5, position = pd) +
  scale_colour_manual(values = c("2x2 DID (2008-2021)" = PAL$navy, "Staggered DID" = PAL$orange)) +
  scale_shape_manual(values = c("2x2 DID (2008-2021)" = 16, "Staggered DID" = 18)) +
  coord_cartesian(xlim = c(-0.25, 0.60)) +
  labs(
    title = "B. Fixed-scale pooled asset indices (separate scale: pooled SD units)",
    x = "Estimated effect (pooled asset-index standard deviations; pointwise 95% CI)",
    y = NULL, colour = NULL, shape = NULL
  ) +
  theme_pub(9.8) +
  theme(panel.grid.major.y = element_blank(), legend.position = "none")

fig6 <- (p6a / p6b) + plot_layout(heights = c(3.2, 1.25))
save_pub(fig6, "fig6_h1_sensitivity", width = 9.0, height = 7.4)

# ==============================================================================
# FIGURE 7: Exploratory Selective In-/Out-Migration & Stayer Sensitivity
# ==============================================================================
mig_all <- bind_rows(mig_wom, mig_hh) |>
  mutate(
    design = case_when(
      grepl("2x2 DID \\(2008-2021\\)", analysis) ~ "2x2 DID (2008-2021)",
      grepl("Staggered", analysis)               ~ "Staggered DID",
      grepl("Placebo", analysis)                 ~ "2x2 Placebo DID (1997-2008)"
    ),
    design = factor(design, levels = c("2x2 DID (2008-2021)", "Staggered DID", "2x2 Placebo DID (1997-2008)")),
    short_lab = recode(
      outcome,
      "migrant_recent"       = "Recent in-migration (\u22645 yrs, women)",
      "migrant_recent_urban" = "Urban-origin in-migration (\u22645 yrs, women)",
      "prop_male_15_49"      = "Male share among adults 15-49",
      "any_absent_dejure"    = "Any temporarily absent HH member",
      "n_ch_else"            = "Surviving children living elsewhere",
      "n_dejure"             = "De jure household size",
      "n_prime_15_49"        = "Working-age adults (15-49)"
    )
  )

mig_prop <- mig_all |>
  filter(grepl("proportion", outcome_units)) |>
  mutate(
    across(c(estimate, conf.low, conf.high), ~ .x * 100),
    short_lab = factor(short_lab, levels = rev(c(
      "Recent in-migration (\u22645 yrs, women)",
      "Urban-origin in-migration (\u22645 yrs, women)",
      "Male share among adults 15-49",
      "Any temporarily absent HH member"
    )))
  )

mig_cnt <- mig_all |>
  filter(grepl("count", outcome_units)) |>
  mutate(
    short_lab = factor(short_lab, levels = rev(c(
      "Surviving children living elsewhere",
      "De jure household size",
      "Working-age adults (15-49)"
    )))
  )

stayer_df <- mig_stay |>
  mutate(
    short_lab = recode(
      spec_id,
      "C01_recheck" = "Full 2008-2021 sample\n(n = 5,130)",
      "C33"         = "Complete residence history\n(n = 3,857)",
      "C34"         = "No post-2008 female arrivals\n(n = 3,316)"
    ),
    short_lab = factor(short_lab, levels = rev(c(
      "Full 2008-2021 sample\n(n = 5,130)",
      "Complete residence history\n(n = 3,857)",
      "No post-2008 female arrivals\n(n = 3,316)"
    )))
  )

pd3 <- position_dodge(width = 0.6)

p7a <- ggplot(mig_prop, aes(x = estimate, y = short_lab, colour = design, shape = design)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "#555555", linewidth = 0.45) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.22, linewidth = 0.55, position = pd3, orientation = "y") +
  geom_point(size = 2.2, position = pd3) +
  scale_colour_manual(values = c("2x2 DID (2008-2021)" = PAL$navy, "Staggered DID" = PAL$orange, "2x2 Placebo DID (1997-2008)" = "#777777")) +
  scale_shape_manual(values = c("2x2 DID (2008-2021)" = 16, "Staggered DID" = 18, "2x2 Placebo DID (1997-2008)" = 15)) +
  labs(title = "A. In-migration & absence shares (percentage points)", x = "Percentage points (pointwise 95% CI)", y = NULL, colour = NULL, shape = NULL) +
  theme_pub(9.5) +
  theme(panel.grid.major.y = element_blank(), legend.position = "top")

p7b <- ggplot(mig_cnt, aes(x = estimate, y = short_lab, colour = design, shape = design)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "#555555", linewidth = 0.45) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.22, linewidth = 0.55, position = pd3, orientation = "y") +
  geom_point(size = 2.2, position = pd3) +
  scale_colour_manual(values = c("2x2 DID (2008-2021)" = PAL$navy, "Staggered DID" = PAL$orange, "2x2 Placebo DID (1997-2008)" = "#777777")) +
  scale_shape_manual(values = c("2x2 DID (2008-2021)" = 16, "Staggered DID" = 18, "2x2 Placebo DID (1997-2008)" = 15)) +
  labs(title = "B. Out-migration & household size proxies (persons)", x = "Count of persons / children (pointwise 95% CI)", y = NULL, colour = NULL, shape = NULL) +
  theme_pub(9.5) +
  theme(panel.grid.major.y = element_blank(), legend.position = "none")

p7c <- ggplot(stayer_df, aes(x = estimate, y = short_lab)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "#555555", linewidth = 0.45) +
  geom_vline(xintercept = c01_est, linetype = "dotted", colour = PAL$navy, alpha = 0.5) +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.20, linewidth = 0.65, colour = PAL$teal, orientation = "y") +
  geom_point(size = 2.7, colour = PAL$teal) +
  geom_text(aes(label = sprintf("%+.1f", estimate), x = conf.high + 1.5), size = 2.9, fontface = "bold", colour = PAL$dark, hjust = 0) +
  coord_cartesian(xlim = c(-4, 30)) +
  labs(
    title = "C. Descriptive H1 sensitivity: restricting to long-term residents (2008-2021)",
    x = "Relative rural wealth rank (centile points; pointwise 95% CI)", y = NULL
  ) +
  theme_pub(9.5) +
  theme(panel.grid.major.y = element_blank())

fig7 <- (p7a / p7b / p7c) + plot_layout(heights = c(1.35, 1.05, 1.05))
save_pub(fig7, "fig7_migration_and_stayers", width = 8.6, height = 7.4)

# ==============================================================================
# SUPPLEMENT FIGURE S2: Event-Study Comparison Across 5 km, 10 km, 15 km
# ==============================================================================
buf_es <- buf_comp |>
  filter(grepl("event study", analysis, ignore.case = TRUE)) |>
  mutate(
    k = sub("^rel_year_2yr2::", "", term),
    radius = factor(radius, levels = c("5 km", "10 km", "15 km"))
  ) |>
  select(radius, k, estimate, conf.low, conf.high)

buf_ref <- tibble(radius = factor(c("5 km", "10 km", "15 km"), levels = c("5 km", "10 km", "15 km")),
                  k = "-1", estimate = 0, conf.low = NA_real_, conf.high = NA_real_)

buf_annot <- buf_comp |>
  filter(term == "treat_on::1") |>
  mutate(radius = factor(radius, levels = c("5 km", "10 km", "15 km"))) |>
  arrange(radius) |>
  left_join(
    buf_comp |> filter(row_type == "wald_test") |> transmute(radius = factor(radius, levels = c("5 km", "10 km", "15 km")), wald_p = p.value),
    by = "radius"
  ) |>
  mutate(
    subtitle_lab = ifelse(
      is.na(wald_p),
      sprintf("%s (BJS static: %+.2f, 95%% CI [%.2f, %.2f]; pre-trend Wald unavailable)", radius, estimate, conf.low, conf.high),
      sprintf("%s%s  (BJS static: %+.2f, 95%% CI [%.2f, %.2f]; pre-trend Wald p = %.3f)",
              radius, ifelse(radius == "10 km", " [primary]", ""), estimate, conf.low, conf.high, wald_p)
    )
  )
stopifnot(nrow(buf_annot) == 3L, !any(is.na(buf_annot$subtitle_lab)))

buf_plot_df <- bind_rows(buf_es, buf_ref) |>
  left_join(buf_annot |> select(radius, subtitle_lab), by = "radius") |>
  mutate(
    subtitle_lab = factor(subtitle_lab, levels = buf_annot$subtitle_lab),
    k_lab = factor(bin_labels[k], levels = unname(bin_labels)),
    pt_type = case_when(
      k == "-1" ~ "Reference",
      as.integer(k) < -1 ~ "Pre-treatment",
      TRUE ~ "Post-treatment"
    )
  )

figS2 <- ggplot(buf_plot_df, aes(x = k_lab, y = estimate, colour = radius)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#555555", linewidth = 0.45) +
  geom_vline(xintercept = 5.5, linetype = "dotted", colour = PAL$crimson, linewidth = 0.5) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.2, linewidth = 0.55, na.rm = TRUE) +
  geom_point(aes(shape = pt_type), size = 2.4, fill = "white", stroke = 0.8) +
  scale_x_discrete(limits = unname(bin_labels), drop = FALSE) +
  facet_wrap(~ subtitle_lab, ncol = 1) +
  scale_colour_manual(values = c("5 km" = PAL$orange, "10 km" = PAL$navy, "15 km" = PAL$teal), guide = "none") +
  scale_shape_manual(values = c("Pre-treatment" = 21, "Reference" = 23, "Post-treatment" = 16), name = "Component") +
  labs(
    x = "Years relative to earliest legal protection instrument (2-year bins)",
    y = "Relative rural wealth rank (centile points; pointwise 95% CI)"
  ) +
  theme_pub(9.8) +
  theme(legend.position = "bottom", axis.text.x = element_text(size = 8.2))

save_pub(figS2, "figS2_buffer_radius_event_study", width = 8.4, height = 6.9)

# ==============================================================================
# SUPPLEMENT FIGURE S2d: Gardner-Only Rambachan & Roth (2023) HonestDiD
# ==============================================================================
honest_df <- read_csv(
  "documentation/h1_staggered_did_robustness/tables/res_honestdid_sensitivity.csv",
  show_col_types = FALSE
) |>
  filter(grepl("^did2s", target))

stopifnot(
  n_distinct(honest_df$target) == 3L,
  !any(grepl("TWFE", honest_df$target, ignore.case = TRUE))
)

honest_targets <- c(
  "did2s (2-yr): Weighted Avg Post ATT",
  "did2s (2-yr): Bin +3 (6-7 yrs)",
  "did2s (wave-step): Weighted Avg Post ATT"
)

rm_df <- honest_df |>
  filter(method_type %in% c("Original 95% CI", "Relative Magnitudes (Delta^RM)")) |>
  mutate(
    target = factor(target, levels = honest_targets),
    x_num  = if_else(method_type == "Original 95% CI", 0.0, Mbar),
    col_g  = if_else(method_type == "Original 95% CI", "Original 95% CI", "HonestDiD Delta^RM")
  )

pS2d_a <- ggplot(rm_df, aes(x = x_num, ymin = lb, ymax = ub, colour = col_g)) +
  geom_hline(yintercept = 0, colour = "#555555", linetype = "dashed", linewidth = 0.45) +
  geom_errorbar(width = 0.06, linewidth = 0.85) +
  facet_wrap(~ target, scales = "free_y", ncol = 1) +
  scale_x_continuous(
    breaks = c(0.0, 0.25, 0.50, 0.75, 1.00),
    labels = c("Orig.", "0.25", "0.50", "0.75", "1.00")
  ) +
  scale_colour_manual(name = NULL, values = c("Original 95% CI" = PAL$navy, "HonestDiD Delta^RM" = PAL$crimson)) +
  labs(
    title = expression(bold("A. Relative Magnitudes ("*Delta^{RM}*(bar(M))*")")),
    x     = expression(bar(M)*" (max post-trend violation / max pre-trend change)"),
    y     = "95% Robust Confidence Set"
  ) +
  theme_pub(9.5) +
  theme(strip.background = element_rect(fill = "#F3F5F7", colour = NA))

sd_df <- honest_df |>
  filter(method_type %in% c("Original 95% CI", "Smoothness (Delta^SD)")) |>
  mutate(
    target = factor(target, levels = honest_targets),
    x_num  = if_else(method_type == "Original 95% CI", -0.6, M),
    col_g  = if_else(method_type == "Original 95% CI", "Original 95% CI", "HonestDiD Delta^SD")
  )

pS2d_b <- ggplot(sd_df, aes(x = x_num, ymin = lb, ymax = ub, colour = col_g)) +
  geom_hline(yintercept = 0, colour = "#555555", linetype = "dashed", linewidth = 0.45) +
  geom_errorbar(width = 0.18, linewidth = 0.85) +
  facet_wrap(~ target, scales = "free_y", ncol = 1) +
  scale_x_continuous(
    breaks = c(-0.6, 0, 0.5, 1, 2, 3, 5),
    labels = c("Orig.", "0", "0.5", "1", "2", "3", "5")
  ) +
  scale_colour_manual(name = NULL, values = c("Original 95% CI" = PAL$navy, "HonestDiD Delta^SD" = PAL$teal)) +
  labs(
    title = expression(bold("B. Smoothness Restrictions ("*Delta^{SD}*(M)*")")),
    x     = "M (max change in trend slope per period, wealth centiles)",
    y     = "95% Robust Confidence Set"
  ) +
  theme_pub(9.5) +
  theme(strip.background = element_rect(fill = "#F3F5F7", colour = NA))

figS2d <- (pS2d_a | pS2d_b) +
  plot_annotation(
    title    = "Rambachan & Roth (2023) HonestDiD Parallel-Trends Sensitivity Analysis",
    subtitle = "95% HonestDiD robust confidence sets vs. original pointwise 95% CIs for Gardner (2022) did2s post-treatment targets (10 km).",
    theme    = theme(
      plot.title    = element_text(face = "bold", size = 12, colour = PAL$dark),
      plot.subtitle = element_text(size = 9.5, colour = PAL$midgrey),
      plot.background = element_rect(fill = "white", colour = NA)
    )
  )

save_pub(figS2d, "figS2d_honestdid_gardner", width = 10.5, height = 7.4)

# ==============================================================================
# SUPPLEMENT FIGURE S3: Polished H3 Pooled & Dynamic Plot (PA/EA Support Annotated)
# ==============================================================================
h3_panel_a <- h3_res |>
  filter(effect %in% c("Multi vs common controls", "Strict vs common controls", "Strict - Multi")) |>
  mutate(
    design = recode(analysis,
                    "2x2 Placebo DID (1997-2008)" = "2x2 Placebo DID\n(1997-2008)\n[Strict: 1 PA, 3 EAs]",
                    "2x2 DID (2008-2021)"         = "2x2 DID\n(2008-2021)\n[Strict: 2 PAs, 5 EAs]",
                    "staggered static"            = "Staggered DID\n(1997-2021)\n[Strict: 4 PAs, 11 EAs]"),
    design = factor(design, levels = c(
      "2x2 Placebo DID\n(1997-2008)\n[Strict: 1 PA, 3 EAs]",
      "2x2 DID\n(2008-2021)\n[Strict: 2 PAs, 5 EAs]",
      "Staggered DID\n(1997-2021)\n[Strict: 4 PAs, 11 EAs]"
    )),
    contrast = factor(
      recode(effect,
             "Multi vs common controls"  = "Multiple-use (V-VI) vs. controls",
             "Strict vs common controls" = "Strict (II-IV) vs. controls",
             "Strict - Multi"            = "Difference: Strict minus Multiple-use"),
      levels = c("Multiple-use (V-VI) vs. controls", "Strict (II-IV) vs. controls", "Difference: Strict minus Multiple-use")
    )
  )

pS3a <- ggplot(h3_panel_a, aes(x = design, y = estimate, colour = contrast, shape = contrast)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#555555", linewidth = 0.45) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high), width = 0.18, linewidth = 0.65, position = position_dodge(0.5)) +
  geom_point(size = 2.8, position = position_dodge(0.5)) +
  scale_colour_manual(values = c(
    "Multiple-use (V-VI) vs. controls"      = PAL$navy,
    "Strict (II-IV) vs. controls"           = PAL$orange,
    "Difference: Strict minus Multiple-use" = PAL$purple
  )) +
  scale_shape_manual(values = c(16, 17, 15)) +
  labs(title = "A. Pooled static & placebo contrasts", x = NULL, y = "Rural wealth rank (centile points; pointwise 95% CI)", colour = NULL, shape = NULL) +
  theme_pub(9.5) +
  theme(legend.position = "top")

h3_dyn_df <- h3_es |>
  filter(category %in% c("Multi", "Strict")) |>
  mutate(
    cat_lab = ifelse(category == "Multi", "Multiple-use (V-VI)", "Strict (II-IV; 1-3 EAs/bin)"),
    k_lab = factor(bin_labels[as.character(rel_year_2yr)], levels = unname(bin_labels)),
    is_ref = rel_year_2yr == -1,
    estimate = ifelse(is_ref, 0, estimate)
  ) |>
  filter(!is.na(estimate))

pS3b <- ggplot(h3_dyn_df, aes(x = k_lab, y = estimate, colour = cat_lab, shape = cat_lab)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "#555555", linewidth = 0.45) +
  geom_vline(xintercept = 5.5, linetype = "dotted", colour = PAL$crimson, linewidth = 0.5) +
  geom_errorbar(aes(ymin = conf.low, ymax = conf.high),
                width = 0.22, linewidth = 0.55, position = position_dodge(0.4), na.rm = TRUE) +
  geom_point(data = filter(h3_dyn_df, !is_ref), size = 2.4, position = position_dodge(0.4)) +
  geom_point(data = filter(h3_dyn_df, is_ref), size = 2.6, shape = 23, fill = "white", stroke = 0.85,
             position = position_dodge(0.4), show.legend = FALSE) +
  scale_x_discrete(limits = unname(bin_labels), drop = FALSE) +
  scale_colour_manual(values = c("Multiple-use (V-VI)" = PAL$navy, "Strict (II-IV; 1-3 EAs/bin)" = PAL$orange)) +
  scale_shape_manual(values = c("Multiple-use (V-VI)" = 16, "Strict (II-IV; 1-3 EAs/bin)" = 17)) +
  labs(
    title = "B. Pooled staggered event study by IUCN category (unestimable strict bins omitted)",
    x = "Years relative to earliest legal protection instrument (2-year bins)",
    y = "Rural wealth rank (centile points; pointwise 95% CI)", colour = NULL, shape = NULL
  ) +
  theme_pub(9.5) +
  theme(legend.position = "top", axis.text.x = element_text(size = 8.2))

figS3 <- (pS3a / pS3b) + plot_layout(heights = c(1.0, 1.12))
save_pub(figS3, "figS3_h3_pa_type", width = 8.8, height = 7.2)

# ==============================================================================
# CANONICAL PUBLICATION TABLES (CSV exports consumed by manuscript & supplement)
# ==============================================================================

# --- Table 1: Sample construction across 7 waves ---
t1_pas <- h1_counts |> filter(GROUP == "Treatment") |> select(Year = DHSYEAR, treated_pas = n_pas)
table1 <- obs_yr |>
  left_join(match_ret, by = c("Year" = "year")) |>
  left_join(t1_pas, by = "Year") |>
  transmute(
    Year,
    Survey,
    `Role` = ifelse(Year %in% c(1997, 2008, 2021), "2x2 & Staggered", "Staggered only"),
    `Rural interviewed` = Raw_HH_rural,
    `Eligible (10 km)` = eligible,
    `Treated matched` = treated_matched,
    `Control matched` = controls_used,
    `Matched total` = Matched_rows,
    `Treated EAs` = treated_clusters,
    `Control EAs` = control_clusters,
    `Sampled treated PAs` = treated_pas,
    `Treated ESS` = round(ess_treated, 1),
    `Control ESS` = round(ess_control, 1)
  )
stopifnot(sum(table1$`Matched total`) == 11214L,
          sum(table1$`Matched total`[table1$Year %in% c(2008, 2021)]) == 5130L)
write_csv(table1, "paper/tables/table1_sample_construction.csv")

# --- Table 2: Main H1 Estimates (C02, C01, C03) — no MDE column per author decision ---
table2 <- h1_prim |>
  filter(spec_id %in% c("C02", "C01", "C03"), term %in% c("treat_post", "treat_on::1")) |>
  arrange(match(spec_id, c("C02", "C01", "C03"))) |>
  transmute(
    spec_id,
    Model = recode(spec_id,
                   "C02" = "2x2 Placebo DID (1997-2008)",
                   "C01" = "2x2 DID (2008-2021)",
                   "C03" = "Staggered DID"),
    Estimator = ifelse(spec_id == "C03", "BJS (2024) imputation (didimputation 0.6.0)", "Weighted OLS 2x2 DID"),
    `Fixed effects` = ifelse(spec_id == "C03", "Cohort + survey wave (1st stage)", "Group + post indicators"),
    Estimate = round(estimate, 2),
    SE = round(std.error, 2),
    `95% CI` = sprintf("[%.2f, %.2f]", conf.low, conf.high),
    `p-value` = fmt_p(p.value),
    Households = n_obs,
    `EA-wave clusters` = n_clusters
  )
write_csv(table2, "paper/tables/table2_h1_primary.csv")

# --- Table 3: Exploratory Migration & Stayer Sensitivity (C26-C35) ---
mig_wide <- mig_mht |>
  mutate(
    panel = case_when(
      outcome %in% c("migrant_recent", "migrant_recent_urban") ~ "Panel A1: In-migration (women 15-49)",
      TRUE ~ "Panel A2: Out-migration & household composition proxies"
    ),
    col_key = case_when(
      grepl("2x2 DID \\(2008-2021\\)", analysis) ~ "ep",
      grepl("Staggered", analysis)               ~ "stag",
      grepl("Placebo", analysis)                 ~ "plac"
    ),
    cell = sprintf("%.3f (%.3f) [p=%s, adj=%s]", estimate, std.error, fmt_p(p.value), fmt_p(p_adjusted))
  ) |>
  select(spec_id, panel, outcome_label, outcome_units, col_key, cell, outcome_mean_pre_ctrl, n_obs)

table3_a <- mig_wide |>
  group_by(spec_id, panel, outcome_label, outcome_units) |>
  summarise(
    `Pre-2008 ctrl mean` = round(first(outcome_mean_pre_ctrl[col_key == "ep"]), 3),
    `2x2 DID (2008-2021) (SE) [raw, BH]`      = first(cell[col_key == "ep"]),
    `Staggered DID (SE) [raw, BH]`            = first(cell[col_key == "stag"]),
    `2x2 Placebo DID (1997-2008) (SE) [raw, Holm]` = first(cell[col_key == "plac"]),
    `2x2 DID n` = first(n_obs[col_key == "ep"]),
    .groups = "drop"
  ) |>
  arrange(spec_id)

table3_b <- mig_stay |>
  transmute(
    spec_id,
    panel = "Panel B: Descriptive H1 residence-history sensitivity (2008-2021, wealth centiles)",
    outcome_label = recode(
      spec_id,
      "C01_recheck" = "Full 2008-2021 matched sample (benchmark)",
      "C33"         = "Households with complete female residence history",
      "C34"         = "Households with no recorded post-2008 female arrivals"
    ),
    outcome_units = outcome_units,
    `Pre-2008 ctrl mean` = round(outcome_mean_pre_ctrl, 1),
    `2x2 DID (2008-2021) (SE) [raw, BH]` = sprintf("%+.2f (%.2f) [95%% CI: %.2f, %.2f; p=%s]",
                                                   estimate, std.error, conf.low, conf.high, fmt_p(p.value)),
    `Staggered DID (SE) [raw, BH]` = "—",
    `2x2 Placebo DID (1997-2008) (SE) [raw, Holm]` = "—",
    `2x2 DID n` = n_obs
  )

table3 <- bind_rows(table3_a, table3_b)
write_csv(table3, "paper/tables/table3_migration_and_stayers.csv")

# --- Table 4: Secondary Registered Hypotheses (H2 & H3, C15-C21) ---
h2_tab <- h2_res |>
  filter(row_type == "effect", term %in% c("treat_post", "treat_on::1")) |>
  mutate(
    col_key = case_when(
      grepl("2x2 DID \\(2008-2021\\)", analysis) ~ "ep",
      grepl("Placebo|placebo", analysis)         ~ "plac",
      grepl("Staggered|staggered", analysis)     ~ "stag"
    ),
    label = recode(
      spec_id,
      "C15" = "Registered signed within-cluster z-score (transparency only; not inequality)",
      "C16" = "Direct dispersion: Village SD of rural wealth centiles (0-100)",
      "C17" = "Direct dispersion: Village SD of pooled asset Index A (fixed SD)"
    )
  ) |>
  left_join(mht_sec |> select(spec_id, p_BH_sec = p_BH), by = "spec_id") |>
  group_by(spec_id, label) |>
  summarise(
    Panel = "Panel A: Local wealth dispersion (H2)",
    `2x2 DID (2008-2021) (SE)` = sprintf("%+.3f (%.3f) [p=%s, BH=%s]",
                                         first(estimate[col_key == "ep"]), first(std.error[col_key == "ep"]),
                                         fmt_p(first(p.value[col_key == "ep"])), fmt_p(first(p_BH_sec))),
    `Staggered DID (SE)` = sprintf("%+.3f (%.3f) [p=%s]",
                                   first(estimate[col_key == "stag"]), first(std.error[col_key == "stag"]),
                                   fmt_p(first(p.value[col_key == "stag"]))),
    `2x2 Placebo DID (1997-2008) (SE)` = sprintf("%+.3f (%.3f) [p=%s]",
                                                 first(estimate[col_key == "plac"]), first(std.error[col_key == "plac"]),
                                                 fmt_p(first(p.value[col_key == "plac"]))),
    `Support (2x2 DID / Staggered DID)` = ifelse(first(spec_id) == "C15", "5,130 HHs (187 EAs) / 11,214 HHs (437 EAs)", "187 EAs / 437 EAs"),
    .groups = "drop"
  )

h3_tab <- h3_res |>
  filter(effect %in% c("Multi vs common controls", "Strict vs common controls", "Strict - Multi")) |>
  mutate(
    col_key = recode(analysis,
                     "2x2 DID (2008-2021)" = "ep",
                     "2x2 Placebo DID (1997-2008)" = "plac",
                     "staggered static" = "stag"),
    label = recode(
      effect,
      "Multi vs common controls"  = "Multiple-use PAs (IUCN V-VI) vs. controls",
      "Strict vs common controls" = "Strict PAs (IUCN II-IV) vs. controls",
      "Strict - Multi"            = "Direct contrast: Strict minus Multiple-use (H3)"
    )
  ) |>
  group_by(label) |>
  summarise(
    spec_id = "C18-C20",
    Panel = "Panel B: Protection strictness (H3; pooled common-control regressions, centiles)",
    `2x2 DID (2008-2021) (SE)` = ifelse(
      first(label) == "Direct contrast: Strict minus Multiple-use (H3)",
      sprintf("%+.2f (%.2f) [p=%s, BH=%s]",
              first(estimate[col_key == "ep"]), first(std.error[col_key == "ep"]),
              fmt_p(first(p.value[col_key == "ep"])), fmt_p(first(p_BH[col_key == "ep"]))),
      sprintf("%+.2f (%.2f) [p=%s]",
              first(estimate[col_key == "ep"]), first(std.error[col_key == "ep"]),
              fmt_p(first(p.value[col_key == "ep"])))
    ),
    `Staggered DID (SE)` = sprintf("%+.2f (%.2f) [p=%s]",
                                   first(estimate[col_key == "stag"]), first(std.error[col_key == "stag"]),
                                   fmt_p(first(p.value[col_key == "stag"]))),
    `2x2 Placebo DID (1997-2008) (SE)` = sprintf("%+.2f (%.2f) [p=%s]",
                                                 first(estimate[col_key == "plac"]), first(std.error[col_key == "plac"]),
                                                 fmt_p(first(p.value[col_key == "plac"]))),
    `Support (2x2 DID / Staggered DID)` = case_when(
      grepl("Multiple-use PAs", first(label)) ~ "34 PAs (79 EAs) / 37 PAs (181 EAs); placebo 28 PAs",
      grepl("Strict PAs", first(label))       ~ "2 PAs (5 EAs) / 4 PAs (11 EAs); placebo 1 PA (3 EAs)",
      TRUE                                    ~ "Pooled: 187 EAs / 437 EAs; placebo 107 EAs"
    ),
    .groups = "drop"
  ) |>
  arrange(match(label, c(
    "Multiple-use PAs (IUCN V-VI) vs. controls",
    "Strict PAs (IUCN II-IV) vs. controls",
    "Direct contrast: Strict minus Multiple-use (H3)"
  )))

table4 <- bind_rows(h2_tab, h3_tab) |>
  select(Panel, spec_id, Outcome_or_Contrast = label, everything())
write_csv(table4, "paper/tables/table4_h2_h3_secondary.csv")

# --- Supplement Summary Tables (S3-S8) ---
# S3: Wealth measurement & fixed-scale pooled indices (C05-C08)
tableS3 <- h1_meas |>
  filter(spec_id %in% c("C05", "C06", "C07", "C08"), row_type == "effect", term %in% c("treat_post", "treat_on::1")) |>
  transmute(spec_id, analysis, outcome, outcome_units,
            estimate = round(estimate, 3), se = round(std.error, 3),
            conf_low = round(conf.low, 3), conf_high = round(conf.high, 3),
            p_value = fmt_p(p.value), n_obs, n_clusters)
write_csv(tableS3, "paper/tables/tableS3_wealth_measurement.csv")

# S4: Balance flags (21 cells), 10 km combined-weight calibration & counterfactuals
tableS4_bal <- buf_flags |>
  left_join(h1_wdiag |> mutate(radius = "10 km") |>
              select(radius, wave, max_smd_w_all = max_abs_smd_original, max_smd_cal = max_abs_smd_calibrated, kl),
            by = c("radius", "wave")) |>
  mutate(across(where(is.numeric), ~ round(.x, 4)))
write_csv(tableS4_bal, "paper/tables/tableS4a_balance_all_radii.csv")

tableS4_cf <- bind_rows(
  h1_meas |> filter(spec_id %in% c("C09", "C10"), term %in% c("treat_post", "treat_on::1")) |>
    transmute(spec_id, specification = analysis, estimate, se = std.error, conf_low = conf.low, conf_high = conf.high, p_value = p.value, n_obs, n_clusters, status = "Weighting check"),
  alt_cf |> filter(spec_id == "C13", term %in% c("treat_post", "treat_on::1")) |>
    transmute(spec_id, specification = analysis, estimate, se = std.error, conf_low = conf.low, conf_high = conf.high, p_value = p.value, n_obs, n_clusters, status = "Alternative counterfactual"),
  design_rb |> filter(specification == "Common treated-PA support") |>
    transmute(spec_id = "Additional", specification = "Common treated-PA support (matched restriction, 2008 & 2021)", estimate, se = std_error, conf_low, conf_high, p_value = p_value, n_obs = n, n_clusters = n_clusters, status = "Additional sample restriction")
) |>
  mutate(across(c(estimate, se, conf_low, conf_high), ~ round(.x, 3)), p_value = fmt_p(p_value))
write_csv(tableS4_cf, "paper/tables/tableS4b_counterfactuals_and_weighting.csv")

# S5: Spatial buffers, permanent decrees & no-covariate sensitivity
tableS5 <- bind_rows(
  buf_comp |> filter(term %in% c("treat_post", "treat_on::1")) |>
    transmute(spec_id, group = paste0("Buffer ", radius),
              analysis = ifelse(analysis == "Staggered static BJS (7 waves)", "Staggered DID", analysis),
              estimate, se = std.error, conf_low = conf.low, conf_high = conf.high, p_value = p.value, n_obs, n_clusters),
  perm_dec |> filter(grepl("static", analysis, ignore.case = TRUE)) |>
    transmute(spec_id, group = "Timing", analysis, estimate, se = std.error, conf_low = conf.low, conf_high = conf.high, p_value = p.value, n_obs, n_clusters),
  coll_2008 |> filter(row_type == "effect") |>
    transmute(spec_id, group = "Timing", analysis, estimate, se = std.error, conf_low = conf.low, conf_high = conf.high, p_value = p.value, n_obs, n_clusters),
  h1_meas |> filter(spec_id %in% c("C22", "C23", "C24"), term %in% c("treat_post", "treat_on::1")) |>
    transmute(spec_id, group = "No regression controls", analysis, estimate, se = std.error, conf_low = conf.low, conf_high = conf.high, p_value = p.value, n_obs, n_clusters)
) |>
  mutate(across(c(estimate, se, conf_low, conf_high), ~ round(.x, 3)), p_value = fmt_p(p_value))
stopifnot(nrow(tableS5) == 16L)
write_csv(tableS5, "paper/tables/tableS5_buffers_nocov_timing.csv")

# S6: Rosenbaum summary (primary weighted outcome with signed diff and Gamma=1.0, 1.5, 2.0)
rosen_diffs <- map_dfr(yrs_all, function(y) {
  mr <- readRDS(sprintf("data/derived/matching_result_%d.rds", y))
  elig <- readRDS(sprintf("data/derived/hr_%d_final.rds", y)) |>
    filter(GROUP %in% c("Treatment", "Control")) |>
    tidyr::drop_na(all_of(match_vars))
  d_pair <- elig$wealth_centile_rural_weighted[mr$pair_index_treated] -
    elig$wealth_centile_rural_weighted[mr$pair_index_control]
  tibble(year = y, mean_diff = round(mean(d_pair), 2), median_diff = round(median(d_pair), 1))
})

rosen_wide <- rosen_gam |>
  filter(gamma %in% c(1, 1.5, 2)) |>
  mutate(g_col = paste0("p_upper_G", format(gamma, nsmall = 1))) |>
  select(year, g_col, p_upper) |>
  pivot_wider(names_from = g_col, values_from = p_upper)

tableS6 <- rosen_sum |>
  filter(outcome == "wealth_centile_rural_weighted") |>
  left_join(rosen_diffs, by = "year") |>
  left_join(rosen_wide, by = "year") |>
  transmute(Year = year, Pairs = n_pairs,
            `Mean diff (T-C)` = mean_diff,
            `Wilcoxon p (2-sided)` = fmt_p(wilcoxon_p),
            `Upper p (Gamma=1.0)` = fmt_p(p_upper_G1.0),
            `Upper p (Gamma=1.5)` = fmt_p(p_upper_G1.5),
            `Upper p (Gamma=2.0)` = fmt_p(p_upper_G2.0),
            Note = "Unweighted paired cross-sectional sensitivity (one-sided H1: T > C); does not test DID parallel trends")
write_csv(tableS6, "paper/tables/tableS6_rosenbaum_summary.csv")

# S7: H3 dynamic support & estimates
tableS7 <- h3_es |>
  transmute(category, rel_year_2yr, n_households, n_eas, n_pas, status,
            estimate = round(estimate, 2), se = round(std.error, 2),
            conf_low = round(conf.low, 2), conf_high = round(conf.high, 2), p_value = fmt_p(p.value))
write_csv(tableS7, "paper/tables/tableS7_h3_dynamic_support.csv")

# S8: Full additional migration & household composition MHT table (with baseline control mean)
tableS8 <- mig_mht |>
  transmute(spec_id, outcome_label, outcome_units, unit_level, analysis, waves,
            ctrl_mean_ref = round(outcome_mean_pre_ctrl, 3),
            estimate = round(estimate, 4), se = round(std.error, 4),
            conf_low = round(conf.low, 4), conf_high = round(conf.high, 4),
            p_raw = fmt_p(p.value), mht_method, family_size, p_adj = fmt_p(p_adjusted),
            n_obs, n_clusters)
write_csv(tableS8, "paper/tables/tableS8_migration_full_mht.csv")

message("All publication figures and tables generated and verified successfully.")
