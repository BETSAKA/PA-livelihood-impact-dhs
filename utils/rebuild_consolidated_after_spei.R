# =====================================================================
# rebuild_consolidated_after_spei.R — Rebuild 10/5/15 km consolidated
# household datasets and refresh matched caches after SPEI recomputation.
#
# Performs cluster-level unnesting (mathematically identical to
# 05-variable-consolidation.qmd build_year() since all spatial covariates
# are cluster-constant) and refreshes SPEI columns across all 21 radius x
# wave matched caches, the permanent-decree matched cache, and the default
# GenMatch cache (matching on static 2000 covariates is verified unchanged).
# =====================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(haven)
  library(lubridate)
})

source("utils/data_validate_upstream.R")

spatial_covars_spei <- readRDS("data/derived/spatial_covars_spei_staggered.rds")
all_covars <- spatial_covars_spei |>
  select(DHSYEAR, DHSCLUST, URBAN_RURA, treecover_area, slope, elevation,
         population_count, traveltime_2000, spei_wc)
all_class <- read.csv("data/derived/cluster_treatment_classification_staggered.csv")

vars_to_nest <- c("treecover_area", "slope", "elevation",
                  "population_count", "traveltime_2000", "spei_wc")
vintage_override <- c(treecover_area = 2000, slope = 2000, elevation = 2000,
                      population_count = 2000, traveltime_2000 = 2000)

build_year <- function(hr_object, year, hh_rural_path, spei_years = (year - 2):year) {
  hr <- hr_object |> dplyr::select(hv001, hv002, hv219, hv220)
  hh_rural <- read_rds(hh_rural_path)
  assert_household_qc(hh_rural, hh_rural$hv015)
  stopifnot(anyDuplicated(hr[c("hv001", "hv002")]) == 0L,
            nrow(anti_join(hh_rural, hr, by = c("hv001", "hv002"))) == 0L)

  cov_yr <- all_covars |> filter(DHSYEAR == year) |> select(-DHSYEAR)
  cov_long <- cov_yr |>
    sf::st_drop_geometry() |>
    select(DHSCLUST, any_of(vars_to_nest)) |>
    pivot_longer(cols = any_of(vars_to_nest), names_to = "indicator", values_to = "data") |>
    unnest(data) |>
    filter(indicator != "spei_wc" | year(datetime) %in% spei_years) |>
    mutate(
      dt_year = year(datetime),
      dt_year = if_else(
        !is.na(datetime) & indicator %in% names(vintage_override) &
          inherits(datetime, "POSIXct") & dt_year == vintage_override[indicator] - 1,
        unname(vintage_override[indicator]),
        dt_year
      ),
      year_indicator = paste0(indicator, "_", dt_year)
    ) |>
    select(DHSCLUST, year_indicator, value)

  cov_wide <- cov_long |>
    group_by(DHSCLUST, year_indicator) |>
    summarise(value = mean(value, na.rm = TRUE), .groups = "drop") |>
    pivot_wider(names_from = year_indicator, values_from = value)

  cov_meta <- cov_yr |> select(-any_of(vars_to_nest))

  out <- hh_rural |>
    left_join(hr, by = c("hv001", "hv002")) |>
    left_join(cov_meta, by = c("hv001" = "DHSCLUST")) |>
    left_join(all_class |> filter(DHSYEAR == year) |> select(-DHSYEAR), by = c("hv001" = "DHSCLUST")) |>
    mutate(DHSYEAR = year) |>
    relocate(DHSYEAR, .before = everything()) |>
    left_join(cov_wide, by = c("hv001" = "DHSCLUST"))

  assert_household_qc(out, out$hv015)
  stopifnot(nrow(out) == nrow(hh_rural))
  out
}

cat("=== 1. Rebuilding 10 km consolidated hr_*_final.rds ===\n"); flush.console()
hr_1997_final <- read_dta("data/raw/dhs/DHS_1997/MDHR31DT/MDHR31FL.DTA") |> build_year(1997, "data/derived/hh_1997_rural_simpler.rds", 1995:1997)
hr_2008_final <- read_dta("data/raw/dhs/DHS_2008/MDHR51DT/MDHR51FL.DTA") |> build_year(2008, "data/derived/hh_2008_rural_simpler.rds", 2006:2008)
hr_2011_final <- read_dta("data/raw/dhs/DHS_2011/MDHR61DT/MDHR61FL.DTA") |> build_year(2011, "data/derived/hh_2011_rural_simpler.rds", 2009:2011)
hr_2013_final <- read_dta("data/raw/dhs/DHS_2013/MDHR6ADT/MDHR6AFL.DTA") |> build_year(2013, "data/derived/hh_2013_rural_simpler.rds", 2011:2013)
hr_2016_final <- read_dta("data/raw/dhs/DHS_2016/MDHR71DT/MDHR71FL.DTA") |> build_year(2016, "data/derived/hh_2016_rural_simpler.rds", 2014:2016)
hr_2021_final <- read_dta("data/raw/dhs/DHS_2021/MDHR81DT/MDHR81FL.DTA") |> build_year(2021, "data/derived/hh_2021_rural_simpler.rds", 2019:2021)
hr_2018_final <- read_spss("data/raw/mics/2018/SPSS datasets/hh.sav") |>
  completed_mics() |>
  select(hv001 = HH1, hv002 = HH2, hv219 = HHSEX, hv220 = HHAGE) |>
  build_year(2018, "data/derived/hh_2018_rural_simpler.rds", 2016:2018)

hr_consolidated <- bind_rows(
  hr_1997_final, hr_2008_final, hr_2011_final,
  hr_2013_final, hr_2016_final, hr_2018_final, hr_2021_final
)
write_rds(hr_1997_final, "data/derived/hr_1997_final.rds")
write_rds(hr_2008_final, "data/derived/hr_2008_final.rds")
write_rds(hr_2011_final, "data/derived/hr_2011_final.rds")
write_rds(hr_2013_final, "data/derived/hr_2013_final.rds")
write_rds(hr_2016_final, "data/derived/hr_2016_final.rds")
write_rds(hr_2018_final, "data/derived/hr_2018_final.rds")
write_rds(hr_2021_final, "data/derived/hr_2021_final.rds")
write_rds(hr_consolidated, "data/derived/hr_consolidated_1997_2008_2011_2013_2016_2018_2021.rds")
cat("10 km consolidated files saved.\n"); flush.console()

cat("=== 2. Rebuilding 5 km and 15 km consolidated hr_*_final_*km.rds ===\n"); flush.console()
source("utils/data_consolidate_radii.R")
consolidate_radius_inputs(build_year, allow_incomplete = FALSE)
cat("5 km and 15 km consolidated files saved.\n"); flush.console()

cat("=== 3. Refreshing SPEI in permanent-decree & default-GenMatch caches ===\n"); flush.console()
waves <- c(1997L, 2008L, 2011L, 2013L, 2016L, 2018L, 2021L)
for (yr in waves) {
  hr <- readRDS(sprintf("data/derived/hr_%d_final.rds", yr))
  spei_cols <- paste0("spei_wc_", (yr - 2L):yr)
  spei_lu <- hr |>
    sf::st_drop_geometry() |>
    select(hv001, hv002, all_of(spei_cols)) |>
    distinct()

  perm_path <- sprintf("documentation/permanent_decree_estimation/data/data_matched_%d.rds", yr)
  if (file.exists(perm_path)) {
    dm <- readRDS(perm_path)
    n0 <- nrow(dm)
    dm_new <- dm |>
      select(-any_of(spei_cols)) |>
      left_join(spei_lu, by = c("hv001", "hv002"))
    stopifnot(nrow(dm_new) == n0, all(is.finite(dm_new[[paste0("spei_wc_", yr - 1L)]])))
    saveRDS(dm_new, perm_path)
  }

  gm_path <- sprintf("data/derived_robustness/data_matched_genmatch_default_%d.rds", yr)
  if (file.exists(gm_path)) {
    dm <- readRDS(gm_path)
    n0 <- nrow(dm)
    dm_new <- dm |>
      select(-any_of(spei_cols)) |>
      left_join(spei_lu, by = c("hv001", "hv002"))
    stopifnot(nrow(dm_new) == n0, all(is.finite(dm_new[[paste0("spei_wc_", yr - 1L)]])))
    saveRDS(dm_new, gm_path)
  }
}
cat("Permanent-decree & default-GenMatch matched caches refreshed.\n")
