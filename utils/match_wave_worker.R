# =====================================================================
# match_wave_worker.R — Parallel single-wave matching worker for
# Nosivolo / Excl-Dec-2008 sensitivities.
# Usage: Rscript --vanilla utils/match_wave_worker.R <nosivolo|early2008> <year1,year2,...>
# =====================================================================
suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(haven)
  library(lubridate)
  library(cobalt)
  library(rgenoud)
  library(Matching)
})

source("utils/spatial_classify_radii.R")
source("utils/matching_genetic.R")
source("utils/data_validate_upstream.R")
select <- dplyr::select
filter <- dplyr::filter

args <- commandArgs(trailingOnly = TRUE)
stopifnot(length(args) >= 2L)
scen <- args[1]
yrs_req <- as.integer(strsplit(args[2], ",", fixed = TRUE)[[1]])

MATCH_VARS <- c("treecover_area_2000", "slope_2000", "elevation_2000",
                "population_count_2000", "traveltime_2000_2000")

load_gps_wave <- function(yr) {
  if (yr == 2018L) {
    st_read("data/raw/mics/2018/GPS Datasets/MadagascarMICS2018GPS.shp", quiet = TRUE) |>
      select(DHSYEAR = SVYYEARS, DHSCLUST = HH1, URBAN_RURA = HH6,
             LATNUM = LATITUDE, LONGNUM = LONGITUDE) |>
      mutate(DHSYEAR = 2018L, DHSCLUST = as.integer(DHSCLUST),
             URBAN_RURA = if_else(URBAN_RURA == "Rural", "R", "U"))
  } else {
    p <- list(
      "1997" = "data/raw/dhs/DHS_1997/MDGE32FL/MDGE32FL.shp",
      "2008" = "data/raw/dhs/DHS_2008/MDGE53FL/MDGE53FL.shp",
      "2011" = "data/raw/dhs/DHS_2011/MDGE61FL/MDGE61FL.shp",
      "2013" = "data/raw/dhs/DHS_2013/MDGE6AFL/MDGE6AFL.shp",
      "2016" = "data/raw/dhs/DHS_2016/MDGE71FL/MDGE71FL.shp",
      "2021" = "data/raw/dhs/DHS_2021/MDGE81FL/MDGE81FL.shp"
    )[[as.character(yr)]]
    st_read(p, quiet = TRUE) |>
      select(DHSYEAR, DHSCLUST, URBAN_RURA, LATNUM, LONGNUM) |>
      mutate(DHSYEAR = as.integer(yr), DHSCLUST = as.integer(DHSCLUST))
  }
}

tc_prepare()
st <- tc_state
nosivolo_id <- 555697874L
early5_ids <- c(166880L, 555549460L, 555697877L, 555697878L, 555697897L)

if (scen == "nosivolo") {
  universe_ids <- c(st$pa_universe_ids_main, nosivolo_id)
  extra_excl_ids <- setdiff(st$pa_extra_excl_main, nosivolo_id)
  cache_dir <- "documentation/revision_sensitivities/nosivolo_cache"
} else if (scen == "early2008") {
  universe_ids <- setdiff(st$pa_universe_ids_main, early5_ids)
  extra_excl_ids <- c(st$pa_extra_excl_main, early5_ids)
  cache_dir <- "documentation/revision_sensitivities/excl_early5_cache"
} else {
  stop("Unknown scenario: ", scen)
}
dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

for (yr in yrs_req) {
  match_path <- file.path(cache_dir, sprintf("matching_result_%d.rds", yr))
  gen_path   <- file.path(cache_dir, sprintf("gen_weights_%d.rds", yr))
  if (file.exists(match_path) && file.exists(gen_path)) {
    cat(sprintf("[%s %d] Already cached -> skipping.\n", scen, yr)); flush.console()
    next
  }
  cls <- tc_classify_clusters(load_gps_wave(yr), yr, buffer_dist = 10000, state = st,
                              first_tbl = st$pa_first_main, universe_ids = universe_ids,
                              extra_excl_ids = extra_excl_ids) |>
    st_drop_geometry() |>
    mutate(DHSYEAR = as.integer(DHSYEAR), DHSCLUST = as.integer(DHSCLUST))

  hr_prod <- readRDS(sprintf("data/derived/hr_%d_final.rds", yr)) |> st_drop_geometry()
  hr_base <- hr_prod |>
    select(-any_of(c("GROUP", "WDPAID", "STATUS_YR", "IUCN_CAT",
                     "treatment_date", "treatment_year", "dist_km", "treated_now")))
  hr_sc <- hr_base |>
    left_join(cls |> select(-DHSYEAR), by = c("hv001" = "DHSCLUST"))

  elig_sc <- hr_sc |> filter(GROUP %in% c("Treatment", "Control")) |> drop_na(all_of(MATCH_VARS))
  elig_pr <- hr_prod |> filter(GROUP %in% c("Treatment", "Control")) |> drop_na(all_of(MATCH_VARS))
  same_frame <- (nrow(elig_sc) == nrow(elig_pr)) &&
    identical(paste(elig_sc$hv001, elig_sc$hv002, elig_sc$GROUP),
              paste(elig_pr$hv001, elig_pr$hv002, elig_pr$GROUP))

  if (same_frame) {
    cat(sprintf("[%s %d] Identical frame -> copying prod match.\n", scen, yr)); flush.console()
    mr <- readRDS(sprintf("data/derived/matching_result_%d.rds", yr))
    tr_idx <- mr$pair_index_treated; ct_idx <- sort(mr$pair_index_control)
    dm <- elig_sc[c(tr_idx, ct_idx), ]; dm$weights <- 1
    saveRDS(mr, match_path)
    saveRDS(dm, file.path(cache_dir, sprintf("data_matched_%d.rds", yr)))
    file.copy(sprintf("data/derived/gen_weights_%d.rds", yr), gen_path, overwrite = TRUE)
  } else {
    cat(sprintf("[%s %d] Changed frame (T=%d vs %d, C=%d vs %d) -> running genoud...\n",
                scen, yr, sum(elig_sc$GROUP == "Treatment"), sum(elig_pr$GROUP == "Treatment"),
                sum(elig_sc$GROUP == "Control"), sum(elig_pr$GROUP == "Control"))); flush.console()
    run_matching_year_v2(
      year = yr, dat = hr_sc, matching_variables = MATCH_VARS,
      cache_dir = cache_dir, file_suffix = "",
      overwrite = list(gen = !file.exists(gen_path), match = !file.exists(match_path))
    )
    cat(sprintf("[%s %d] DONE.\n", scen, yr)); flush.console()
  }
}
