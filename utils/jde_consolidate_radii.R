# Reuse chapter 04 consolidation with the existing radius-specific inputs.
# No geographic reclassification, matching or effect estimation.
consolidate_radius_inputs <- function(
  build_year,
  allow_incomplete = FALSE,
  radii = names(covar_paths)
) {
  paths <- c(
    "1997" = "data/raw/dhs/DHS_1997/MDHR31DT/MDHR31FL.DTA",
    "2008" = "data/raw/dhs/DHS_2008/MDHR51DT/MDHR51FL.DTA",
    "2011" = "data/raw/dhs/DHS_2011/MDHR61DT/MDHR61FL.DTA",
    "2013" = "data/raw/dhs/DHS_2013/MDHR6ADT/MDHR6AFL.DTA",
    "2016" = "data/raw/dhs/DHS_2016/MDHR71DT/MDHR71FL.DTA",
    "2021" = "data/raw/dhs/DHS_2021/MDHR81DT/MDHR81FL.DTA"
  )
  waves <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)
  covar_paths <- c(
    "5" = "data/derived_robustness/spatial_covars_spei_staggered_5km.rds",
    "15" = "data/derived/spatial_covars_spei_staggered_15km.rds"
  )
  status <- list()
  for (radius in radii) {
    e <- new.env(parent = environment(build_year))
    e$all_covars <- readRDS(covar_paths[[radius]]) %>%
      dplyr::select(
        DHSYEAR,
        DHSCLUST,
        URBAN_RURA,
        treecover_area,
        slope,
        elevation,
        population_count,
        traveltime_2000,
        spei_wc
      )
    e$all_class <- read.csv(sprintf(
      "data/derived/cluster_treatment_classification_staggered_%skm.csv",
      radius
    ))
    for (x in list(e$all_covars, e$all_class)) {
      stopifnot(
        all(unique(x$DHSYEAR) %in% waves),
        !anyDuplicated(sf::st_drop_geometry(x)[c("DHSYEAR", "DHSCLUST")])
      )
    }
    available <- waves[
      waves %in% e$all_covars$DHSYEAR & waves %in% e$all_class$DHSYEAR
    ]
    status[[radius]] <- data.frame(
      radius_km = as.integer(radius),
      wave = waves,
      available = waves %in% available
    )
    if (length(available) != length(waves)) {
      warning(
        "BLOCKER: missing current radius inputs at ",
        radius,
        " km, waves ",
        paste(setdiff(waves, available), collapse = ", ")
      )
      if (!allow_incomplete) stop("Incomplete radius inputs")
    }
    builder <- build_year
    environment(builder) <- e
    outputs <- lapply(available, function(y) {
      message("Consolidating ", radius, " km, wave ", y)
      if (y == 2018) {
        hr <- completed_mics(haven::read_spss(
          "data/raw/mics/2018/SPSS datasets/hh.sav"
        )) %>%
          dplyr::select(hv001 = HH1, hv002 = HH2, hv219 = HHSEX, hv220 = HHAGE)
      } else {
        hr <- haven::read_dta(paths[[as.character(y)]])
      }
      out <- builder(hr, y, sprintf("data/derived/hh_%d_rural_simpler.rds", y))
      # Radius classification files carry STATUS_YR; the primary arm has
      # treatment_year. Required fields follow each arm's existing schema.
      required <- c(
        "hv005",
        "hv219",
        "hv220",
        "GROUP",
        "WDPAID",
        "STATUS_YR",
        "treatment_date",
        "treated_now",
        "IUCN_CAT",
        "treecover_area_2000",
        "slope_2000",
        "elevation_2000",
        "population_count_2000",
        "traveltime_2000_2000",
        paste0("spei_wc_", (y - 2):y),
        "wealth_centile_rural_pap",
        "score_A",
        "score_B"
      )
      stopifnot(all(required %in% names(out)))
      readr::write_rds(
        out,
        sprintf("data/derived/hr_%d_final_%skm.rds", y, radius)
      )
      out
    })
    consolidated <- dplyr::bind_rows(outputs)
    assert_household_qc(consolidated, consolidated$hv015)
    readr::write_rds(
      consolidated,
      sprintf(
        "data/derived/hr_consolidated_%skm_%s.rds",
        radius,
        paste(available, collapse = "_")
      )
    )
  }
  status <- dplyr::bind_rows(status)
  status_path <- "data/derived/radius_upstream_status.csv"
  # Partial rerun (radii subset): merge with the recorded rows of the other
  # arms instead of replacing the whole manifest.
  if (length(radii) < length(names(covar_paths)) && file.exists(status_path)) {
    prev <- read.csv(status_path)
    prev <- prev[!prev$radius_km %in% as.integer(radii), , drop = FALSE]
    status <- dplyr::bind_rows(prev, status)
    status <- status[order(status$radius_km, status$wave), ]
  }
  readr::write_csv(status, status_path)
  status
}
