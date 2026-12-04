# Read-only final validation of written Assignment A inputs.
suppressPackageStartupMessages({
  library(tidyverse)
  library(haven)
  library(sf)
  library(lubridate)
})
source("utils/jde_upstream_checks.R")
private <- "documentation/jde_revision/private_A"
baseline <- readRDS(file.path(private, "baseline.rds"))
waves <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)
key <- function(d) paste(d$hv001, d$hv002, sep = ":")
disp <- readRDS("data/derived/wealth_dispersion_clusters.rds")
stopifnot(!anyDuplicated(disp[c("DHSYEAR", "hv001")]))
scores <- read.csv(
  "data/derived/wealth_indices/WI03_household_scores_export.csv"
)
summaries <- list()
for (y in waves) {
  d <- readRDS(sprintf("data/derived/hh_%d_rural_simpler.rds", y))
  assert_household_qc(d, d$hv015)
  stopifnot(all(d$completed), all(d$wave == y), all(d$completion_raw == 1))
  s <- scores[scores$wave == y, ]
  j <- match(key(d), key(s))
  stopifnot(!anyNA(j), nrow(s) == nrow(d))
  for (v in c(
    "score_A",
    "score_B",
    "recon_rural_centile",
    "published_rural_centile"
  )) {
    stopifnot(isTRUE(all.equal(
      d[[v]],
      s[[v]][j],
      tolerance = 1e-12,
      check.attributes = FALSE
    )))
  }
  expected_pap <- if (y %in% c(2016, 2018, 2021)) {
    s$published_rural_centile[j]
  } else {
    s$recon_rural_centile[j]
  }
  stopifnot(identical(
    as.numeric(d$wealth_centile_rural_pap),
    as.numeric(expected_pap)
  ))
  groups <- split(d, d$hv001)
  for (g in groups) {
    q <- disp[disp$DHSYEAR == y & disp$hv001 == g$hv001[1], ]
    stopifnot(
      nrow(q) == 1,
      q$n_hh_cluster == nrow(g),
      q$n_wealth_valid == sum(is.finite(g$wealth_centile_rural_weighted)),
      q$n_index_A_valid == sum(is.finite(g$score_A)),
      all(g$n_hh_cluster == nrow(g))
    )
    for (pair in list(
      c("wealth_centile_rural_weighted", "wealth_sd_cluster"),
      c("score_A", "wealth_index_A_sd_cluster")
    )) {
      x <- g[[pair[1]]]
      x <- x[is.finite(x)]
      expected <- if (length(x) >= 2) sd(x) else NA_real_
      stopifnot(
        isTRUE(all.equal(q[[pair[2]]], expected)),
        isTRUE(all.equal(g[[pair[2]]], rep(expected, nrow(g))))
      )
    }
    x <- g$wealth_centile_rural_weighted
    z <- if (is.finite(sd(x, na.rm = TRUE)) && sd(x, na.rm = TRUE) > 0) {
      (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
    } else {
      rep(NA_real_, length(x))
    }
    stopifnot(isTRUE(all.equal(g$zscore_wealth, z, check.attributes = FALSE)))
  }
  summaries[[as.character(y)]] <- data.frame(
    wave = y,
    households = nrow(d),
    clusters = length(groups),
    missing_A = sum(is.na(d$score_A)),
    missing_B = sum(is.na(d$score_B)),
    missing_interview_date = sum(is.na(d$interview_date)),
    undefined_SD_wealth = sum(is.na(disp$wealth_sd_cluster[disp$DHSYEAR == y])),
    undefined_SD_A = sum(is.na(disp$wealth_index_A_sd_cluster[
      disp$DHSYEAR == y
    ]))
  )
}
summary <- bind_rows(summaries)
write.csv(
  summary,
  file.path(private, "final_outcomes_metadata.csv"),
  row.names = FALSE
)
print(summary)
# All generated arms must retain full rural interviewed rows and exact household outcomes.
radius_report <- list()
status <- read.csv("data/derived/radius_upstream_status.csv")
status <- bind_rows(
  data.frame(radius_km = 10L, wave = waves, available = TRUE),
  status
)
for (i in seq_len(nrow(status))) {
  row <- status[i, ]
  if (!row$available) {
    next
  }
  y <- row$wave
  radius <- row$radius_km
  suffix <- if (radius == 10) "" else paste0("_", radius, "km")
  path <- sprintf("data/derived/hr_%d_final%s.rds", y, suffix)
  d <- readRDS(path)
  hh <- readRDS(sprintf("data/derived/hh_%d_rural_simpler.rds", y))
  assert_household_qc(d, d$hv015)
  j <- match(key(d), key(hh))
  stopifnot(nrow(d) == nrow(hh), !anyNA(j), all(d$DHSYEAR == y))
  for (v in names(hh)) {
    stopifnot(isTRUE(all.equal(d[[v]], hh[[v]][j], check.attributes = FALSE)))
  }
  old <- baseline[[path]]
  if (!is.null(old)) {
    j <- match(key(d), key(old))
    stopifnot(!anyNA(j))
    for (v in setdiff(
      names(old),
      c("wealth_centile_rural_simple", "zscore_wealth")
    )) {
      if (v == "geometry" && inherits(old, "sf")) {
        stopifnot(identical(
          sf::st_as_text(sf::st_geometry(d)),
          sf::st_as_text(sf::st_geometry(old[j, ]))
        ))
      } else if (
        !isTRUE(all.equal(
          d[[v]],
          old[[v]][j],
          check.attributes = FALSE
        ))
      ) {
        stop("Existing radius field changed: ", radius, " km / ", y, " / ", v)
      }
    }
  }
  required <- c(
    "hv005",
    "hv219",
    "hv220",
    "GROUP",
    "WDPAID",
    if (radius == 10) "treatment_year" else "STATUS_YR",
    "treatment_date",
    "treated_now",
    "IUCN_CAT",
    "treecover_area_2000",
    "slope_2000",
    "elevation_2000",
    "population_count_2000",
    "traveltime_2000_2000",
    paste0("spei_wc_", (y - 2):y)
  )
  stopifnot(all(required %in% names(d)))
  # Direct source-classification equality, including excluded and missing spatial records.
  cls <- read.csv(paste0(
    "data/derived/cluster_treatment_classification_staggered",
    suffix,
    ".csv"
  ))
  cls <- cls[cls$DHSYEAR == y, ]
  j <- match(d$hv001, cls$DHSCLUST)
  for (v in intersect(
    c(
      "GROUP",
      "WDPAID",
      "treatment_year",
      "treatment_date",
      "treated_now",
      "IUCN_CAT"
    ),
    names(cls)
  )) {
    stopifnot(isTRUE(all.equal(d[[v]], cls[[v]][j], check.attributes = FALSE)))
  }
  radius_report[[length(radius_report) + 1]] <- data.frame(
    radius_km = radius,
    wave = y,
    households = nrow(d),
    matched_eligibility = sum(d$GROUP %in% c("Treatment", "Control")),
    all_existing_fields_preserved = TRUE
  )
}
write.csv(
  bind_rows(radius_report),
  file.path(private, "final_radius_validation.csv"),
  row.names = FALSE
)
d <- readRDS("data/derived/hr_2008_final.rds")
late <- d %>%
  filter(
    GROUP == "Treatment",
    as.Date(treatment_date) == as.Date("2008-12-02"),
    interview_date > as.Date(treatment_date)
  )
days <- as.integer(late$interview_date - as.Date(late$treatment_date))
timing <- data.frame(
  households = nrow(late),
  EAs = n_distinct(late$hv001),
  PAs = n_distinct(late$WDPAID),
  min_days = min(days),
  max_days = max(days)
)
print(timing)
stopifnot(
  nrow(late) == 276,
  n_distinct(late$hv001) == 9,
  n_distinct(late$WDPAID) == 5,
  min(days) == 18,
  max(days) == 196
)
write.csv(timing, file.path(private, "timing_retention.csv"), row.names = FALSE)
writeLines(capture.output(sessionInfo()), file.path(private, "sessionInfo.txt"))
cat(
  "PASS: generated outcomes, full-cluster dispersion, dates, controls and existing classifications\n"
)
if (any(!status$available)) {
  cat("BLOCKED: all-wave radius readiness; missing current inputs:\n")
  print(status[!status$available, ])
} else {
  cat("PASS: seven waves in all radius arms\n")
}
