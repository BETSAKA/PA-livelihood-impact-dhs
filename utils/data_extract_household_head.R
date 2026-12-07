# Metadata-only extraction from verified proposed_pipeline_helpers_02.R (lines 3-83).
# Frozen nominal-wave design: no treatment assignment or eligibility helpers.
household_metadata_02 <- function(raw, wave, survey = c("DHS", "MICS")) {
  survey <- match.arg(survey)
  cols <- if (survey == "DHS") {
    c("hv001", "hv002", "hv007", "hv006", "hv016", "hv015")
  } else {
    c("HH1", "HH2", "HH5Y", "HH5M", "HH5D", "HH46")
  }
  stopifnot(all(cols %in% names(raw)))
  v <- lapply(raw[cols], function(x) as.numeric(haven::zap_labels(x)))
  names(v) <- c(
    "hv001",
    "hv002",
    "year_raw",
    "month_raw",
    "day_raw",
    "completion_raw"
  )
  z <- tibble::as_tibble(v)
  z$interview_year <- ifelse(
    survey == "DHS" & wave == 1997 & z$year_raw < 100,
    z$year_raw + 1900,
    z$year_raw
  )
  z$interview_month <- z$month_raw
  z$interview_day <- z$day_raw
  z$interview_date <- suppressWarnings(lubridate::make_date(
    z$interview_year,
    z$interview_month,
    z$interview_day
  ))
  month_start <- suppressWarnings(lubridate::make_date(
    z$interview_year,
    z$interview_month,
    1
  ))
  year_start <- suppressWarnings(lubridate::make_date(z$interview_year, 1, 1))
  z$lo <- dplyr::coalesce(z$interview_date, month_start, year_start)
  z$hi <- dplyr::coalesce(
    z$interview_date,
    as.Date(lubridate::ceiling_date(month_start, "month") - lubridate::days(1)),
    suppressWarnings(lubridate::make_date(z$interview_year, 12, 31))
  )
  z$precision <- dplyr::case_when(
    !is.na(z$interview_date) ~ "day",
    !is.na(month_start) ~ "month",
    !is.na(year_start) ~ "year",
    TRUE ~ "missing"
  )
  z$completed <- z$completion_raw == 1
  z$wave <- as.integer(wave)
  z$date_source <- paste(survey, paste(cols[3:5], collapse = "/"))
  z$completion_source <- cols[6]
  z$date_invalid_or_coarse <- is.na(z$interview_date)
  # Do not silently substitute nominal wave year for actual interview year.
  stopifnot(!anyDuplicated(z[c("wave", "hv001", "hv002")]))
  z
}
attach_metadata_02 <- function(households, metadata, wave) {
  # Attach to the owner's FINAL rebuilt wealth product. Do not recalculate ranks.
  keys <- c("hv001", "hv002")
  stopifnot(
    !anyDuplicated(households[keys]),
    !anyDuplicated(metadata[keys]),
    all(metadata$wave == wave)
  )
  extras <- setdiff(names(metadata), keys)
  if (any(extras %in% names(households))) {
    stop(
      "Metadata columns already present: reconcile explicitly; do not create .x/.y fields."
    )
  }
  z <- dplyr::left_join(
    households,
    dplyr::mutate(metadata, .date_link = TRUE),
    by = keys,
    relationship = "one-to-one"
  )
  stopifnot(all(z$.date_link %in% TRUE))
  z$.date_link <- NULL
  z
}
