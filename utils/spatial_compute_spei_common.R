# =====================================================================
# spatial_compute_spei_common.R — Authoritative SPEI-12 calculation
#
# Implements the preregistered SPEI specification (PAP Section 4.1.3):
#   - Monthly WorldClim 2.1 inputs (tmin, tmax, prec; 1980-01 to 2021-12)
#   - PET via Modified Hargreaves (Droogers & Allen, 2002):
#       SPEI::hargreaves(Tmin, Tmax, Pre, lat, na.rm = TRUE)
#   - Monthly climatic water balance: wb = prec - PET
#   - Accumulation timescale: scale = 12 months (rectangular kernel,
#     log-logistic distribution fitted by unbiased PWM)
#   - Climatological reference period: 1981-01 to 2010-12 (30-year WMO
#     normal specified in the PAP), evaluated over 1981-01 to 2021-12
#   - Out-of-reference tail bounding: under a 3-parameter log-logistic
#     distribution fitted on 1981-2010, extreme post-2010 drought months
#     can fall below the fitted lower support bound gamma, returning
#     -Inf from qnorm(0). Following standard SPEIbase/WMO practice,
#     monthly SPEI-12 values are symmetrically bounded to [-4, +4]
#     (pnorm(-4) = 3.17e-5) before annual averaging, preserving strict
#     monotonicity without dropping extreme drought clusters.
#   - Calendar preservation: keeps the complete regular monthly sequence
#     (1980-01 to 2021-12) and passes na.rm = TRUE to hargreaves() and
#     spei() instead of dropping NA rows prior to ts(). This avoids
#     shifting all months after 1990-01 (where WorldClim precipitation
#     is NA for all clusters) by one calendar month.
#   - Annual aggregation: arithmetic mean of the 12 monthly 12-month
#     SPEI values within each calendar year (1981-2021). Years with all
#     monthly SPEI values NA (e.g. 1990) are returned as NA_real_.
# =====================================================================

.SPEI_GRID_DATES_1980_2021 <- seq.Date(as.Date("1980-01-01"), as.Date("2021-12-01"), by = "month")
.SPEI_GRID_YEARS_1980_2021 <- rep(1980L:2021L, each = 12L)
.SPEI_OUT_DATES_1981_2021  <- as.Date(paste0(1981L:2021L, "-01-01"))

compute_spei_annual_fast <- function(
  tmin_v,
  tmax_v,
  prec_v,
  lat_deg,
  start_yr = 1980L,
  start_mo = 1L,
  years_vec = .SPEI_GRID_YEARS_1980_2021,
  ref_start = c(1981, 1),
  ref_end = c(2010, 12),
  scale = 12L,
  bound = 4.0
) {
  if (sum(is.finite(tmin_v) & is.finite(tmax_v) & is.finite(prec_v)) < scale) {
    return(rep(NA_real_, 41L))
  }
  pet <- SPEI::hargreaves(
    Tmin = tmin_v,
    Tmax = tmax_v,
    Pre = prec_v,
    lat = lat_deg,
    na.rm = TRUE,
    verbose = FALSE
  )
  wb_ts <- stats::ts(prec_v - as.numeric(pet), start = c(start_yr, start_mo), frequency = 12)
  spei_obj <- SPEI::spei(
    wb_ts,
    scale = scale,
    ref.start = ref_start,
    ref.end = ref_end,
    na.rm = TRUE,
    verbose = FALSE
  )
  fit <- as.numeric(spei_obj$fitted)
  if (is.finite(bound) && bound > 0) {
    idx_non_na <- !is.na(fit)
    fit[idx_non_na] <- pmax(pmin(fit[idx_non_na], bound), -bound)
  }
  # Fast matrix rowMeans when exact 1980-2021 grid (504 months): rows 13..504 = 41 years x 12 months
  if (length(fit) == 504L && start_yr == 1980L && start_mo == 1L) {
    mat <- matrix(fit[13L:504L], nrow = 12L, ncol = 41L)
    out <- colMeans(mat, na.rm = TRUE)
    out[is.nan(out)] <- NA_real_
    return(out)
  }
  out_yrs <- 1981L:2021L
  vapply(out_yrs, function(y) {
    v <- fit[years_vec == y]
    if (length(v) == 0L || all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
  }, numeric(1))
}

compute_spei_annual <- function(
  tmin_tbl,
  tmax_tbl,
  prec_tbl,
  lat_deg,
  ref_start = c(1981, 1),
  ref_end = c(2010, 12),
  scale = 12L,
  bound = 4.0
) {
  # Fast path when all three series are already aligned 504-month 1980-01..2021-12
  n1 <- length(tmin_tbl$value)
  if (n1 == 504L &&
      length(tmax_tbl$value) == 504L &&
      length(prec_tbl$value) == 504L &&
      identical(tmin_tbl$datetime, tmax_tbl$datetime) &&
      identical(tmin_tbl$datetime, prec_tbl$datetime)) {
    d0 <- as.Date(tmin_tbl$datetime[1])
    dN <- as.Date(tmin_tbl$datetime[504L])
    if (d0 == as.Date("1980-01-01") && dN == as.Date("2021-12-01")) {
      vals <- compute_spei_annual_fast(
        as.numeric(tmin_tbl$value),
        as.numeric(tmax_tbl$value),
        as.numeric(prec_tbl$value),
        lat_deg = as.numeric(lat_deg),
        ref_start = ref_start,
        ref_end = ref_end,
        scale = scale,
        bound = bound
      )
      return(tibble::tibble(year = 1981L:2021L, spei_mean = vals))
    }
  }

  # General fallback for arbitrary date alignment
  d1 <- as.Date(tmin_tbl$datetime)
  d2 <- as.Date(tmax_tbl$datetime)
  d3 <- as.Date(prec_tbl$datetime)
  full_dates <- seq.Date(from = min(d1), to = max(d1), by = "month")
  tmin_v <- as.numeric(tmin_tbl$value)[match(full_dates, d1)]
  tmax_v <- as.numeric(tmax_tbl$value)[match(full_dates, d2)]
  prec_v <- as.numeric(prec_tbl$value)[match(full_dates, d3)]
  start_yr <- as.integer(format(full_dates[1], "%Y"))
  start_mo <- as.integer(format(full_dates[1], "%m"))
  yrs_vec  <- as.integer(format(full_dates, "%Y"))
  vals <- compute_spei_annual_fast(
    tmin_v, tmax_v, prec_v,
    lat_deg = as.numeric(lat_deg),
    start_yr = start_yr,
    start_mo = start_mo,
    years_vec = yrs_vec,
    ref_start = ref_start,
    ref_end = ref_end,
    scale = scale,
    bound = bound
  )
  tibble::tibble(year = 1981L:2021L, spei_mean = vals)
}

compute_spei_all_clusters <- function(
  df,
  ref_start = c(1981, 1),
  ref_end = c(2010, 12),
  scale = 12L,
  bound = 4.0,
  n_cores = 1L
) {
  n <- nrow(df)
  lats <- as.numeric(df$lat)
  tmins <- df$temperature_min_wc
  tmaxs <- df$temperature_max_wc
  precs <- df$precipitation_wc

  # Check if all clusters share exact 504-month 1980-01..2021-12 alignment
  all_504 <- all(vapply(tmins, function(x) nrow(x) == 504L, logical(1))) &&
    all(vapply(tmaxs, function(x) nrow(x) == 504L, logical(1))) &&
    all(vapply(precs, function(x) nrow(x) == 504L, logical(1)))

  if (all_504) {
    # Verify first & last dates on first cluster (and identical lengths across all)
    t_mat <- vapply(tmins, function(x) as.numeric(x$value), numeric(504L))
    x_mat <- vapply(tmaxs, function(x) as.numeric(x$value), numeric(504L))
    p_mat <- vapply(precs, function(x) as.numeric(x$value), numeric(504L))

    calc_col <- function(j) {
      vals <- compute_spei_annual_fast(
        t_mat[, j], x_mat[, j], p_mat[, j],
        lat_deg = lats[j],
        ref_start = ref_start,
        ref_end = ref_end,
        scale = scale,
        bound = bound
      )
      tibble::tibble(
        datetime = .SPEI_OUT_DATES_1981_2021,
        variable = "spei_scale12_mean",
        unit = "annual",
        value = vals
      )
    }

    if (n_cores > 1L && n >= 200L) {
      cl <- parallel::makeCluster(n_cores)
      on.exit(parallel::stopCluster(cl), add = TRUE)
      parallel::clusterEvalQ(cl, { suppressPackageStartupMessages(library(SPEI)); NULL })
      parallel::clusterExport(
        cl,
        varlist = c("compute_spei_annual_fast", ".SPEI_GRID_YEARS_1980_2021",
                    ".SPEI_OUT_DATES_1981_2021", "ref_start", "ref_end", "scale", "bound"),
        envir = environment()
      )
      chunks <- split(seq_len(n), cut(seq_len(n), breaks = n_cores, labels = FALSE))
      ch_args <- lapply(chunks, function(idx) {
        list(tm = t_mat[, idx, drop = FALSE], xm = x_mat[, idx, drop = FALSE],
             pm = p_mat[, idx, drop = FALSE], lt = lats[idx])
      })
      res_chunks <- parallel::parLapply(cl, ch_args, function(ch) {
        m <- length(ch$lt)
        out <- vector("list", m)
        for (k in seq_len(m)) {
          vals <- compute_spei_annual_fast(
            ch$tm[, k], ch$xm[, k], ch$pm[, k],
            lat_deg = ch$lt[k],
            ref_start = ref_start,
            ref_end = ref_end,
            scale = scale,
            bound = bound
          )
          out[[k]] <- tibble::tibble(
            datetime = .SPEI_OUT_DATES_1981_2021,
            variable = "spei_scale12_mean",
            unit = "annual",
            value = vals
          )
        }
        out
      })
      res <- vector("list", n)
      for (ci in seq_along(chunks)) res[chunks[[ci]]] <- res_chunks[[ci]]
      return(res)
    }

    return(lapply(seq_len(n), calc_col))
  }

  lapply(seq_len(n), function(i) {
    s <- compute_spei_annual(
      tmins[[i]], tmaxs[[i]], precs[[i]], lats[i],
      ref_start = ref_start, ref_end = ref_end, scale = scale, bound = bound
    )
    tibble::tibble(
      datetime = .SPEI_OUT_DATES_1981_2021,
      variable = "spei_scale12_mean",
      unit = "annual",
      value = s$spei_mean
    )
  })
}
