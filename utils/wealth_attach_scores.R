# Join full-reference WI_03 scores without changing primary outcomes or weights.
attach_wealth_indices <- function(d, wave, scores) {
  keys <- c("hv001", "hv002")
  stopifnot(!anyDuplicated(scores[c("wave", keys)]))
  s <- dplyr::filter(scores, .data$wave == .env$wave)
  stopifnot(
    nrow(s) == nrow(d),
    !anyDuplicated(d[keys]),
    nrow(dplyr::anti_join(d, s, by = keys)) == 0L,
    nrow(dplyr::anti_join(s, d, by = keys)) == 0L
  )
  s <- dplyr::rename(s, score_reference_weight = hv005)
  new_cols <- setdiff(names(s), keys)
  stopifnot(!any(new_cols %in% names(d)))
  out <- dplyr::left_join(d, s, by = keys, relationship = "one-to-one")
  # CSV numeric join keys must not change production key storage/labels.
  out[keys] <- d[keys]
  expected <- out$score_reference_weight * if (wave == 2018) 1e6 else 1
  delta <- expected - out$hv005
  if (wave == 2018) {
    stopifnot(all(delta >= -1e-8 & delta < 1 + 1e-8))
  } else {
    stopifnot(all(abs(delta) < 1e-8))
  }
  out <- out %>%
    dplyr::mutate(
      wealth_centile_rural_pap = if (.env$wave %in% c(2016, 2018, 2021)) {
        published_rural_centile
      } else {
        recon_rural_centile
      }
    ) %>%
    dplyr::select(-wave, -score_reference_weight)
  stopifnot(
    nrow(out) == nrow(d),
    all(is.finite(out$wealth_centile_rural_pap)),
    identical(out[names(d)], d)
  )
  if (wave == 1997) {
    stopifnot(all(is.na(out$score_B)))
  }
  out
}
