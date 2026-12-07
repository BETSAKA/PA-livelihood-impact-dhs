# Assignment A: fail rather than silently drop valid households.
assert_household_qc <- function(d, completion = NULL) {
  keys <- intersect(c("DHSYEAR", "hv001", "hv002"), names(d))
  stopifnot(
    all(c("hv001", "hv002", "hv005") %in% names(d)),
    !anyNA(d[keys]),
    anyDuplicated(d[keys]) == 0L,
    all(is.finite(d$hv005) & d$hv005 > 0)
  )
  if (!is.null(completion)) {
    stopifnot(all(!is.na(completion) & completion == 1))
  }
  invisible(d)
}
completed_mics <- function(d) {
  complete <- unname(attr(d$HH46, "labels")["COMPLETE"])
  stopifnot(length(complete) == 1L, !is.na(complete), complete == 1)
  dplyr::filter(d, HH46 == 1)
}
