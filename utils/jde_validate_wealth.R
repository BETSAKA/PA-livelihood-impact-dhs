# Validate regenerated scores against the frozen local WI_02/WI_03 exports.
suppressPackageStartupMessages(library(dplyr))
base <- "data/derived/wealth_indices"
reference <- "documentation/wealth-index-complex/WI_03"
key <- function(d) paste(d$wave, d$hv001, d$hv002, sep = ":")
compare <- function(generated, validated, cols) {
  stopifnot(
    !anyDuplicated(key(generated)),
    !anyDuplicated(key(validated)),
    setequal(key(generated), key(validated))
  )
  validated <- validated[match(key(generated), key(validated)), ]
  for (v in cols) {
    stopifnot(identical(is.na(generated[[v]]), is.na(validated[[v]])))
    delta <- abs(generated[[v]] - validated[[v]])
    stopifnot(all(delta[is.finite(delta)] < 1e-8))
  }
}
historical <- read.csv(file.path(
  base,
  "household_scores_historical_corrected.csv"
))
old <- read.csv(
  "documentation/wealth-index-complex/household_scores_historical_corrected.csv"
)
compare(
  historical,
  old,
  c("hv005", "hv271", "hv271a", "corrected_score", "corrected_rural_score")
)
scores <- read.csv(file.path(base, "WI03_household_scores_export.csv"))
old <- read.csv(file.path(reference, "WI03_household_scores_export.csv"))
compare(
  scores,
  old,
  c(
    "hv005",
    "recon_rural_centile",
    "published_rural_centile",
    "score_A",
    "score_B"
  )
)
stopifnot(all(is.na(scores$score_B[scores$wave == 1997])))
coef <- read.csv(file.path(base, "pooled_index_coefficients.csv"))
stopifnot(
  sum(coef$index == "A" & is.finite(coef$coef_std)) == 34,
  sum(coef$index == "B" & is.finite(coef$coef_std)) == 72
)
checks <- read.csv(file.path(base, "WI03_pca_assertions.csv"))
boolean <- c(
  "weights_positive_finite",
  "wave_weights_equal",
  "pooled_means_zero",
  "pooled_variances_one",
  "correlation_diag_one",
  "binary_variance_p1p",
  "unnorm_pc1_variance_equals_eigenvalue",
  "final_scores_standardized"
)
stopifnot(
  all(checks$value[checks$check %in% boolean] == 1),
  sum(checks$check %in% boolean) == 16
)
summary <- scores %>%
  group_by(wave) %>%
  summarise(
    n = n(),
    missing_A = sum(is.na(score_A)),
    missing_B = sum(is.na(score_B)),
    .groups = "drop"
  )
write.csv(
  summary,
  file.path(base, "integration_missingness.csv"),
  row.names = FALSE
)
print(summary)
cat(
  "PASS: corrected historical and final WI03 scores match validated exports; 34/72 indicators; all PCA assertions\n"
)
