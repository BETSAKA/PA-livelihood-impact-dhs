# Scripted export of the principal results for the supplementary material.
# Replaces the former hand-maintained summary table.
# Reads ONLY the validated C-phase exports in output/ (no re-estimation):
#   output/main_results/h1_wealth_primary_estimates.csv  (C01 endpoint 2x2, C03 staggered did2s)
#   output/main_results/h2_inequality_estimates.csv          (C15 registered signed-z, 2x2 + staggered)
# MDE at 80% power uses cluster-robust t quantiles with df = G - 1,
# the same convention as the power chapter (11-power-analysis.qmd).

suppressPackageStartupMessages(library(tidyverse))

stopifnot(
  file.exists("output/main_results/h1_wealth_primary_estimates.csv"),
  file.exists("output/main_results/h2_inequality_estimates.csv")
)

h1 <- read_csv("output/main_results/h1_wealth_primary_estimates.csv", show_col_types = FALSE)
h2 <- read_csv("output/main_results/h2_inequality_estimates.csv", show_col_types = FALSE)

mde_80 <- function(se, G) (qt(0.975, G - 1) + qt(0.80, G - 1)) * se

pick_h1 <- function(spec, term) {
  r <- h1 |> filter(spec_id == spec, term == !!term)
  stopifnot(nrow(r) == 1)
  r
}
pick_h2 <- function(analysis_regex, term) {
  r <- h2 |>
    filter(
      spec_id == "C15",
      grepl(analysis_regex, analysis),
      row_type == "effect",
      term == !!term
    )
  stopifnot(nrow(r) == 1)
  r
}

rows <- bind_rows(
  pick_h1("C01", "treat_post") |>
    transmute(
      design = "2x2 DID",
      outcome = "Wealth percentile",
      estimate,
      std_error = std.error,
      clusters = n_clusters,
      conf_low = conf.low,
      conf_high = conf.high
    ),
  pick_h1("C03", "treat_on::1") |>
    transmute(
      design = "Staggered did2s",
      outcome = "Wealth percentile",
      estimate,
      std_error = std.error,
      clusters = n_clusters,
      conf_low = conf.low,
      conf_high = conf.high
    ),
  pick_h2("endpoint DID", "treat_post") |>
    transmute(
      design = "2x2 DID",
      outcome = "Registered within-cluster z-score",
      estimate,
      std_error = std.error,
      clusters = n_clusters,
      conf_low = conf.low,
      conf_high = conf.high
    ),
  pick_h2("staggered static did2s", "treat_on::1") |>
    transmute(
      design = "Staggered did2s",
      outcome = "Registered within-cluster z-score",
      estimate,
      std_error = std.error,
      clusters = n_clusters,
      conf_low = conf.low,
      conf_high = conf.high
    )
) |>
  mutate(mde_80 = mde_80(std_error, clusters)) |>
  select(
    design,
    outcome,
    estimate,
    std_error,
    clusters,
    conf_low,
    conf_high,
    mde_80
  )

stopifnot(nrow(rows) == 4L, all(rows$clusters == c(187, 437, 187, 437)))

write_csv(rows, "paper/tables/key_results.csv")
message("Wrote paper/tables/key_results.csv from validated exports")
print(rows, n = 4)
