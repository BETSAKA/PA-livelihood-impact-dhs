# Scripted export of headline estimates and 80% cluster-robust MDEs.
# Reads ONLY validated canonical aggregate exports in output/ (no re-estimation):
#   output/main_results/h1_wealth_primary_estimates.csv  (C01 endpoint 2x2, C03 staggered did2s)
#   output/main_results/h2_inequality_estimates.csv      (C15 registered signed-z; C16-C17 corrective SDs)
# MDE at 80% power uses cluster-robust t quantiles with df = G - 1.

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
  stopifnot(nrow(r) == 1L)
  r
}

pick_h2 <- function(spec, analysis_regex, term) {
  r <- h2 |>
    filter(
      spec_id == spec,
      grepl(analysis_regex, analysis),
      row_type == "effect",
      term == !!term
    )
  stopifnot(nrow(r) == 1L)
  r
}

rows <- bind_rows(
  pick_h1("C01", "treat_post") |>
    transmute(
      spec_id,
      design = "2x2 DID (2008-2021)",
      outcome = "Relative rural wealth rank (centiles 0-100)",
      estimate, std_error = std.error, clusters = n_clusters,
      conf_low = conf.low, conf_high = conf.high,
      note = "Primary registered H1 outcome"
    ),
  pick_h1("C03", "treat_on::1") |>
    transmute(
      spec_id,
      design = "Staggered did2s (7 waves)",
      outcome = "Relative rural wealth rank (centiles 0-100)",
      estimate, std_error = std.error, clusters = n_clusters,
      conf_low = conf.low, conf_high = conf.high,
      note = "Main staggered H1 extension"
    ),
  pick_h2("C15", "endpoint DID", "treat_post") |>
    transmute(
      spec_id,
      design = "2x2 DID (2008-2021)",
      outcome = "Registered signed within-cluster z-score",
      estimate, std_error = std.error, clusters = n_clusters,
      conf_low = conf.low, conf_high = conf.high,
      note = "Transparency only; not an inequality measure (MDE does not measure inequality power)"
    ),
  pick_h2("C15", "staggered static did2s", "treat_on::1") |>
    transmute(
      spec_id,
      design = "Staggered did2s (7 waves)",
      outcome = "Registered signed within-cluster z-score",
      estimate, std_error = std.error, clusters = n_clusters,
      conf_low = conf.low, conf_high = conf.high,
      note = "Transparency only; not an inequality measure (MDE does not measure inequality power)"
    ),
  pick_h2("C16", "endpoint DID", "treat_post") |>
    transmute(
      spec_id,
      design = "2x2 DID (2008-2021)",
      outcome = "Village SD of rural wealth centiles (corrective H2)",
      estimate, std_error = std.error, clusters = n_clusters,
      conf_low = conf.low, conf_high = conf.high,
      note = "Corrective cluster-level dispersion measure (principal)"
    ),
  pick_h2("C16", "staggered static did2s", "treat_on::1") |>
    transmute(
      spec_id,
      design = "Staggered did2s (7 waves)",
      outcome = "Village SD of rural wealth centiles (corrective H2)",
      estimate, std_error = std.error, clusters = n_clusters,
      conf_low = conf.low, conf_high = conf.high,
      note = "Corrective cluster-level dispersion measure (principal)"
    ),
  pick_h2("C17", "endpoint DID", "treat_post") |>
    transmute(
      spec_id,
      design = "2x2 DID (2008-2021)",
      outcome = "Village SD of pooled asset Index A (corrective H2)",
      estimate, std_error = std.error, clusters = n_clusters,
      conf_low = conf.low, conf_high = conf.high,
      note = "Corrective cluster-level dispersion measure (fixed-scale SD)"
    ),
  pick_h2("C17", "staggered static did2s", "treat_on::1") |>
    transmute(
      spec_id,
      design = "Staggered did2s (7 waves)",
      outcome = "Village SD of pooled asset Index A (corrective H2)",
      estimate, std_error = std.error, clusters = n_clusters,
      conf_low = conf.low, conf_high = conf.high,
      note = "Corrective cluster-level dispersion measure (fixed-scale SD)"
    )
) |>
  mutate(mde_80 = mde_80(std_error, clusters)) |>
  select(spec_id, design, outcome, estimate, std_error, clusters, conf_low, conf_high, mde_80, note)

stopifnot(nrow(rows) == 8L, all(rows$clusters == c(187, 437, 187, 437, 187, 437, 187, 437)))

write_csv(rows, "paper/tables/key_results.csv")
message("Wrote paper/tables/key_results.csv from validated canonical exports (8 rows).")
print(rows |> select(-note), n = 8)
