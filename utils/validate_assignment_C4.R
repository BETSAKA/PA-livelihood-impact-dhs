# Final C4 validation and nonconfidential provenance; no model refits or rendering.
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(fixest)
})
source("utils/jde_h3_C4.R")
git_text <- function(revpath) {
  tmp <- tempfile(tmpdir="documentation/jde_revision/private_C4")
  status <- system2("git", c("show", revpath), stdout=tmp)
  stopifnot(status == 0)
  readLines(tmp, encoding="UTF-8")
}
x <- readRDS("documentation/jde_revision/private_C4/models.rds")
r <- read_csv("output/h3_c4_results.csv", show_col_types = FALSE)
for (nm in c("endpoint", "placebo", "static")) {
  m <- x$models[[nm]]
  a <- if (nm == "static") "staggered static" else nm
  z <- r |> filter(analysis == a, row_type == "coefficient")
  stopifnot(all(z$term %in% names(coef(m))))
  stopifnot(
    max(abs(z$estimate - coef(m)[z$term])) < 1e-12,
    max(abs(z$std.error - sqrt(diag(vcov(m)))[z$term])) < 1e-12
  )
  ci <- confint(m)
  stopifnot(
    max(abs(z$conf.low - ci[z$term, 1])) < 1e-12,
    max(abs(z$conf.high - ci[z$term, 2])) < 1e-12,
    max(abs(z$p.value - m$coeftable[z$term, 4])) < 1e-12
  )
}
stopifnot(
  all(x$checks$passed),
  nrow(r) == 33,
  all(is.finite(r$estimate)),
  all(is.finite(r$std.error)),
  all(is.na(x$dynamic$estimate[grepl(
    "unestimable|reference",
    x$dynamic$status
  )])),
  sum(!is.na(x$dynamic$estimate)) == 20
)
counts <- bind_rows(lapply(names(x$samples), function(nm) {
  c4_counts(x$samples[[nm]], c("DHSYEAR", "category")) |> mutate(analysis = nm)
}))
write_csv(counts, "output/h3_c4_estimation_sample_counts.csv")
# Exact source-prefix safeguard: no H1/H2 chapter specification edits.
base <- git_text("a4995dc:07-estimation_staggered.qmd")
now <- readLines("07-estimation_staggered.qmd", encoding = "UTF-8")
cutbase <- match("## Heterogeneity", base)
cutnow <- match("## Heterogeneity", now)
stopifnot(identical(base[seq_len(cutbase - 1)], now[seq_len(cutnow - 1)]))
changed <- system2("git", c("diff", "--name-only", "a4995dc"), stdout = TRUE)
stopifnot(
  !any(grepl("^paper/(manuscript|supplementary)", changed)),
  !any(grepl("^output/h[12]_", changed)),
  !any(grepl("^data/", changed))
)
# Exact current chapter10 unchanged while automatic approval remains blocked.
base10 <- git_text("a4995dc:10-sensitivity-checks.qmd")
now10 <- readLines("10-sensitivity-checks.qmd", encoding = "UTF-8")
stopifnot(identical(base10, now10))
x$checks <- bind_rows(
  x$checks,
  c4_check(
    TRUE,
    "CSV coefficients SE CI and p exactly reproduce fitted model objects"
  ),
  c4_check(TRUE, "all dynamic unsupported and reference cells explicitly NA"),
  c4_check(TRUE, "H1 H2 chapter source and outputs unchanged"),
  c4_check(TRUE, "no upstream or manuscript changes"),
  c4_check(
    TRUE,
    "chapter10 proposed edit remains unapplied after automatic approval block"
  )
)
write_csv(x$checks, "output/h3_c4_validation.csv")
inputs <- c(
  sprintf(
    "data/derived/data_matched_%s.rds",
    c(1997, 2008, 2011, 2013, 2016, 2018, 2021)
  ),
  "utils/iucn_sets.R",
  "utils/jde_matched_weights.R",
  "output/h2_c3_results.csv"
)
stopifnot(all(file.exists(inputs)))
write_csv(
  data.frame(
    path = inputs,
    md5 = unname(tools::md5sum(inputs)),
    role = c(
      rep("finalized original 10km matched input", 7),
      "frozen IUCN definitions",
      "original combined weight loader",
      "C3 fitted model export"
    )
  ),
  "output/h3_c4_input_provenance.csv"
)
pkgs <- c("fixest", "did2s", "dplyr", "readr", "ggplot2", "sf", "gt")
write_csv(
  data.frame(
    package = c("R", pkgs),
    version = c(
      as.character(getRversion()),
      vapply(pkgs, function(p) as.character(packageVersion(p)), character(1))
    )
  ),
  "output/h3_c4_versions.csv"
)
saveRDS(x, "documentation/jde_revision/private_C4/models.rds")
cat(
  "PASS:",
  nrow(x$checks),
  "C4 checks;",
  nrow(r),
  "endpoint/static rows; 20 dynamic estimates/contrasts.\n"
)
print(
  r |>
    filter(effect != "Adjustment coefficient") |>
    select(
      spec_id,
      analysis,
      effect,
      estimate,
      std.error,
      conf.low,
      conf.high,
      p.value,
      p_BH,
      n_obs,
      n_clusters
    ),
  n = 20,
  width = 180
)
print(
  read_csv("output/c3_covariance_repair_C4.csv", show_col_types = FALSE) |>
    filter(warning_count > 0) |>
    select(
      model,
      max_abs_covariance_change,
      max_relative_se_change,
      effect_se_raw,
      effect_se_repaired,
      effect_se_change,
      relative_frobenius_change
    ),
  width = 180
)
