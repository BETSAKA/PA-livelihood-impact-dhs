# Narrow C4 diagnostic of the covariance repair warned about in C3.
# Reuses identical outcomes/formulas/samples; never writes H2 production outputs.
options(warn = 1)
Sys.setlocale("LC_CTYPE", "English_United States.utf8")
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(fixest)
})
setFixest_nthreads(2)
x <- readRDS("documentation/jde_revision/private_C4/models.rds")
d <- x$data
stopifnot(nrow(d) == 11214, all(d$complete_case))
old <- read_csv("output/h2_c3_results.csv", show_col_types = FALSE)
report <- list()
models <- list()
check_model <- function(
  id,
  analysis,
  data,
  form,
  weights = NULL,
  hetero = FALSE
) {
  warnings_seen <- character()
  m <- withCallingHandlers(
    if (hetero) {
      feols(form, data = data, vcov = "hetero")
    } else {
      feols(form, data = data, weights = weights, cluster = ~cluster_uid)
    },
    warning = function(w) {
      warnings_seen <<- c(warnings_seen, conditionMessage(w))
    }
  )
  # Explicit vcov argument recomputes from estimating equations (not cached repair).
  raw <- if (hetero) {
    vcov(m, vcov = "hetero", vcov_fix = FALSE)
  } else {
    vcov(m, vcov = ~cluster_uid, vcov_fix = FALSE)
  }
  fixed <- vcov(m)
  er <- eigen(raw, symmetric = TRUE, only.values = TRUE)$values
  ef <- eigen(fixed, symmetric = TRUE, only.values = TRUE)$values
  sr <- sqrt(diag(raw))
  sf <- sqrt(diag(fixed))
  same <- old |>
    filter(spec_id == id, term == "treat_post", grepl(.env$analysis, .data$analysis))
  if (nrow(same) == 1) {
    stopifnot(
      abs(same$estimate - coef(m)["treat_post"]) < 1e-8,
      abs(same$std.error - sf["treat_post"]) < 1e-8
    )
  }
  nm <- paste(id, analysis, sep = "_")
  models[[nm]] <<- m
  report[[nm]] <<- data.frame(
    model = nm,
    formula = paste(deparse(formula(m)), collapse = " "),
    n_obs = nobs(m),
    warning_count = sum(grepl("not positive semi-definite", warnings_seen)),
    min_eigen_raw = min(er),
    min_eigen_repaired = min(ef),
    max_abs_covariance_change = max(abs(fixed - raw)),
    relative_frobenius_change = norm(fixed - raw, "F") / norm(raw, "F"),
    max_abs_se_change = max(abs(sf - sr)),
    max_relative_se_change = max(abs(sf / sr - 1)),
    effect_estimate = coef(m)["treat_post"],
    effect_se_raw = sr["treat_post"],
    effect_se_repaired = sf["treat_post"],
    effect_se_change = sf["treat_post"] - sr["treat_post"],
    effect_p_raw_covariance = 2 *
      pt(
        -abs(coef(m)["treat_post"] / sr["treat_post"]),
        degrees_freedom(m, "t")
      ),
    effect_p_reported = m$coeftable["treat_post", 4],
    C3_export_reproduced = nrow(same) == 1,
    stringsAsFactors = FALSE
  )
}
for (aa in c("endpoint", "placebo")) {
  yrs <- if (aa == "endpoint") c(2008, 2021) else c(1997, 2008)
  z <- d |>
    filter(DHSYEAR %in% yrs) |>
    mutate(post = as.integer(DHSYEAR == max(yrs)), treat_post = treat * post)
  f <- as.formula(paste(
    "zscore_wealth ~ treat + post + treat_post +",
    paste(x$controls, collapse = " + ")
  ))
  check_model("C15", aa, z, f, ~w_all)
}
static <- c(
  "spei_wc_n_1",
  "treecover_area_2000",
  "slope_2000",
  "elevation_2000",
  "population_count_2000",
  "traveltime_2000_2000"
)
cl <- d |>
  group_by(DHSYEAR, hv001) |>
  summarise(
    w_cluster = sum(w_all),
    age_w = weighted.mean(hv220, w_all),
    sex_f_w = weighted.mean(hv219 == "Femme", w_all),
    across(all_of(c("treat", static)), first),
    cluster_uid = first(cluster_uid),
    .groups = "drop"
  ) |>
  mutate(DHSYEAR = as.integer(DHSYEAR), hv001 = as.integer(hv001)) |>
  left_join(
    readRDS("data/derived/wealth_dispersion_clusters.rds"),
    by = c("DHSYEAR", "hv001")
  )
for (aa in c("endpoint", "placebo")) {
  yrs <- if (aa == "endpoint") c(2008, 2021) else c(1997, 2008)
  z <- cl |>
    filter(DHSYEAR %in% yrs) |>
    mutate(post = as.integer(DHSYEAR == max(yrs)), treat_post = treat * post)
  for (yy in c("wealth_sd_cluster", "wealth_index_A_sd_cluster")) {
    id <- ifelse(yy == "wealth_sd_cluster", "C16", "C17")
    f <- as.formula(paste(
      yy,
      "~ treat + post + treat_post +",
      paste(c(static, "age_w", "sex_f_w"), collapse = " + ")
    ))
    # Match the chapter's precise control-column order for numerical comparisons.
    f <- as.formula(paste(
      yy,
      "~ treat + post + treat_post +",
      paste(
        c("spei_wc_n_1", "age_w", "sex_f_w", setdiff(static, "spei_wc_n_1")),
        collapse = " + "
      )
    ))
    check_model(id, aa, z, f, ~w_cluster)
  }
  for (yy in c(
    "wealth_sd_cluster",
    "wealth_iqr_cluster",
    "wealth_mad_cluster",
    "wealth_p90_p10_cluster",
    "wealth_gini_cluster"
  )) {
    f <- as.formula(paste(
      yy,
      "~ treat + post + treat_post +",
      paste(static, collapse = " + ")
    ))
    check_model(paste0("supplementary_", yy), aa, z, f, hetero = TRUE)
  }
}
ans <- bind_rows(report)
write_csv(ans, "output/c3_covariance_repair_C4.csv")
saveRDS(
  models,
  "documentation/jde_revision/private_C4/c3_covariance_models.rds"
)
print(
  tibble::as_tibble(ans) |>
    select(
      model,
      warning_count,
      min_eigen_raw,
      max_abs_covariance_change,
      effect_se_change
    ),
  n = 20
)
