# Run from project root: Rscript --vanilla utils/jde_run_upstream.R completion
# No render, matching, estimation, paper writes or interactive session access.
Sys.setenv(OMP_NUM_THREADS = 2, OPENBLAS_NUM_THREADS = 2, MKL_NUM_THREADS = 2)
options(mc.cores = 2)
suppressPackageStartupMessages({library(tidyverse); library(haven); library(sf)})
args <- commandArgs(TRUE)
stage <- if (length(args)) args[1] else "completion"
stopifnot(stage %in% c("completion", "final", "validate-completion", "wealth"))
private <- "documentation/jde_revision/private_A"
dir.create(private, recursive = TRUE, showWarnings = FALSE)
waves <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)
# Immutable baseline: never replace it on resume.
baseline_path <- file.path(private, "baseline.rds")
if (!file.exists(baseline_path)) {
  paths <- c(
    sprintf("data/derived/hh_%d_rural_simpler.rds", waves),
    unlist(lapply(c("", "_5km", "_15km"), function(s) {
      sprintf("data/derived/hr_%d_final%s.rds", waves, s)
    }))
  )
  paths <- paths[file.exists(paths)]
  saveRDS(setNames(lapply(paths, readRDS), paths), baseline_path)
}
baseline <- readRDS(baseline_path)
# Execute bounded R chunks, not the document/report side effects.
qmd_chunks <- function(path) {
  lines <- readLines(path, warn = FALSE)
  starts <- grep("^\x60\x60\x60\\{r", lines)
  lapply(starts, function(i) {
    end <- i + which(lines[(i + 1):length(lines)] == "\x60\x60\x60")[1]
    paste(lines[(i + 1):(end - 1)], collapse = "\n")
  })
}
env <- new.env(parent = globalenv())
if (stage != "validate-completion") {
options(warn = 1)
chunks03 <- qmd_chunks("03-wealth-index-simplified.qmd")
# First chunk is only a comparison figure, so load its packages without plotting.
eval(
  parse(
    text = 'library(tidyverse); library(haven); library(survey); source("utils/jde_upstream_checks.R")'
  ),
  env
)
selected03 <- if (stage == "wealth") chunks03[grepl("#\\| label: integrate-wealth-alternatives", chunks03)] else chunks03[-1]
for (code in selected03) {
  eval(parse(text = code), env)
}
chunks04 <- qmd_chunks("04-variable-consolidation.qmd")
# First three chunks build/write/check the primary arm; fourth builds radius inputs.
# Reporting is excluded.
for (code in if (stage == "wealth") list() else chunks04[seq_len(if (stage == "final") 4L else 3L)]) {
  eval(parse(text = code), env)
}
}
key <- function(d) paste(d$hv001, d$hv002, sep = ":")
reports <- lapply(waves, function(y) {
  path <- sprintf("data/derived/hh_%d_rural_simpler.rds", y)
  old <- baseline[[path]]
  new <- readRDS(path)
  idx <- match(key(new), key(old))
  stopifnot(
    !anyNA(idx),
    all(new$hv015 == 1),
    identical(
      as.numeric(old$wealth_centile_rural_weighted[idx]),
      as.numeric(new$wealth_centile_rural_weighted)
    ),
    identical(as.numeric(old$hv005[idx]), as.numeric(new$hv005))
  )
  if (y != 2018) {
    for (v in names(old)) {
      stopifnot(isTRUE(all.equal(
        old[[v]][idx],
        new[[v]],
        check.attributes = FALSE
      )))
    }
  }
  hp <- sprintf("data/derived/hr_%d_final.rds", y)
  before <- baseline[[hp]]
  after <- readRDS(hp)
  j <- match(key(after), key(before))
  stopifnot(!anyNA(j), nrow(after) == nrow(new))
  # All old fields except intentionally corrected simple centile and signed z.
  cols <- setdiff(
    names(before),
    c("wealth_centile_rural_simple", "zscore_wealth")
  )
  for (v in cols) {
    stopifnot(isTRUE(all.equal(
      before[[v]][j],
      after[[v]],
      check.attributes = FALSE
    )))
  }
  data.frame(
    wave = y,
    before = nrow(old),
    after = nrow(new),
    removed = nrow(old) - nrow(new),
    primary_unchanged = TRUE,
    existing_controls_classification_unchanged = TRUE
  )
})
report <- dplyr::bind_rows(reports)
stopifnot(
  report$before[report$wave == 2018] == 14421,
  report$after[report$wave == 2018] == 12889,
  report$removed[report$wave == 2018] == 1532
)
# Existing corrected cache is a cross-check only.
cached <- readRDS(
  "documentation/check_naresp_matching/cache_2018_corrected/hr_2018_corrected.rds"
)
now <- readRDS("data/derived/hr_2018_final.rds")
j <- match(key(now), key(cached))
stopifnot(!anyNA(j), nrow(now) == nrow(cached))
for (v in c(
  "hv005",
  "wealth_centile_rural_weighted",
  "wealth_centile_rural_simple",
  "zscore_wealth"
)) {
  stopifnot(isTRUE(all.equal(
    now[[v]],
    cached[[v]][j],
    check.attributes = FALSE
  )))
}
write.csv(
  report,
  file.path(private, paste0(stage, "_validation.csv")),
  row.names = FALSE
)
print(report)
cat(
  "PASS: completion, primary invariance, controls/classification and corrected-cache checks\n"
)

if (stage == "final") source("utils/jde_validate_upstream.R", local = new.env())
