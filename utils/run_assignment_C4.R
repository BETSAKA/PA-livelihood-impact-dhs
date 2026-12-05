# C4-only driver: reuse chapter setup, without fitting or writing H1/H2.
# Run from project root: Rscript --vanilla utils/run_assignment_C4.R
options(warn = 1)
Sys.setenv(
  OMP_NUM_THREADS = "2",
  OPENBLAS_NUM_THREADS = "2",
  MKL_NUM_THREADS = "2"
)
suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(haven)
  library(sf)
  library(fixest)
  library(did2s)
  library(ggplot2)
})
fixest::setFixest_nthreads(2)
dir.create(
  "documentation/jde_revision/private_C4",
  recursive = TRUE,
  showWarnings = FALSE
)
q <- readLines("07-estimation_staggered.qmd", encoding = "UTF-8")
# Exact existing data setup; boundaries asserted to prevent accidental model execution.
a <- match("survey_reference_date <- function(year) {", q)
b <- match('yvar <- "wealth_centile_rural_weighted"', q)
stopifnot(!is.na(a), !is.na(b), a < b)
eval(parse(text = q[a:b]), envir = .GlobalEnv)
a <- match("dat2 <- dat %>%", q)
b <- match("## Label for binned years", q) - 1L
stopifnot(!is.na(a), !is.na(b), a < b)
eval(parse(text = q[a:b]), envir = .GlobalEnv)
source("utils/jde_h3_C4.R")
h3_c4 <- c4_endpoint(dat2, controls_pap)
if (exists("c4_staggered")) {
  h3_c4 <- c4_staggered(h3_c4)
}
if (exists("c4_multiple_testing")) {
  h3_c4 <- c4_multiple_testing(h3_c4)
}
saveRDS(h3_c4, "documentation/jde_revision/private_C4/models.rds")
cat("C4 complete; private fitted model bundle saved.\n")
print(h3_c4$results)
