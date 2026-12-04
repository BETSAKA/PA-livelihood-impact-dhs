# Rscript --vanilla utils/jde_generate_wealth.R
# Regenerates only corrected historical and final pooled wealth scores.
Sys.setenv(OMP_NUM_THREADS = 2, OPENBLAS_NUM_THREADS = 2, MKL_NUM_THREADS = 2)
options(mc.cores = 2)
OUT <- "data/derived/wealth_indices"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
parse(file = "utils/wealth/historical_corrected.R") |> invisible()
parse(file = "utils/wealth/pooled_WI03.R") |> invisible()
source("utils/wealth/historical_corrected.R", local = TRUE)
source("utils/wealth/pooled_WI03.R", local = TRUE)
cat("PASS: corrected historical and final WI03 scores regenerated\n")
