# Rscript --vanilla utils/wealth_generate_all.R
# Regenerates rural-only PCA and pooled fixed-scale household wealth scores.
Sys.setenv(OMP_NUM_THREADS = 2, OPENBLAS_NUM_THREADS = 2, MKL_NUM_THREADS = 2)
options(mc.cores = 2)
OUT <- "data/derived/wealth_indices"
dir.create(OUT, recursive = TRUE, showWarnings = FALSE)
parse(file = "utils/wealth_build_rural_pca.R") |> invisible()
parse(file = "utils/wealth_build_pooled_index.R") |> invisible()
source("utils/wealth_build_rural_pca.R", local = TRUE)
source("utils/wealth_build_pooled_index.R", local = TRUE)
cat("PASS: rural-only PCA and pooled fixed-scale wealth scores regenerated\n")
