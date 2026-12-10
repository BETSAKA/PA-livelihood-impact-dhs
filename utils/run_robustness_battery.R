# =====================================================================
# run_robustness_battery.R — Run the full isolated H1 staggered DiD
# robustness suite (01, 02, 03, 03b, 04) cleanly in sequence.
# =====================================================================
args <- commandArgs(trailingOnly = TRUE)
all_scripts <- c(
  "01"  = "documentation/h1_staggered_did_robustness/01_prepare_data_and_diagnostics.R",
  "02"  = "documentation/h1_staggered_did_robustness/02_run_estimator_battery.R",
  "03"  = "documentation/h1_staggered_did_robustness/03_structural_pretrends_honestdid.R",
  "03b" = "documentation/h1_staggered_did_robustness/03b_honestdid_and_cs_pretrends.R",
  "04"  = "documentation/h1_staggered_did_robustness/04_make_figures_and_tables.R"
)
scripts <- if (length(args) > 0L) unname(all_scripts[args]) else unname(all_scripts)

for (sc in scripts) {
  cat(sprintf("\n================ Running %s ================\n", sc)); flush.console()
  t0 <- Sys.time()
  env <- new.env(parent = globalenv())
  source(sc, local = env)
  cat(sprintf("Finished %s in %.1f s\n", sc, as.numeric(difftime(Sys.time(), t0, units = "secs")))); flush.console()
}
cat("\n=== All 5 staggered DiD robustness scripts completed cleanly ===\n")
