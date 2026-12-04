# Private artifact identity record; run only after upstream writes have completed.
private <- "documentation/jde_revision/private_A"
stopifnot(dir.exists(private))
waves <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)
source_files <- c(
  "03-wealth-index-simplified.qmd",
  "04-variable-consolidation.qmd",
  list.files("utils", pattern = "^jde_.*\\.R$", full.names = TRUE),
  list.files("utils/wealth", pattern = "\\.R$", full.names = TRUE)
)
raw <- c(
  "data/raw/dhs/DHS_1997/MDHR31DT/MDHR31FL.DTA",
  "data/raw/dhs/DHS_2008/MDHR51DT/MDHR51FL.DTA",
  "data/raw/dhs/DHS_2011/MDHR61DT/MDHR61FL.DTA",
  "data/raw/dhs/DHS_2013/MDHR6ADT/MDHR6AFL.DTA",
  "data/raw/dhs/DHS_2016/MDHR71DT/MDHR71FL.DTA",
  "data/raw/dhs/DHS_2021/MDHR81DT/MDHR81FL.DTA",
  "data/raw/dhs/DHS_1997/MDWI31DT/MDWI31FL.DTA",
  "data/raw/dhs/DHS_1997/MDIR31DT/MDIR31FL.DTA",
  "data/raw/dhs/DHS_2021/MDIR81DT/MDIR81FL.DTA",
  "data/raw/dhs/DHS_2021/MDMR81DT/MDMR81FL.DTA",
  "data/raw/dhs/DHS_wealth_index/Madagascar DHS 2021.sps.txt",
  "data/raw/mics/2018/SPSS datasets/hh.sav",
  "data/raw/mics/2018/SPSS datasets/hl.sav"
)
caches <- c(
  "data/derived/spatial_covars_spei_staggered.rds",
  "data/derived_robustness/spatial_covars_spei_staggered_5km.rds",
  "data/derived/spatial_covars_spei_staggered_15km.rds",
  paste0(
    "data/derived/cluster_treatment_classification_staggered",
    c("", "_5km", "_15km"),
    ".csv"
  )
)
outputs <- c(
  sprintf("data/derived/hh_%d_rural_simpler.rds", waves),
  unlist(lapply(c("", "_5km", "_15km"), function(s) {
    sprintf("data/derived/hr_%d_final%s.rds", waves, s)
  })),
  list.files("data/derived/wealth_indices", full.names = TRUE),
  "data/derived/wealth_dispersion_clusters.rds",
  "data/derived/radius_upstream_status.csv",
  list.files(
    "data/derived",
    pattern = "^hr_consolidated_.*\\.rds$",
    full.names = TRUE
  )
)
paths <- unique(c(source_files, raw, caches, outputs))
manifest <- data.frame(
  path = paths,
  exists = file.exists(paths),
  role = ifelse(
    paths %in% source_files,
    "source",
    ifelse(
      paths %in% raw,
      "restricted raw",
      ifelse(paths %in% caches, "unchanged upstream cache", "generated output")
    )
  )
)
manifest$bytes <- file.info(paths)$size
manifest$md5 <- NA_character_
manifest$md5[manifest$exists] <- unname(tools::md5sum(paths[manifest$exists]))
write.csv(
  manifest,
  file.path(private, "artifact_manifest.csv"),
  row.names = FALSE
)
stopifnot(all(file.exists(c(source_files, raw, caches))))
cat(
  "Recorded",
  sum(manifest$exists),
  "artifact identities;",
  sum(!manifest$exists),
  "expected missing outputs (inspect manifest).\n"
)
