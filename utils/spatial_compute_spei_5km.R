# =====================================================================
# Précalcul du SPEI annuel (échelle 12, référence 1981–2010, grille
# mensuelle régulière na.rm = TRUE) pour l'ensemble des grappes DHS
# (tampon 5 km) — met à jour data/derived_robustness/spatial_covars_spei_staggered_5km.rds
#
# Régénération explicite (à lancer à la racine du projet) :
#   source("utils/spatial_compute_spei_5km.R")
# =====================================================================

suppressPackageStartupMessages({
  library(SPEI)
  library(tidyverse)
  library(sf)
})

source("utils/spatial_compute_spei_common.R")

in_path <- "data/derived_robustness/spatial_covars_spei_staggered_5km.rds"
stopifnot("spatial_covars_spei_staggered_5km.rds introuvable" = file.exists(in_path))

t0 <- Sys.time()
spatial_covars_5km <- readRDS(in_path)
cat("Précalcul SPEI 5 km (réf. 1981–2010) :", nrow(spatial_covars_5km), "grappes...\n")

if (!"lat" %in% names(spatial_covars_5km)) {
  spatial_covars_5km <- spatial_covars_5km |>
    mutate(lat = st_coordinates(st_centroid(geometry))[, 2])
}

spatial_covars_5km$spei_wc <- compute_spei_all_clusters(
  spatial_covars_5km,
  ref_start = c(1981, 1),
  ref_end = c(2010, 12),
  scale = 12L
)

stopifnot(
  nrow(spatial_covars_5km) == 3175L,
  all(vapply(spatial_covars_5km$spei_wc, nrow, integer(1)) == 41L)
)

write_rds(as.data.frame(spatial_covars_5km), in_path)
cat(sprintf(
  "SPEI 5 km (annuel, réf. 1981–2010) enregistré en %.1f s dans %s\n",
  as.numeric(difftime(Sys.time(), t0, units = "secs")),
  in_path
))
