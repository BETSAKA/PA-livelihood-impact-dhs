# =====================================================================
# Précalcul du SPEI annuel (échelle 12, référence 1981–2010, grille
# mensuelle régulière na.rm = TRUE) pour l'ensemble des grappes DHS
# (tampon 10 km) — produit data/derived/spatial_covars_spei_staggered.rds
#
# Régénération explicite (à lancer à la racine du projet) :
#   source("utils/spatial_compute_spei_10km.R")
# =====================================================================

suppressPackageStartupMessages({
  library(SPEI)
  library(tidyverse)
  library(sf)
})

source("utils/spatial_compute_spei_common.R")

stopifnot(
  "spatial_covars_staggered.rds introuvable : exécuter d'abord le précalcul spatial du chapitre 02" = file.exists(
    "data/derived/spatial_covars_staggered.rds"
  )
)

t0 <- Sys.time()
spatial_covars <- readRDS("data/derived/spatial_covars_staggered.rds")
cat("Précalcul SPEI 10 km (réf. 1981–2010) :", nrow(spatial_covars), "grappes...\n")

spatial_covars_spei <- spatial_covars |>
  mutate(lat = st_coordinates(st_centroid(geometry))[, 2])

spatial_covars_spei$spei_wc <- compute_spei_all_clusters(
  spatial_covars_spei,
  ref_start = c(1981, 1),
  ref_end = c(2010, 12),
  scale = 12L
)

stopifnot(
  nrow(spatial_covars_spei) == nrow(spatial_covars),
  all(vapply(spatial_covars_spei$spei_wc, nrow, integer(1)) == 41L)
)

spatial_covars_spei_df <- as.data.frame(spatial_covars_spei)
write_rds(
  spatial_covars_spei_df,
  "data/derived/spatial_covars_spei_staggered.rds"
)
cat(sprintf(
  "SPEI 10 km (annuel, réf. 1981–2010) enregistré en %.1f s dans data/derived/spatial_covars_spei_staggered.rds\n",
  as.numeric(difftime(Sys.time(), t0, units = "secs"))
))
