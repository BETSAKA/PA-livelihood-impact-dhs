# =====================================================================
# Précalcul du SPEI annuel (échelle 12, référence 1981–2021) pour
# l'ensemble des grappes DHS au tampon de 15 km — produit
# data/derived/spatial_covars_spei_staggered_15km.rds
#
# Entrée : extraction long format au tampon de 15 km
# (spatial_covars_staggered_15km.rds : worldclim tmin/tmax/précipitations
# mensuelles 1980–2021 + covariables statiques, 3 175 grappes).
# AUCUNE acquisition ou extraction mapme.biodiversity n'est effectuée
# ici : seule la transformation long -> large et le calcul SPEI
# (Hargreaves + SPEI mensuel, moyenne annuelle) sont exécutés.
#
# Sortie : structure identique au produit 5 km
# (spatial_covars_spei_staggered_5km.rds) — une ligne par grappe,
# colonnes list treecover_area / slope / elevation / population_count /
# traveltime_2000 / temperature_min_wc / temperature_max_wc /
# precipitation_wc, geometry, lat, et spei_wc au format long
# {datetime, variable, unit, value} (variable = "spei_scale12_mean").
# Les colonnes de classification embarquées dans l'extraction source
# (groupe, WDPAID, STATUS_YR, IUCN_CAT, dist_km) sont volontairement
# écartées : la classification 15 km est rejointe à l'étape de
# consolidation du chapitre 09 depuis l'export courant de 01.
#
# Usage (console R, à la racine du projet) :
#   source("utils/spatial_compute_spei_15km.R")
# ou en batch :
#   Rscript utils/spatial_compute_spei_15km.R [in_path] [out_path] [limit]
# =====================================================================

library(SPEI) # Calcul de l'indice SPEI
library(tidyverse) # Manipulation de données
library(sf) # Géométries des grappes

argv <- commandArgs(trailingOnly = TRUE)
in_path <- if (length(argv) >= 1) {
  argv[1]
} else {
  "data/covars_available/spatial_covars_staggered_15km.rds"
}
out_path <- if (length(argv) >= 2) {
  argv[2]
} else {
  "data/derived/spatial_covars_spei_staggered_15km.rds"
}
limit <- if (length(argv) >= 3) as.integer(argv[3]) else NA_integer_

stopifnot(
  "fichier d'extraction 15 km introuvable" = file.exists(in_path)
)

cat(">> lecture", in_path, "\n")
raw <- readRDS(in_path)
stopifnot(all(
  c(
    "DHSYEAR",
    "DHSCLUST",
    "LATNUM",
    "LONGNUM",
    "assetid",
    "datetime",
    "variable",
    "unit",
    "value"
  ) %in%
    names(raw)
))

# ---- métadonnées grappes (une ligne par grappe) ---------------------
meta_cols <- c(
  "DHSID",
  "DHSCC",
  "DHSYEAR",
  "DHSCLUST",
  "CCFIPS",
  "ADM1FIPS",
  "ADM1FIPSNA",
  "ADM1SALBNA",
  "ADM1SALBCO",
  "ADM1DHS",
  "ADM1NAME",
  "DHSREGCO",
  "DHSREGNA",
  "SOURCE",
  "URBAN_RURA",
  "LATNUM",
  "LONGNUM",
  "ALT_GPS",
  "ALT_DEM",
  "DATUM",
  "assetid"
)
clusters <- raw |>
  dplyr::distinct(dplyr::across(dplyr::all_of(meta_cols))) |>
  dplyr::arrange(DHSYEAR, DHSCLUST)
n_clusters <- nrow(clusters)
cat(">> grappes :", n_clusters, "\n")
stopifnot(n_clusters == 3175L)

if (!is.na(limit)) {
  clusters <- head(clusters, limit)
  cat(">> mode smoke test : limite à", limit, "grappes\n")
}

# ---- colonnes list depuis le format long ----------------------------
# Schéma élément identique au produit 5 km :
# tibble(datetime <dttm>, variable <chr>, unit <chr>, value <dbl>)
mk_list_col <- function(var) {
  raw |>
    dplyr::filter(variable == var) |>
    dplyr::arrange(DHSYEAR, DHSCLUST, datetime) |>
    dplyr::group_by(DHSYEAR, DHSCLUST) |>
    dplyr::summarise(
      x = list(tibble(
        datetime = datetime,
        variable = var,
        unit = unit,
        value = value
      )),
      .groups = "drop"
    )
}

static_vars <- c(
  treecover_area = "treecover",
  slope = "slope_mean",
  elevation = "elevation_mean",
  population_count = "population_mean",
  traveltime_2000 = "traveltime_2000_mean"
)
climate_vars <- c(
  temperature_min_wc = "worldclim_tmin_mean",
  temperature_max_wc = "worldclim_tmax_mean",
  precipitation_wc = "worldclim_prec_mean"
)

for (nm in names(c(static_vars, climate_vars))) {
  cat(">> pivot", nm, "\n")
  clusters <- clusters |>
    dplyr::left_join(
      mk_list_col(c(static_vars, climate_vars)[[nm]]),
      by = c("DHSYEAR", "DHSCLUST")
    ) |>
    dplyr::rename(!!nm := x)
}

# ---- géométrie et latitude ------------------------------------------
clusters_sf <- sf::st_as_sf(
  clusters,
  coords = c("LONGNUM", "LATNUM"),
  crs = 4326,
  remove = FALSE
) |>
  dplyr::mutate(lat = LATNUM)

# ---- SPEI (identique au bloc 15 km du chapitre 09) ------------------
compute_spei_annual <- function(tmin_tbl, tmax_tbl, prec_tbl, lat_deg) {
  d_tmin <- tibble(date = tmin_tbl$datetime, tmin = tmin_tbl$value)
  d_tmax <- tibble(date = tmax_tbl$datetime, tmax = tmax_tbl$value)
  d_prec <- tibble(date = prec_tbl$datetime, prec = prec_tbl$value)

  d_merged <- reduce(list(d_tmin, d_tmax, d_prec), left_join, by = "date") %>%
    arrange(date)

  d_clean <- drop_na(d_merged)

  if (nrow(d_clean) < 12) {
    return(tibble(year = 1981:2021, spei_mean = NA_real_))
  }

  pet <- SPEI::hargreaves(
    Tmin = d_clean$tmin,
    Tmax = d_clean$tmax,
    Pre = d_clean$prec,
    lat = lat_deg
  )

  wb <- d_clean$prec - pet

  wb_ts <- ts(
    wb,
    start = c(
      lubridate::year(min(d_clean$date)),
      lubridate::month(min(d_clean$date))
    ),
    frequency = 12
  )

  spei_obj <- SPEI::spei(
    wb_ts,
    scale = 12,
    ref.start = c(1981, 1),
    ref.end = c(2021, 12)
  )

  tibble(datetime = d_clean$date, spei = as.numeric(spei_obj$fitted)) |>
    filter(
      datetime >= as.Date("1981-01-01"),
      datetime <= as.Date("2021-12-31")
    ) |>
    mutate(year = lubridate::year(datetime)) |>
    group_by(year) |>
    summarise(spei_mean = mean(spei, na.rm = TRUE), .groups = "drop") |>
    tidyr::complete(year = 1981:2021, fill = list(spei_mean = NA_real_))
}

t0 <- Sys.time()
cat(">> calcul SPEI (", format(t0), ")...\n")
spei_list <- vector("list", nrow(clusters_sf))
for (i in seq_len(nrow(clusters_sf))) {
  r <- clusters_sf[i, ]
  s <- compute_spei_annual(
    tmin_tbl = r$temperature_min_wc[[1]],
    tmax_tbl = r$temperature_max_wc[[1]],
    prec_tbl = r$precipitation_wc[[1]],
    lat_deg = r$lat
  )
  spei_list[[i]] <- tibble(
    datetime = as.Date(paste0(s$year, "-01-01")),
    variable = "spei_scale12_mean",
    unit = "annual",
    value = s$spei_mean
  )
  if (i %% 250 == 0 || i == nrow(clusters_sf)) {
    cat(sprintf(
      ">> %d/%d grappes (%.1f min)\n",
      i,
      nrow(clusters_sf),
      as.numeric(difftime(Sys.time(), t0, units = "mins"))
    ))
  }
}
clusters_sf <- clusters_sf |> dplyr::mutate(spei_wc = spei_list)

# ---- garde-fous et sauvegarde ---------------------------------------
n_na_clusters <- sum(vapply(
  clusters_sf$spei_wc,
  function(x) all(is.na(x$value)),
  logical(1)
))
cat(">> grappes sans SPEI (série trop courte) :", n_na_clusters, "\n")
stopifnot(
  nrow(clusters_sf) == nrow(clusters),
  all(vapply(clusters_sf$spei_wc, nrow, integer(1)) == 41L)
)

dir.create(dirname(out_path), recursive = TRUE, showWarnings = FALSE)
saveRDS(clusters_sf, out_path)
cat(">> écrit :", out_path, "\n")
cat(
  ">> terminé en",
  round(as.numeric(difftime(Sys.time(), t0, units = "mins")), 1),
  "min\n"
)
