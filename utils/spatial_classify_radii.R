# =====================================================================
# treatment_classification_robustness.R — classification des grappes
# DHS/MICS pour les variantes géographiques de robustesse (buffers
# 5 km / 15 km du chapitre 09), strictement alignée sur la logique de
# 01-treatment-assignation.qmd (spécification principale) :
#   - univers de traitement : AP terrestres hors "Proposed", STATUS_YR
#     2008–dernière vague, hors lac Kinkony (décision d'équipe) ;
#   - datation : premier jalon juridique individuel (date_main du
#     registre exporté par 01, data/derived/pa_treatment_dates_provenance.csv
#     — source de vérité unique, aucune reconstruction locale du corpus
#     juridique) ;
#   - exclusions : clusters urbains, exposition pré-baseline (AP
#     antérieures à 2008), Rivière Nosivolo (G1) et AP sans date
#     individuelle résolue — un catchment exclu ne devient jamais un
#     contrôle ; traités futurs conservés (treated_now = 0) ;
#   - placebo 1997 construit avec l'univers et les limites de 2008 ;
#   - limites effectives à la date de référence du 1er juin (limite de
#     création pour les AP futures, état en vigueur pour les AP actives,
#     repli sur le dernier état antérieur si l'AP est dissoute) ;
#   - invariants T1–T10 réexécutés à chaque classification.
#
# Seule différence avec 01 : le rayon du buffer d'exposition
# (buffer_dist = 5 000 / 15 000 au lieu de 10 000).
#
# Toutes les fonctions et variables sont préfixées tc_ pour éviter toute
# collision avec l'environnement du chapitre 09 (qui définit notamment
# pa_first et survey_reference_date avec des recettes distinctes).
# =====================================================================

tc_state <- NULL

tc_prepare <- function(
  pa_gpkg = "data/PA_creation/dynamic_wdpa.gpkg",
  metadata_csv = "data/PA_creation/wdpa_data/dynamic_wdpa_metadata.csv",
  provenance_csv = "data/derived/pa_treatment_dates_provenance.csv"
) {
  stopifnot(
    "dynamic_wdpa.gpkg introuvable" = file.exists(pa_gpkg),
    "metadata dynamic_wdpa introuvable" = file.exists(metadata_csv),
    "registre de datation introuvable : exécuter d'abord 01-treatment-assignation.qmd" = file.exists(
      provenance_csv
    )
  )

  # ---- base dynamique (recette verbatim de 01) ------------------------
  sf_dynamic_wdpa <- sf::st_read(pa_gpkg, quiet = TRUE)
  sf::st_geometry(sf_dynamic_wdpa) <- "geometry"
  n_source <- sum(sf::st_layers(pa_gpkg)$features)
  stopifnot(
    "Import dynamic_wdpa : des entités de la source ont été perdues" = nrow(
      sf_dynamic_wdpa
    ) ==
      n_source
  )
  php_ids <- c(555547961L, 166880L)
  php_date <- as.Date("2015-04-21")
  stopifnot(
    "Mandrozo/Tsimembo : états Ramsar inattendus dans la source" = sum(
      sf_dynamic_wdpa$WDPAID %in%
        php_ids &
        sf_dynamic_wdpa$DESIG ==
          "Ramsar Site, Wetland of International Importance"
    ) ==
      4L
  )

  dynamic_wdpa_vect <- sf_dynamic_wdpa |>
    dplyr::filter(MARINE %in% 0:1) |>
    dplyr::mutate(
      STATUS_YR_DYN = dplyr::case_when(
        WDPAID == 555697871 ~ 2015,
        STATUS == "Proposed" ~ 2026,
        TRUE ~ as.integer(STATUS_YR)
      ),
      WDPAID = as.integer(WDPAID)
    ) |>
    dplyr::mutate(
      DESIG = dplyr::if_else(
        WDPAID %in%
          php_ids &
          DESIG == "Ramsar Site, Wetland of International Importance",
        "Paysage Harmonieux Protégé",
        DESIG
      )
    ) |>
    dplyr::filter(
      DESIG != "Ramsar Site, Wetland of International Importance"
    ) |>
    dplyr::filter(STATUS != "Inscribed") |>
    dplyr::select(
      WDPAID,
      NAME,
      DESIG,
      MANG_AUTH,
      IUCN_CAT,
      STATUS,
      STATUS_YR_DYN,
      zone_type,
      state_id,
      valid_from,
      valid_to
    )

  php_audit <- as.data.frame(dynamic_wdpa_vect)[,
    c(
      "WDPAID",
      "NAME",
      "DESIG",
      "zone_type",
      "state_id",
      "valid_from",
      "valid_to"
    )
  ]
  php_audit$valid_from <- as.Date(php_audit$valid_from)
  php_audit$valid_to <- as.Date(php_audit$valid_to)
  stopifnot(
    "Mandrozo/Tsimembo : absents du réseau national après le 21/04/2015" = sum(
      php_audit$WDPAID %in%
        php_ids &
        php_audit$valid_from <= php_date &
        (is.na(php_audit$valid_to) | php_audit$valid_to > php_date) &
        php_audit$DESIG == "Paysage Harmonieux Protégé"
    ) ==
      4L,
    "Mandrozo/Tsimembo : états antérieurs au 21/04/2015 modifiés" = all(
      php_audit$DESIG[
        php_audit$WDPAID %in% php_ids & php_audit$valid_from < php_date
      ] ==
        "Protection Temporaire"
    ),
    "Mandrozo/Tsimembo : désignations inattendues" = all(
      php_audit$DESIG[php_audit$WDPAID %in% php_ids] %in%
        c("Protection Temporaire", "Paysage Harmonieux Protégé")
    )
  )

  dynamic_wdpa_metadata <- readr::read_csv(metadata_csv, show_col_types = FALSE)

  survey_years <- c(1997, 2008, 2011, 2013, 2016, 2018, 2021)

  pa_states_analysis <- sf::st_as_sf(dynamic_wdpa_vect) |>
    dplyr::mutate(
      valid_from = as.Date(valid_from),
      valid_to = as.Date(valid_to)
    ) |>
    dplyr::mutate(
      valid_from = dplyr::if_else(
        WDPAID == 555697871 & valid_from < as.Date("2015-01-01"),
        as.Date("2015-01-01"),
        valid_from
      )
    ) |>
    dplyr::filter(zone_type == "external_boundary") |>
    sf::st_make_valid() |>
    dplyr::left_join(
      dynamic_wdpa_metadata |> dplyr::select(-STATUS),
      by = "WDPAID"
    ) |>
    dplyr::filter(is.na(STATUS) | STATUS != "Proposed") |>
    dplyr::select(
      WDPAID,
      STATUS,
      STATUS_YR,
      IUCN_CAT = IUCN_CAT.y,
      valid_from,
      valid_to,
      geometry
    ) |>
    dplyr::arrange(WDPAID, valid_from)

  pa_states_fixed <- pa_states_analysis |>
    dplyr::group_by(WDPAID) |>
    dplyr::slice_tail(n = 1) |>
    dplyr::ungroup()

  # ---- univers et datation -------------------------------------------
  tc_survey_reference_date <- function(year) {
    as.Date(sprintf("%d-06-01", year))
  }

  pa_first <- pa_states_analysis |>
    dplyr::group_by(WDPAID) |>
    dplyr::slice_min(valid_from, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    sf::st_drop_geometry() |>
    dplyr::select(WDPAID, STATUS, STATUS_YR, treatment_date = valid_from) |>
    dplyr::left_join(
      dynamic_wdpa_metadata |> dplyr::select(WDPAID, NAME),
      by = "WDPAID"
    ) |>
    dplyr::select(WDPAID, NAME, STATUS, STATUS_YR, treatment_date)

  last_wave <- max(survey_years)
  pa_universe_ids <- pa_first |>
    dplyr::filter(STATUS_YR >= 2008, STATUS_YR <= last_wave) |>
    dplyr::pull(WDPAID)
  pa_pre_ids <- pa_first |>
    dplyr::filter(STATUS_YR < 2008) |>
    dplyr::pull(WDPAID)

  kinkony_lake_id <- 20283L
  mahavavy_kinkony_id <- 352248L
  pa_universe_ids <- setdiff(pa_universe_ids, kinkony_lake_id)
  stopifnot(
    "Kinkony : le complexe 352248 doit être une AP antérieure à 2008" = mahavavy_kinkony_id %in%
      pa_pre_ids,
    "Kinkony : le lac 20283 doit être hors de l'univers de traitement" = !kinkony_lake_id %in%
      pa_universe_ids
  )

  # ---- registre de datation exporté par 01 ---------------------------
  prov <- readr::read_csv(provenance_csv, show_col_types = FALSE)
  nosivolo_id <- 555697874L

  pa_first_main <- prov |>
    dplyr::filter(!is.na(`Date principale`)) |>
    dplyr::transmute(
      WDPAID,
      NAME = AP,
      STATUS_YR = `Année source`,
      treatment_date = as.Date(`Date principale`),
      treatment_year = as.integer(format(treatment_date, "%Y"))
    )
  pa_unresolved_main <- prov |>
    dplyr::filter(`Non résolu`) |>
    dplyr::pull(WDPAID)

  pa_universe_ids_blanket <- setdiff(pa_universe_ids, nosivolo_id)
  pa_universe_ids_main <- setdiff(pa_universe_ids_blanket, pa_unresolved_main)
  pa_extra_excl_blanket <- nosivolo_id
  pa_extra_excl_main <- c(nosivolo_id, pa_unresolved_main)

  pa_first_blanket <- prov |>
    dplyr::transmute(
      WDPAID,
      NAME = AP,
      STATUS_YR = `Année source`,
      treatment_date = as.Date(`T0 (robustesse)`),
      treatment_year = as.integer(format(treatment_date, "%Y"))
    )

  pa_unresolved_permanent <- prov |>
    dplyr::filter(!`Statut permanent` %in% "resolved") |>
    dplyr::pull(WDPAID)
  pa_universe_ids_permanent <- setdiff(
    pa_universe_ids_blanket,
    pa_unresolved_permanent
  )
  pa_extra_excl_permanent <- c(nosivolo_id, pa_unresolved_permanent)
  pa_first_permanent <- prov |>
    dplyr::filter(`Statut permanent` == "resolved") |>
    dplyr::transmute(
      WDPAID,
      NAME = AP,
      STATUS_YR = `Année source`,
      treatment_date = as.Date(`Date permanente`),
      treatment_year = as.integer(format(treatment_date, "%Y"))
    )

  prop_ids <- dynamic_wdpa_metadata |>
    dplyr::filter(STATUS == "Proposed") |>
    dplyr::pull(WDPAID)

  tc_state <<- list(
    pa_states_analysis = pa_states_analysis,
    pa_states_fixed = pa_states_fixed,
    survey_years = survey_years,
    last_wave = last_wave,
    survey_reference_date = tc_survey_reference_date,
    pa_first = pa_first,
    pa_universe_ids = pa_universe_ids,
    pa_pre_ids = pa_pre_ids,
    pa_first_main = pa_first_main,
    pa_universe_ids_main = pa_universe_ids_main,
    pa_extra_excl_main = pa_extra_excl_main,
    pa_first_blanket = pa_first_blanket,
    pa_universe_ids_blanket = pa_universe_ids_blanket,
    pa_extra_excl_blanket = pa_extra_excl_blanket,
    pa_first_permanent = pa_first_permanent,
    pa_universe_ids_permanent = pa_universe_ids_permanent,
    pa_extra_excl_permanent = pa_extra_excl_permanent,
    nosivolo_id = nosivolo_id,
    prop_ids = prop_ids
  )
  invisible(tc_state)
}

tc_get_pa_network <- function(states, year, cutoff_date = "01/06") {
  md <- as.integer(strsplit(cutoff_date, "/")[[1]])
  ref_date <- as.Date(sprintf("%d-%02d-%02d", year, md[2], md[1]))
  states |>
    dplyr::filter(valid_from <= ref_date, is.na(valid_to) | ref_date < valid_to)
}

tc_pa_effective_states <- function(
  ids,
  ref_date,
  fixed = FALSE,
  state = tc_state
) {
  if (fixed) {
    return(state$pa_states_fixed |> dplyr::filter(WDPAID %in% ids))
  }
  state$pa_states_analysis |>
    dplyr::filter(WDPAID %in% ids) |>
    dplyr::left_join(
      state$pa_first_main |> dplyr::select(WDPAID, treatment_date),
      by = "WDPAID"
    ) |>
    dplyr::filter(valid_from <= pmax(ref_date, treatment_date)) |>
    dplyr::group_by(WDPAID) |>
    dplyr::slice_max(valid_from, n = 1, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(-treatment_date)
}

tc_pa_layers <- function(
  year,
  fixed = FALSE,
  state = tc_state,
  first_tbl = state$pa_first_main,
  universe_ids = state$pa_universe_ids_main,
  extra_excl_ids = state$pa_extra_excl_main
) {
  ref_year <- max(year, 2008)
  ref_date <- state$survey_reference_date(ref_year)
  if (fixed) {
    pre <- state$pa_states_fixed |> dplyr::filter(WDPAID %in% state$pa_pre_ids)
    univ <- state$pa_states_fixed |> dplyr::filter(WDPAID %in% universe_ids)
    excl <- state$pa_states_fixed |> dplyr::filter(WDPAID %in% extra_excl_ids)
  } else {
    net <- tc_get_pa_network(state$pa_states_analysis, ref_year)
    pre <- net |> dplyr::filter(WDPAID %in% state$pa_pre_ids)
    univ <- tc_pa_effective_states(universe_ids, ref_date, state = state)
    # Catchments exclus (Rivière Nosivolo ; AP sans date individuelle
    # résolue) : limite en vigueur à la date de référence, repli sur le
    # premier état connu si l'AP est encore future à cette date.
    excl <- net |> dplyr::filter(WDPAID %in% extra_excl_ids)
    futur <- setdiff(extra_excl_ids, unique(excl$WDPAID))
    if (length(futur) > 0) {
      excl <- bind_rows(
        excl,
        state$pa_states_analysis |>
          dplyr::filter(WDPAID %in% futur) |>
          dplyr::group_by(WDPAID) |>
          dplyr::slice_min(valid_from, n = 1, with_ties = FALSE) |>
          dplyr::ungroup()
      )
    }
  }
  univ <- univ |>
    dplyr::left_join(
      first_tbl |> dplyr::select(WDPAID, treatment_date),
      by = "WDPAID"
    ) |>
    dplyr::select(
      WDPAID,
      STATUS,
      STATUS_YR,
      IUCN_CAT,
      valid_from,
      valid_to,
      treatment_date,
      geometry
    )
  list(
    pre = pre,
    univ = univ,
    excl = excl,
    univ_active = univ |> dplyr::filter(treatment_date <= ref_date),
    univ_future = univ |> dplyr::filter(treatment_date > ref_date)
  )
}

# Zone tampon autour d'un ensemble d'AP (reprojection Laborde pour les
# calculs de distance, union, retour en WGS 84).
tc_buffer_zone <- function(pa, buffer_dist) {
  if (nrow(pa) == 0) {
    return(sf::st_as_sf(sf::st_sfc(sf::st_polygon(), crs = 4326)))
  }
  pa |>
    sf::st_transform(29702) |>
    sf::st_buffer(dist = buffer_dist) |>
    sf::st_make_valid() |>
    sf::st_union() |>
    sf::st_as_sf() |>
    sf::st_make_valid() |>
    sf::st_transform(4326)
}

tc_pa_buffered <- function(pa, buffer_dist) {
  pa |>
    dplyr::select(WDPAID, STATUS_YR, IUCN_CAT, treatment_date, geometry) |>
    dplyr::mutate(pa_geom = geometry) |>
    sf::st_transform(29702) |>
    dplyr::mutate(geometry = sf::st_buffer(geometry, buffer_dist)) |>
    sf::st_transform(4326)
}

# Classification d'une vague — verbatim de 01 (seul buffer_dist varie).
tc_classify_clusters <- function(
  cluster_gps,
  year,
  buffer_dist = 10000,
  fixed = FALSE,
  state = tc_state,
  first_tbl = state$pa_first_main,
  universe_ids = state$pa_universe_ids_main,
  extra_excl_ids = state$pa_extra_excl_main
) {
  lay <- tc_pa_layers(
    year,
    fixed,
    state = state,
    first_tbl = first_tbl,
    universe_ids = universe_ids,
    extra_excl_ids = extra_excl_ids
  )
  ref_wave <- state$survey_reference_date(year)

  buf_pre <- tc_buffer_zone(lay$pre, buffer_dist)
  buf_univ <- tc_buffer_zone(lay$univ, buffer_dist)
  buf_excl <- tc_buffer_zone(lay$excl, buffer_dist)

  in_pre <- sf::st_within(cluster_gps, buf_pre, sparse = FALSE)[, 1]
  in_univ <- sf::st_within(cluster_gps, buf_univ, sparse = FALSE)[, 1]
  in_excl <- sf::st_within(cluster_gps, buf_excl, sparse = FALSE)[, 1]

  base <- cluster_gps |>
    dplyr::mutate(
      GROUP = dplyr::case_when(
        URBAN_RURA == "U" ~ "Excluded",
        in_pre ~ "Excluded",
        in_excl ~ "Excluded",
        URBAN_RURA == "R" & in_univ ~ "Treatment",
        TRUE ~ "Control"
      )
    )

  treated_pts <- base |> dplyr::filter(GROUP == "Treatment")
  if (nrow(treated_pts) == 0) {
    return(
      base |>
        dplyr::mutate(
          WDPAID = NA_integer_,
          STATUS_YR = NA_integer_,
          IUCN_CAT = NA_character_,
          treatment_date = as.Date(NA),
          dist_km = NA_real_,
          treated_now = NA_integer_
        )
    )
  }

  cand_pa <- tc_pa_buffered(lay$univ, buffer_dist)
  cand <- sf::st_join(
    treated_pts,
    cand_pa,
    join = sf::st_within,
    left = FALSE
  ) |>
    dplyr::mutate(
      dist_km = as.numeric(
        sf::st_distance(geometry, pa_geom, by_element = TRUE)
      ) /
        1000
    )

  best <- cand |>
    sf::st_drop_geometry() |>
    dplyr::group_by(DHSYEAR, DHSCLUST) |>
    dplyr::slice_min(treatment_date, with_ties = TRUE) |>
    dplyr::slice_min(dist_km, with_ties = FALSE) |>
    dplyr::ungroup() |>
    dplyr::select(
      DHSYEAR,
      DHSCLUST,
      WDPAID,
      STATUS_YR,
      IUCN_CAT,
      treatment_date,
      dist_km
    )

  base |>
    dplyr::left_join(best, by = c("DHSYEAR", "DHSCLUST")) |>
    dplyr::mutate(
      treated_now = as.integer(
        !is.na(treatment_date) & ref_wave >= treatment_date
      )
    )
}

# Invariants T1–T10 (verbatim de 01), paramétrés par le rayon du buffer.
tc_classification_invariants <- function(
  class_df,
  buffer_dist = 10000,
  state = tc_state,
  first_tbl = state$pa_first_main,
  universe_ids = state$pa_universe_ids_main,
  extra_excl_ids = state$pa_extra_excl_main
) {
  # Ne tester que les vagues présentes dans la classification
  # (les armes 5 km et 15 km passent désormais les sept vagues).
  purrr::map_dfr(
    intersect(state$survey_years, unique(class_df$DHSYEAR)),
    function(y) {
      d_y <- class_df |> dplyr::filter(DHSYEAR == y)
      d_attr <- d_y |> sf::st_drop_geometry()
      lay <- tc_pa_layers(
        y,
        state = state,
        first_tbl = first_tbl,
        universe_ids = universe_ids,
        extra_excl_ids = extra_excl_ids
      )
      ref_wave <- state$survey_reference_date(y)
      rural <- d_attr$URBAN_RURA == "R"
      urban <- d_attr$URBAN_RURA == "U"

      buf_pre <- tc_buffer_zone(lay$pre, buffer_dist)
      buf_univ <- tc_buffer_zone(lay$univ, buffer_dist)
      buf_excl <- tc_buffer_zone(lay$excl, buffer_dist)
      in_pre <- sf::st_within(d_y, buf_pre, sparse = FALSE)[, 1]
      in_univ <- sf::st_within(d_y, buf_univ, sparse = FALSE)[, 1]
      in_excl <- sf::st_within(d_y, buf_excl, sparse = FALSE)[, 1]

      late_ids <- first_tbl |>
        dplyr::filter(
          WDPAID %in% universe_ids,
          treatment_date > ref_wave,
          treatment_date <= as.Date(sprintf("%d-12-31", y))
        ) |>
        dplyr::pull(WDPAID)
      in_late <- if (length(late_ids)) {
        sf::st_within(
          d_y,
          tc_buffer_zone(
            lay$univ |> dplyr::filter(WDPAID %in% late_ids),
            buffer_dist
          ),
          sparse = FALSE
        )[, 1]
      } else {
        rep(FALSE, nrow(d_y))
      }

      tibble::tibble(
        DHSYEAR = y,
        n_clusters = nrow(d_attr),
        t1_treated_proposed = sum(
          d_attr$GROUP == "Treatment" &
            d_attr$WDPAID %in% state$prop_ids
        ),
        t2_treated_missing_info = sum(
          d_attr$GROUP == "Treatment" &
            (is.na(d_attr$WDPAID) | is.na(d_attr$treatment_date))
        ),
        t3_control_with_treat_date = sum(
          d_attr$GROUP == "Control" &
            !is.na(d_attr$treatment_date)
        ),
        t4_urban_not_excluded = sum(urban & d_attr$GROUP != "Excluded"),
        t5_pre_pa_not_excluded = sum(in_pre & d_attr$GROUP != "Excluded"),
        t5b_excluded_pa_not_excluded = sum(
          in_excl &
            d_attr$GROUP != "Excluded"
        ),
        t6_pre_activation = sum(
          d_attr$GROUP == "Treatment" &
            d_attr$treatment_date > ref_wave &
            d_attr$treated_now != 0
        ),
        t7_post_activation = sum(
          d_attr$GROUP == "Treatment" &
            d_attr$treatment_date <= ref_wave &
            d_attr$treated_now != 1
        ),
        t8_sameyear_lost = sum(
          rural & in_late & !in_pre & !in_excl & d_attr$GROUP != "Treatment"
        ),
        t10_treated_in_excluded_pa = sum(
          d_attr$GROUP == "Treatment" &
            d_attr$WDPAID %in% extra_excl_ids
        )
      )
    }
  )
}

# Classification complète d'une variante de buffer : une couche par
# vague, invariants T1–T10 vérifiés (T9 : l'univers du placebo 1997 est
# identique à celui de 2008).
tc_classify_buffer <- function(
  buffer_dist,
  gps_list,
  waves = names(gps_list),
  spec = "main",
  state = tc_state,
  check = TRUE
) {
  if (is.null(state)) {
    stop("tc_prepare() doit être appelé d'abord.")
  }
  spec <- match.arg(spec, c("main", "blanket", "permanent"))
  first_tbl <- switch(
    spec,
    main = state$pa_first_main,
    blanket = state$pa_first_blanket,
    permanent = state$pa_first_permanent
  )
  universe_ids <- switch(
    spec,
    main = state$pa_universe_ids_main,
    blanket = state$pa_universe_ids_blanket,
    permanent = state$pa_universe_ids_permanent
  )
  extra_excl_ids <- switch(
    spec,
    main = state$pa_extra_excl_main,
    blanket = state$pa_extra_excl_blanket,
    permanent = state$pa_extra_excl_permanent
  )

  waves <- as.integer(waves)
  class_df <- dplyr::bind_rows(lapply(waves, function(y) {
    gps_y <- gps_list[[as.character(y)]]
    if (is.null(gps_y)) {
      stop(sprintf("GPS de la vague %s manquant.", y))
    }
    tc_classify_clusters(
      gps_y,
      y,
      buffer_dist = buffer_dist,
      state = state,
      first_tbl = first_tbl,
      universe_ids = universe_ids,
      extra_excl_ids = extra_excl_ids
    )
  }))

  if (check) {
    tests <- tc_classification_invariants(
      class_df,
      buffer_dist = buffer_dist,
      state = state,
      first_tbl = first_tbl,
      universe_ids = universe_ids,
      extra_excl_ids = extra_excl_ids
    )
    stopifnot(
      "T1–T10 : la classification viole les invariants de traitement" = all(unlist(
        tests |> dplyr::select(dplyr::matches("^t[0-9]+_"))
      )) ==
        0
    )
    lay97 <- tc_pa_layers(
      1997,
      state = state,
      first_tbl = first_tbl,
      universe_ids = universe_ids,
      extra_excl_ids = extra_excl_ids
    )
    lay08 <- tc_pa_layers(
      2008,
      state = state,
      first_tbl = first_tbl,
      universe_ids = universe_ids,
      extra_excl_ids = extra_excl_ids
    )
    stopifnot(
      "T9 : l'univers de traitement 1997 (placebo) diffère de celui de 2008" = setequal(
        lay97$univ$WDPAID,
        lay08$univ$WDPAID
      ) &&
        setequal(lay97$univ$treatment_date, lay08$univ$treatment_date)
    )
    cat(sprintf(
      "tc_classify_buffer(%d m, %s) : invariants T1–T10 vérifiés pour %d vagues\n",
      buffer_dist,
      spec,
      length(waves)
    ))
  }
  class_df
}
