# =====================================================================
# pa_export_legal_table_s2.R — Build full machine-readable and compact
# legal chronology tables for all 53 inventoried post-2008 terrestrial
# protected areas (including Rivière Nosivolo, WDPAID 555697874).
#
# Outputs:
#   - output/descriptive/pa_legal_timeline_detailed.csv (full legal refs)
#   - output/descriptive/pa_legal_timeline.csv (compact display table)
# =====================================================================

suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
})

source("utils/pa_legal_dates.R")

# Reconstruct exact dynamic_wdpa_vect & 53-PA universe as in 01-treatment-assignment.qmd
sf_dynamic_wdpa <- st_read("data/PA_creation/dynamic_wdpa.gpkg", quiet = TRUE)
st_geometry(sf_dynamic_wdpa) <- "geometry"

dynamic_wdpa_vect <- sf_dynamic_wdpa |>
  filter(MARINE %in% 0:1) |>
  mutate(
    STATUS_YR_DYN = case_when(
      WDPAID == 555697871 ~ 2015L,
      STATUS == "Proposed" ~ 2026L,
      TRUE ~ as.integer(STATUS_YR)
    ),
    WDPAID = as.integer(WDPAID),
    DESIG = if_else(
      WDPAID %in% c(555547961L, 166880L) &
        DESIG == "Ramsar Site, Wetland of International Importance",
      "Paysage Harmonieux Protégé",
      DESIG
    )
  ) |>
  filter(DESIG != "Ramsar Site, Wetland of International Importance") |>
  filter(STATUS != "Inscribed") |>
  select(WDPAID, NAME, DESIG, MANG_AUTH, IUCN_CAT, STATUS, STATUS_YR_DYN,
         zone_type, state_id, valid_from, valid_to)

dynamic_wdpa_metadata <- read_csv("data/PA_creation/wdpa_data/dynamic_wdpa_metadata.csv",
                                  show_col_types = FALSE) |>
  mutate(WDPAID = as.integer(WDPAID))

prov <- read_csv("data/derived/pa_treatment_dates_provenance.csv", show_col_types = FALSE) |>
  mutate(WDPAID = as.integer(WDPAID))
stopifnot(nrow(prov) == 53L)

universe_ids <- prov$WDPAID
legal_texts <- readRDS("data/legal_texts.rds")

reg <- build_pa_legal_register(dynamic_wdpa_vect, universe_ids, legal_texts = legal_texts)

# Also lookup JO publication date from legal_texts (with link corrections applied)
lt_jo <- legal_texts |>
  left_join(
    PA_LEGAL_ACT_LINK_CORRECTIONS |>
      transmute(num_texte, wdpa_raw, wdpaid_corr = WDPAID),
    by = "num_texte"
  ) |>
  mutate(
    WDPAID = if_else(!is.na(wdpaid_corr) & as.integer(WDPAID) == wdpa_raw,
                     as.integer(wdpaid_corr), as.integer(WDPAID)),
    act_number = as.character(num_texte),
    date_jo = suppressWarnings(as.Date(date_jo))
  ) |>
  group_by(act_number) |>
  summarise(
    date_jo = pa_min_date(date_jo),
    .groups = "drop"
  )

fmt_act <- function(act_type, act_number, act_date) {
  if (is.na(act_date)) return(NA_character_)
  ty <- case_when(
    grepl("Arr", act_type, ignore.case = TRUE) ~ "Arrêté",
    grepl("Décr|Decr", act_type, ignore.case = TRUE) ~ "Décret",
    grepl("Conv|Délég|Deleg", act_type, ignore.case = TRUE) ~ "Delegation",
    is.na(act_type) ~ "Act",
    TRUE ~ as.character(act_type)
  )
  num_part <- if (!is.na(act_number) && nzchar(act_number)) paste0(" ", act_number) else ""
  paste0(ty, num_part, " (", format(act_date, "%Y-%m-%d"), ")")
}

# Summarize qualifying instruments per PA by category
per_pa_refs <- map_dfr(universe_ids, function(id) {
  r <- reg |> filter(WDPAID == id, qualifying) |> arrange(act_date)

  # 1. Site-specific temporary order
  r_temp <- r |> filter(event_class == "site_temp_arrete") |> arrange(act_date) |> slice(1)
  # 2. Management delegation
  r_mgmt <- r |> filter(event_class == "management_delegation") |> arrange(act_date) |> slice(1)
  # 3. Permanent decree (pre-2022 vs post-2021)
  r_perm_all <- r |> filter(event_class %in% c("definitive_decree", "definitive_decree_collective")) |> arrange(act_date)
  r_perm_pre22 <- r_perm_all |> filter(act_date <= as.Date("2021-12-31")) |> slice(1)
  r_perm_post21 <- r_perm_all |> filter(act_date > as.Date("2021-12-31")) |> slice(1)
  # 4. Earliest individual instrument (main onset)
  r_main <- r |> filter(act_date <= as.Date("2021-12-31")) |> arrange(act_date) |> slice(1)

  get_jo <- function(num) {
    if (is.na(num) || !nzchar(num)) return(as.Date(NA))
    v <- lt_jo$date_jo[lt_jo$act_number == num]
    if (length(v) == 1L) v else as.Date(NA)
  }

  tibble(
    WDPAID = id,
    temp_act_type = if (nrow(r_temp) == 1L) r_temp$act_type else NA_character_,
    temp_act_number = if (nrow(r_temp) == 1L) r_temp$act_number else NA_character_,
    temp_act_date = if (nrow(r_temp) == 1L) r_temp$act_date else as.Date(NA),
    temp_jo_date = if (nrow(r_temp) == 1L) get_jo(r_temp$act_number) else as.Date(NA),
    temp_ref = if (nrow(r_temp) == 1L) fmt_act(r_temp$act_type, r_temp$act_number, r_temp$act_date) else "None (no separate site order)",

    mgmt_act_type = if (nrow(r_mgmt) == 1L) r_mgmt$act_type else NA_character_,
    mgmt_act_number = if (nrow(r_mgmt) == 1L) r_mgmt$act_number else NA_character_,
    mgmt_act_date = if (nrow(r_mgmt) == 1L) r_mgmt$act_date else as.Date(NA),
    mgmt_ref = if (nrow(r_mgmt) == 1L) fmt_act(r_mgmt$act_type, r_mgmt$act_number, r_mgmt$act_date) else NA_character_,

    main_event_class = if (nrow(r_main) == 1L) r_main$event_class else NA_character_,
    main_act_type = if (nrow(r_main) == 1L) r_main$act_type else NA_character_,
    main_act_number = if (nrow(r_main) == 1L) r_main$act_number else NA_character_,
    main_act_date = if (nrow(r_main) == 1L) r_main$act_date else as.Date(NA),
    main_jo_date = if (nrow(r_main) == 1L) get_jo(r_main$act_number) else as.Date(NA),
    main_ref = if (nrow(r_main) == 1L) {
      fmt_act(
        if (r_main$event_class %in% c("definitive_decree", "definitive_decree_collective")) "Décret" else r_main$act_type,
        r_main$act_number, r_main$act_date
      )
    } else NA_character_,

    perm_act_number = if (nrow(r_perm_pre22) == 1L) r_perm_pre22$act_number else if (nrow(r_perm_post21) == 1L) r_perm_post21$act_number else NA_character_,
    perm_act_date = if (nrow(r_perm_pre22) == 1L) r_perm_pre22$act_date else as.Date(NA),
    perm_post2021_date = if (nrow(r_perm_pre22) == 0L && nrow(r_perm_post21) == 1L) r_perm_post21$act_date else as.Date(NA),
    perm_jo_date = if (nrow(r_perm_pre22) == 1L) get_jo(r_perm_pre22$act_number) else as.Date(NA),
    perm_ref = if (nrow(r_perm_pre22) == 1L) {
      fmt_act("Décret", r_perm_pre22$act_number, r_perm_pre22$act_date)
    } else if (nrow(r_perm_post21) == 1L) {
      paste0("Post-2021: ", fmt_act("Décret", r_perm_post21$act_number, r_perm_post21$act_date))
    } else {
      "None verified before 2022"
    },
    perm_certainty = if (nrow(r_perm_pre22) == 1L) r_perm_pre22$matching_certainty else NA_character_
  )
})

detailed <- prov |>
  left_join(dynamic_wdpa_metadata |> select(WDPAID, IUCN_current = IUCN_CAT), by = "WDPAID") |>
  left_join(per_pa_refs, by = "WDPAID") |>
  mutate(
    pa_name = str_squish(AP),
    analytical_status = if_else(WDPAID == 555697874L, "Excluded (linear river geometry)", "Analytical universe (52 PAs)"),
    collective_2008_proxy = if_else(Attribution_2008 == "oui (proxy)", "Yes (Arrêté 18633/2008)", "No"),
    # Verify exact match with provenance main_date
    main_date_matches_prov = (as.Date(`Date principale`) == main_act_date)
  ) |>
  arrange(main_act_date, pa_name)

stopifnot(
  "Mismatch between provenance Date principale and register main_act_date" =
    all(detailed$main_date_matches_prov, na.rm = TRUE) && !anyNA(detailed$main_date_matches_prov)
)

# Export detailed machine-readable CSV
detailed_out <- detailed |>
  select(
    WDPAID,
    protected_area = pa_name,
    iucn_category = IUCN_current,
    analytical_status,
    collective_2008_proxy,
    temp_act_type, temp_act_number, temp_act_date, temp_jo_date, temp_ref,
    mgmt_act_type, mgmt_act_number, mgmt_act_date, mgmt_ref,
    main_event_class, main_act_type, main_act_number, main_act_date, main_jo_date, main_ref,
    main_cohort = `Cohorte principale`,
    main_certainty = Certitude,
    perm_act_number, perm_act_date, perm_post2021_date, perm_jo_date, perm_ref,
    perm_cohort = `Cohorte permanente`,
    perm_status = `Statut permanent`,
    perm_certainty
  )

write_csv(detailed_out, "output/descriptive/pa_legal_timeline_detailed.csv")

# Update compact pa_legal_timeline.csv with WDPAID + exact distinct columns + official act references
compact_out <- detailed_out |>
  transmute(
    WDPAID,
    `Protected area` = protected_area,
    IUCN = iucn_category,
    `Site temporary order` = if_else(is.na(temp_act_date), "None", temp_ref),
    `First nominative act` = main_ref,
    `Permanent decree` = perm_ref,
    `Main cohort` = main_cohort,
    `Coll. 2008` = if_else(grepl("^Yes", collective_2008_proxy), "Yes", "No")
  )
write_csv(compact_out, "output/descriptive/pa_legal_timeline.csv")

cat("Wrote output/descriptive/pa_legal_timeline_detailed.csv and updated pa_legal_timeline.csv (53 PAs).\n")
print(compact_out, n = 20, width = 180)
cat("\nCheck missing act numbers in main_ref:", sum(is.na(detailed_out$main_act_number)), "\n")
if (sum(is.na(detailed_out$main_act_number)) > 0) {
  print(detailed_out |> filter(is.na(main_act_number)) |> select(WDPAID, protected_area, main_event_class, main_act_date, perm_ref))
}
