# Assignment B1 entry dependency (jde revision): regenerate the missing 2018
# treatment classification at 15 km and the corresponding 15 km household
# consolidation. Run from project root:
#   Rscript --vanilla utils/jde_regenerate_15km_2018.R [classification|consolidation|all]
# The classification uses the shared robustness module
# (utils/treatment_classification_robustness.R) with the same geography, legal
# chronology and wave-timing conventions as the other waves; the only change
# versus the previous 15 km run is adding the previously omitted
# "2018" = gps_2018 entry to the gps_list. Before overwriting the production
# CSV, the six previously available waves are asserted unchanged. No matching,
# estimation or paper writes.
Sys.setenv(OMP_NUM_THREADS = 2, OPENBLAS_NUM_THREADS = 2, MKL_NUM_THREADS = 2)
options(warn = 1)
suppressPackageStartupMessages({
  library(tidyverse)
  library(sf)
  library(haven)
})
source("utils/jde_upstream_checks.R")

stage <- if (length(commandArgs(TRUE))) commandArgs(TRUE)[[1]] else "all"
stopifnot(stage %in% c("classification", "consolidation", "all"))

# ---- GPS objects: recipe verbatim from the setup chunk of
# 10-sensitivity-checks.qmd (check_coordinates ignores its country polygon
# argument there as well).
gps_1997_initial <- st_read(
  "data/raw/dhs/DHS_1997/MDGE32FL/MDGE32FL.shp",
  quiet = TRUE
)
gps_2008_initial <- st_read(
  "data/raw/dhs/DHS_2008/MDGE53FL/MDGE53FL.shp",
  quiet = TRUE
)
gps_2011_initial <- st_read(
  "data/raw/dhs/DHS_2011/MDGE61FL/MDGE61FL.shp",
  quiet = TRUE
)
gps_2013_initial <- st_read(
  "data/raw/dhs/DHS_2013/MDGE6AFL/MDGE6AFL.shp",
  quiet = TRUE
)
gps_2016_initial <- st_read(
  "data/raw/dhs/DHS_2016/MDGE71FL/MDGE71FL.shp",
  quiet = TRUE
)
gps_2021_initial <- st_read(
  "data/raw/dhs/DHS_2021/MDGE81FL/MDGE81FL.shp",
  quiet = TRUE
)
gps_2018_initial <- st_read(
  "data/raw/mics/2018/GPS Datasets/MadagascarMICS2018GPS.shp",
  quiet = TRUE
) %>%
  select(
    DHSYEAR = SVYYEARS,
    DHSCLUST = HH1,
    URBAN_RURA = HH6,
    LATNUM = LATITUDE,
    LONGNUM = LONGITUDE
  ) %>%
  mutate(
    URBAN_RURA = case_when(
      URBAN_RURA == "Urban" ~ "U",
      URBAN_RURA == "Rural" ~ "R",
      .default = NA_character_
    )
  )

check_coordinates <- function(dhs_gps, country_polygon, negate = FALSE) {
  dhs_gps %>% filter(LONGNUM != 0 | LATNUM != 0)
}

gps_1997 <- check_coordinates(gps_1997_initial, NULL)
gps_2008 <- check_coordinates(gps_2008_initial, NULL)
gps_2011 <- check_coordinates(gps_2011_initial, NULL)
gps_2013 <- check_coordinates(gps_2013_initial, NULL)
gps_2016 <- check_coordinates(gps_2016_initial, NULL)
gps_2018 <- check_coordinates(gps_2018_initial, NULL)
gps_2021 <- check_coordinates(gps_2021_initial, NULL)

if (stage %in% c("classification", "all")) {
  source("utils/treatment_classification_robustness.R")
  tc_prepare()

  gps_all_class_15km <- tc_classify_buffer(
    buffer_dist = 15000,
    gps_list = list(
      "1997" = gps_1997,
      "2008" = gps_2008,
      "2011" = gps_2011,
      "2013" = gps_2013,
      "2016" = gps_2016,
      "2018" = gps_2018,
      "2021" = gps_2021
    )
  )

  all_class_15km <- gps_all_class_15km %>%
    st_drop_geometry() %>%
    select(
      DHSYEAR,
      DHSCLUST,
      GROUP,
      WDPAID,
      STATUS_YR,
      IUCN_CAT,
      treatment_date,
      dist_km,
      treated_now
    )

  out_path <- "data/derived/cluster_treatment_classification_staggered_15km.csv"
  tmp <- tempfile(fileext = ".csv")
  write_csv(all_class_15km, tmp)

  # Previously available waves must be byte-for-byte equivalent at the parsed
  # CSV level before the production file is replaced.
  old <- read.csv(out_path)
  new <- read.csv(tmp)
  shared <- intersect(unique(old$DHSYEAR), unique(new$DHSYEAR))
  stopifnot(length(shared) == 6L, !2018 %in% shared)
  o <- old[old$DHSYEAR %in% shared, ]
  n <- new[new$DHSYEAR %in% shared, ]
  o <- o[order(o$DHSYEAR, o$DHSCLUST), ]
  n <- n[order(n$DHSYEAR, n$DHSCLUST), ]
  stopifnot(identical(names(o), names(n)), nrow(o) == nrow(n))
  for (v in names(o)) {
    stopifnot(isTRUE(all.equal(o[[v]], n[[v]], check.attributes = FALSE)))
  }
  file.copy(tmp, out_path, overwrite = TRUE)
  unlink(tmp)
  cat(sprintf(
    "classification: wrote %s with %d rows; waves %s; 2018 rows %d (T1-T10 invariants passed)\n",
    out_path,
    nrow(new),
    paste(sort(unique(new$DHSYEAR)), collapse = ","),
    sum(new$DHSYEAR == 2018)
  ))
  print(table(new$GROUP[new$DHSYEAR == 2018]))
}

if (stage %in% c("consolidation", "all")) {
  # build_year is extracted verbatim from its chapter 04 definition chunk
  # (primary-arm builds in the same chunk are not rerun). The chunk-local
  # constants vars_to_nest and vintage_override precede the function and are
  # part of its definition context.
  lines <- readLines("04-variable-consolidation.qmd", warn = FALSE)
  i0 <- grep("^vars_to_nest <- c\\(", lines)
  stopifnot(length(i0) == 1L)
  iy <- grep("^build_year <- function", lines)
  stopifnot(length(iy) == 1L, iy > i0)
  p <- grep("^}$", lines[(iy + 1):length(lines)])[[1]]
  code <- paste(lines[i0:(iy + p)], collapse = "\n")
  stopifnot(!grepl("# Application", code, fixed = TRUE))
  env04 <- new.env(parent = globalenv())
  eval(parse(text = code), env04)
  stopifnot(is.function(env04$build_year))

  md5_before <- vapply(
    Sys.glob("data/derived/hr_*_final_15km.rds"),
    tools::md5sum,
    character(1)
  )

  source("utils/jde_consolidate_radii.R")
  status <- consolidate_radius_inputs(
    env04$build_year,
    allow_incomplete = FALSE,
    radii = "15"
  )
  stopifnot(all(status$available))

  md5_after <- vapply(
    names(md5_before),
    tools::md5sum,
    character(1)
  )
  unchanged <- md5_before == md5_after
  cat(sprintf(
    "consolidation: %d/%d pre-existing 15 km wave files byte-identical after rerun\n",
    sum(unchanged),
    length(unchanged)
  ))
  if (!all(unchanged)) {
    cat(
      "byte-differs (field-level equality is checked by the validator):",
      paste(names(unchanged)[!unchanged], collapse = ", "),
      "\n"
    )
  }
  cat("radius status:\n")
  print(status)
}
