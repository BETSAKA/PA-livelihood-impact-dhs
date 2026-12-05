# Run Assignment C5b-2 — Step 4: Multiple hypothesis testing adjustments (C35)
# Applies dated 2026-12-05 MHT decision across the 7 nonregistered exploratory
# migration/demographic outcomes (C26-C32), completely separate from registered
# H2/H3 families (C21, verified untouched) and H1 stayer sensitivities (C33-C34).
suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
})

source("utils/jde_migration_estimation.R")

ind_res <- readr::read_csv("output/c5b_2_individual_results.csv", show_col_types = FALSE)
hh_res  <- readr::read_csv("output/c5b_2_household_results.csv", show_col_types = FALSE)
h1_res  <- readr::read_csv("output/c5b_2_h1_stayer_sensitivity.csv", show_col_types = FALSE)

mht <- compute_c5b2_mht(ind_res, hh_res, h1_res)

readr::write_csv(mht$families, "output/c5b_2_mht_families.csv")
readr::write_csv(mht$membership, "output/c5b_2_mht_membership.csv")

# Verify registered H2/H3 MHT export from C4 is strictly untouched
if (file.exists("output/secondary_endpoint_families_C4.csv")) {
  c4_fam <- readr::read_csv("output/secondary_endpoint_families_C4.csv", show_col_types = FALSE)
  stopifnot(
    nrow(c4_fam) == 4L,
    identical(sort(c4_fam$spec_id), c("C15", "C16", "C17", "C18"))
  )
}

cat("=== C5b-2 MULTIPLE HYPOTHESIS TESTING FAMILIES (C26-C32) ===\n")
print(
  mht$families |>
    select(mht_family, mht_method, family_size, spec_id, outcome, estimate, std.error, p.value, p_adjusted) |>
    arrange(mht_family, spec_id),
  n = 25, width = 200
)
cat("\nFamily membership summary:\n")
print(mht$membership |> count(mht_family, mht_method, family_size, in_registered_H2_H3_family))
