# Frozen C21 reporting families; C3 estimates read from its model-object export.
c4_multiple_testing <- function(x) {
  h2 <- readr::read_csv("output/main_results/h2_inequality_estimates.csv", show_col_types = FALSE)
  end <- h2 |>
    dplyr::filter(
      spec_id %in% c("C15", "C16", "C17"),
      grepl("2x2 DID \\(2008-2021\\)", analysis),
      term == "treat_post"
    )
  stopifnot(
    nrow(end) == 3,
    identical(sort(end$spec_id), c("C15", "C16", "C17"))
  )
  h3 <- x$results |> dplyr::filter(spec_id == "C18", row_type == "contrast")
  stopifnot(nrow(h3) == 1)
  cols <- c(
    "spec_id",
    "analysis",
    "term",
    "estimate",
    "std.error",
    "conf.low",
    "conf.high",
    "p.value",
    "outcome",
    "outcome_units",
    "n_obs",
    "n_clusters",
    "weight_scheme",
    "inference"
  )
  fam <- dplyr::bind_rows(
    end |> dplyr::select(dplyr::all_of(cols)),
    h3 |> dplyr::select(dplyr::all_of(cols))
  ) |>
    dplyr::mutate(
      family = ifelse(
        spec_id %in% c("C15", "C18"),
        "registered_secondary_2x2",
        "corrective_H2_2x2"
      ),
      test = dplyr::case_when(
        spec_id ==
          "C15" ~ "signed-z H2 2x2 DID (2008-2021) (relative position, not inequality)",
        spec_id == "C18" ~ "H3 2x2 DID (2008-2021) strict-minus-multiple-use contrast",
        spec_id == "C16" ~ "H2 2x2 DID (2008-2021) SD of rural wealth centiles",
        TRUE ~ "H2 2x2 DID (2008-2021) SD of pooled Index A"
      )
    ) |>
    dplyr::group_by(family) |>
    dplyr::mutate(family_size = dplyr::n(), p_BH = p.adjust(p.value, "BH")) |>
    dplyr::ungroup()
  stopifnot(
    all(fam$family_size == 2),
    all(
      abs(
        fam$p_BH[match(c("C16", "C17"), fam$spec_id)] -
          end$p_BH[match(c("C16", "C17"), end$spec_id)]
      ) <
        1e-12
    )
  )
  # Independent ordered BH calculation, including reverse cumulative minimum.
  for (ff in unique(fam$family)) {
    ii <- which(fam$family == ff)
    o <- order(fam$p.value[ii])
    q <- pmin(
      1,
      rev(cummin(rev(fam$p.value[ii][o] * length(ii) / seq_along(ii))))
    )
    stopifnot(max(abs(q - fam$p_BH[ii][o])) < 1e-15)
  }
  j <- which(x$results$spec_id == "C18" & x$results$row_type == "contrast")
  x$results$p_BH[j] <- fam$p_BH[fam$spec_id == "C18"]
  x$results$adjust_family[j] <- "registered_secondary_2x2"
  x$families <- fam
  readr::write_csv(fam, "output/main_results/mht_secondary_registered_families.csv")
  readr::write_csv(x$results, "output/main_results/h3_pa_type_estimates.csv")
  # Explicit inclusion/exclusion ledger: 2x2 DID families do not cover placebos,
  # category-specific H3, or any staggered/dynamic estimate.
  ledger <- dplyr::bind_rows(
    h2 |>
      dplyr::filter(
        term %in%
          c("treat_post", "treat_on::1") |
          grepl("^rel_year_2yr2::", term)
      ) |>
      dplyr::select(spec_id, analysis, term, p.value),
    x$results |>
      dplyr::filter(effect != "Adjustment coefficient") |>
      dplyr::select(spec_id, analysis, term, p.value),
    x$dynamic |>
      dplyr::filter(is.finite(p.value)) |>
      dplyr::transmute(
        spec_id,
        analysis,
        term = paste(category, rel_year_2yr),
        p.value
      )
  ) |>
    dplyr::left_join(
      fam |> dplyr::select(spec_id, analysis, term, family, p_BH),
      by = c("spec_id", "analysis", "term")
    ) |>
    dplyr::mutate(
      in_2x2_family = !is.na(family),
      family = ifelse(
        is.na(family),
        "excluded: diagnostic/supplementary/exploratory",
        family
      )
    )
  stopifnot(sum(ledger$in_2x2_family) == 4)
  readr::write_csv(ledger, "output/main_results/mht_secondary_test_membership.csv")
  # Preserve only the already existing 11-test exploratory H2 family, separately.
  exploratory <- h2 |>
    dplyr::filter(
      spec_id == "C15",
      term == "treat_on::1" | grepl("^rel_year_2yr2::", term)
    ) |>
    dplyr::mutate(
      family = "exploratory_H2_static_plus_dynamic_11_tests",
      p_BH_exploratory = p.adjust(p.value, "BH")
    )
  stopifnot(nrow(exploratory) == 11)
  readr::write_csv(exploratory, "output/main_results/mht_exploratory_h2_fdr.csv")
  saveRDS(
    gt::gt(
      fam |>
        dplyr::select(
          family,
          spec_id,
          test,
          estimate,
          std.error,
          conf.low,
          conf.high,
          p.value,
          p_BH
        )
    ),
    "paper/tables/secondary_2x2_BH_C4.rds"
  )
  x$checks <- dplyr::bind_rows(
    x$checks,
    c4_check(
      TRUE,
      "exact registered 2x2 DID family C15 and C18 contrast only"
    ),
    c4_check(TRUE, "corrective 2x2 DID family C16 C17 unchanged from C3"),
    c4_check(TRUE, "BH independently reproduced; excluded tests never mixed")
  )
  readr::write_csv(x$checks, "output/diagnostics/h3_validation_summary.csv")
  x
}
