

# ============================================================
# Dataset for balance assessment
# ============================================================
#
# Pre-match everyone receives weight = 1.
# This allows the same weighted SMD functions to be used
# before and after matching.

chars_cols <- colnames(chars)
chars_cols <- chars_cols[chars_cols != "switch_drug"]

x <- long_data |>
  select(
    "y",
    "person_id",
    "age",
    "sex",
    all_of(selectedLassoFeatures_original),
    any_of(chars_cols)
  ) |>
  mutate(
    cohort_name = if_else(
      .data$y == 1,
      "methotrexate",
      "sulfasalazine"
    ),
    weights = 1
  )


# ============================================================
# Classify variables for balance assessment
# ============================================================
#
# weights is used to calculate weighted SMDs, but is not
# itself a covariate whose balance should be assessed.

col_classes <- sapply(
  x |>
    dplyr::select(
      -dplyr::any_of(
        c(
          "person_id",
          "y",
          "cohort_name",
          "weights"
        )
      )
    ),
  function(col) {
    if (is.logical(col)) {
      "binary"

    } else if (is.numeric(col)) {
      if (
        length(unique(stats::na.omit(col))) <= 2 &&
        all(stats::na.omit(col) %in% c(0, 1))
      ) {
        "binary"
      } else {
        "numeric"
      }

    } else if (is.factor(col) || is.character(col)) {
      "categorical"

    } else {
      "other"
    }
  }
)

binary <- names(col_classes[col_classes == "binary"])
categorical <- names(col_classes[col_classes == "categorical"])
numeric <- names(col_classes[col_classes == "numeric"])



notAdjusted <- smdBinary(x, variables = binary) |>
      bind_rows(smdCategorical(x, variables = categorical)) |>
      bind_rows(smdNumeric(x, variables = numeric)) |>
      mutate(type = "crude")



# ============================================================
# Matched population for balance assessment
# ============================================================
#
# Remove the pre-match weight of 1 and replace it with the
# MatchIt weight generated during variable-ratio matching.

x_matched <- x |>
  select(-weights) |>
  inner_join(
    matched_data |>
      select(
        person_id,
        weights
      ),
    by = "person_id"
  )


adjusted <- smdBinary(
  x_matched,
  binary
) |>
  bind_rows(
    smdCategorical(
      x_matched,
      categorical
    )
  ) |>
  bind_rows(
    smdNumeric(
      x_matched,
      numeric
    )
  ) |>
  mutate(
    type = "matched"
  )


# ============================================================
# Summarise weighted post-match balance
# ============================================================

balance_summary_weighted <- adjusted |>
  dplyr::summarise(
    n_balance_terms = dplyr::n(),
    n_asmd_below_0_1 =
      sum(asmd < 0.1, na.rm = TRUE),
    n_asmd_ge_0_1 =
      sum(asmd >= 0.1, na.rm = TRUE),
    max_asmd =
      max(asmd, na.rm = TRUE)
  )


weighted_balance_top <- adjusted |>
  dplyr::arrange(
    dplyr::desc(asmd)
  ) |>
  dplyr::select(
    variable_name,
    variable_level,
    smd,
    asmd
  ) |>
  dplyr::slice_head(n = 15)


weighted_pso_country_balance <- adjusted |>
  dplyr::filter(
    grepl(
      "psoria|country",
      variable_name,
      ignore.case = TRUE
    )
  ) |>
  dplyr::arrange(
    dplyr::desc(asmd)
  )


# ============================================================
# Identify residual imbalances after weighted matching
# ============================================================

residual_imbalance <- adjusted |>
  dplyr::filter(
    asmd >= 0.1
  ) |>
  dplyr::arrange(
    dplyr::desc(asmd)
  ) |>
  dplyr::left_join(
    covariatesNames |>
      dplyr::select(
        covariate,
        concept_name,
        window
      ),
    by = c(
      "variable_name" = "covariate"
    )
  ) |>
  dplyr::mutate(
    clinical_variable =
      dplyr::coalesce(
        concept_name,
        variable_name
      ),

    time_window =
      dplyr::coalesce(
        window,
        variable_level
      )
  ) |>
  dplyr::select(
    clinical_variable,
    time_window,
    smd,
    asmd
  )

residual_imbalance



results[["smd"]] <- notAdjusted |>
  union_all(adjusted) |>
  left_join(
    covariatesNames |>
      rename(variable_name = "covariate"),
    by = "variable_name"
  ) |>
  mutate(
    variable_name = coalesce(concept_name, variable_name),
    variable_level = coalesce(window, variable_level)
  ) |>
  select(!c("concept_name", "window")) |>
  mutate(
    reference = "sulfasalazine",
    comparator = "methotrexate",
    cdm_name = cdmName(cdm),
    result_type = "smd",
    package_name = pkg_name,
    package_version = pkg_version
    ) |>
  transformToSummarisedResult(
        group = c("reference", "comparator"),
        strata = "type",
        estimates = c("smd", "asmd"),
        settings = c("result_type", "package_name", "package_version")
      )

# ============================================================
# Save final weighted balance diagnostics
# ============================================================

balance_summary_final <- balance_summary_weighted

weighted_balance_top_final <- weighted_balance_top

weighted_pso_country_balance_final <-
  weighted_pso_country_balance

residual_imbalance_final <-
  residual_imbalance
