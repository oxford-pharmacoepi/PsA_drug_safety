cohortCharacterisation <- function(cohort, exitReason = FALSE, bloodTests = FALSE) {

  cohort <- cohort |> addCohortName()

  overlapCols <- setdiff(
    intersect(colnames(cohort), colnames(cdm$individuals_char)),
    c("subject_id", "cohort_name")
  )

  joined <- cohort |>
    left_join(
      cdm$individuals_char |> select(-any_of(overlapCols)),
      by = c("subject_id", "cohort_name")
    )

  variables <- colnames(joined)
  variables <- variables[!variables %in% c("subject_id", "cohort_definition_id", "cohort_start_date", "cohort_end_date", "cohort_name", "exit_reason"[!exitReason])]
  comorbs <- variables[grepl("minf_to_0", variables)]
  estimates <- rep(list(c("count", "percentage")), length(comorbs))
  names(estimates) <- comorbs

  # Blood test monitoring is only included when requested
  bloodTestCounts <- list()
  if (bloodTests) {
    bloodTestCounts <- list(
      "Blood test monitoring [0, 365]" = list(
        targetCohortTable = "blood_test_monitoring",
        window = c(0, 365)
      ),
    "Blood test monitoring [366, Inf]" = list(
      targetCohortTable = "blood_test_monitoring",
      window = c(366, Inf)
    )
    )
  }

  joined |>
    summariseCharacteristics(
      strata = list("year_group", "country", c("year_group", "country")),
      cohortIntersectFlag = list(
        "Route" = list(
          targetCohortTable = "csdmard_by_route",
          window = c(0, 0)
        )
      ),
      tableIntersectCount = list(
        "GP visits [-365, 0]" = list(
          tableName = "visit_occurrence",
          window = c(-365, 0)
        )
      ),
      cohortIntersectCount = bloodTestCounts,
      otherVariables = variables,
      estimates = estimates
    )
}

export_ps_density <- function(plot_data, bw = "nrd0", n = 256, kernel = "gaussian") {

  rng <- range(plot_data$propensity_score, na.rm = TRUE)  # common x-range

  dens_df <- lapply(split(plot_data, plot_data$y), function(df) {

    d <- stats::density(
      df$propensity_score,
      from = rng[1], to = rng[2],
      bw = bw, n = n, kernel = kernel, na.rm = TRUE
    )
    data.frame(
      cohort_name = as.character(df$cohort_name[1]),
      x = d$x,
      y = d$y
    )
  }) |> dplyr::bind_rows()

  return(dens_df)

}



# ============================================================
# Standardised mean difference: binary variables
# ============================================================
#
# Uses the weights column in x.
#
# Pre-match:
#   weights = 1 for everyone
#
# Post-match:
#   weights = MatchIt weights
# ============================================================

smdBinary <- function(x, variables) {

  x |>
    dplyr::select(
      cohort_name,
      weights,
      dplyr::all_of(variables)
    ) |>

    # Pivot ONLY the variables being assessed.
    # cohort_name and weights remain as identifier columns and
    # are therefore repeated correctly for every variable.
    tidyr::pivot_longer(
      cols = dplyr::all_of(variables),
      names_to = "name",
      values_to = "value"
    ) |>

    dplyr::group_by(
      cohort_name,
      name
    ) |>

    dplyr::summarise(
      proportion = stats::weighted.mean(
        value,
        w = weights,
        na.rm = TRUE
      ),
      .groups = "drop"
    ) |>

    dplyr::mutate(
      cohort_name = paste0(
        "percentage_",
        cohort_name
      )
    ) |>

    tidyr::pivot_wider(
      names_from = cohort_name,
      values_from = proportion
    ) |>

    dplyr::mutate(
      smd = dplyr::if_else(
        percentage_methotrexate ==
          percentage_sulfasalazine,
        0,
        (
          percentage_sulfasalazine -
          percentage_methotrexate

        ) /
          sqrt(
            (
              percentage_methotrexate *
                (1 - percentage_methotrexate) +
                percentage_sulfasalazine *
                (1 - percentage_sulfasalazine)
            ) / 2
          )
      ),

      asmd = abs(smd),

      variable_level = NA_character_
    ) |>

    dplyr::rename(
      variable_name = name
    ) |>

    dplyr::select(
      -dplyr::starts_with("percentage")
    )
}



# ============================================================
# Weighted variance helper
# ============================================================

weightedVar <- function(x, w) {

  keep <- !is.na(x) & !is.na(w)

  x <- x[keep]
  w <- w[keep]

  if (length(x) <= 1 || sum(w) == 0) {
    return(NA_real_)
  }

  weighted_mean <- stats::weighted.mean(
    x,
    w
  )

  sum(
    w * (x - weighted_mean)^2
  ) / sum(w)
}

# ============================================================
# Standardised mean difference: numeric variables
# ============================================================

smdNumeric <- function(x, variables) {

  x |>
    dplyr::select(
      cohort_name,
      weights,
      dplyr::all_of(variables)
    ) |>
    tidyr::pivot_longer(
      cols = dplyr::all_of(variables),
      names_to = "name",
      values_to = "value",
      values_transform = as.character
    ) |>
    dplyr::mutate(
      value = as.numeric(value)
    ) |>
    dplyr::group_by(
      cohort_name,
      name
    ) |>
    dplyr::summarise(
      mean = stats::weighted.mean(
        value,
        w = weights,
        na.rm = TRUE
      ),

      var = weightedVar(
        value,
        weights
      ),

      .groups = "drop"
    ) |>
    tidyr::pivot_longer(
      !c("cohort_name", "name"),
      names_to = "func"
    ) |>
    tidyr::pivot_wider(
      names_from = c(
        "func",
        "cohort_name"
      ),
      values_from = "value"
    ) |>
    dplyr::mutate(
      smd =
        (mean_sulfasalazine -
          mean_methotrexate

        ) /
        sqrt(
          var_methotrexate +
            var_sulfasalazine
        ),

      asmd = abs(smd),

      variable_level = NA_character_
    ) |>
    dplyr::rename(
      variable_name = name
    ) |>
    dplyr::select(
      -dplyr::starts_with("mean"),
      -dplyr::starts_with("var_")
    )
}


# ============================================================
# Standardised mean difference: categorical variables
# ============================================================

smdCategorical <- function(x, variables) {

  variables |>
    purrr::map(
      \(xv) {

        levels_x <- sort(
          unique(x[[xv]])
        )

        x |>
          dplyr::select(
            cohort_name,
            person_id,
            weights,
            name = dplyr::all_of(xv)
          ) |>
          dplyr::mutate(
            value = 1
          ) |>
          tidyr::pivot_wider(
            names_from = name,
            values_from = value,
            values_fill = 0
          ) |>
          smdBinary(
            variables = as.character(levels_x)
          ) |>
          dplyr::select(
            -variable_level
          ) |>
          dplyr::mutate(
            variable_level = variable_name,
            variable_name = xv
          )
      }
    ) |>
    dplyr::bind_rows()
}


