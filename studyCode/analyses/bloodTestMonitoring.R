# ============================================================
# Blood-test monitoring analysis
# CPRD GOLD: MTX versus SSZ
#
# Follow-up: 2 years
# Periods: Overall, days 1-365, day 366 onwards
#
# Monitoring categories:
#   FBC-related measurement dates
#   LFT-related measurement dates
#
# Includes participants with zero recorded tests
# ============================================================

omopgenerics::logMessage("Blood-test monitoring analysis")

# ------------------------------------------------------------
# 1. Import blood-test codelists
# ------------------------------------------------------------

blood_test_codelists <- importCodelist(
  type = "csv",
  path = here::here(
    "codelist", "Outcome", "Blood_tests"
  )
)

fbc_names <- c(
  "Haemoglobin_v1",
  "White_blood_cell_count_v1",
  "Leucocyte_v1",
  "Platelet_v1",
  "Neutrophil_v1",
  "Lymphocyte_v1",
  "Eosinophil_v1"
)

lft_names <- c(
  "ALT_v1",
  "AST_v1"
)

stopifnot(
  all(c(fbc_names, lft_names) %in%
        names(blood_test_codelists))
)

fbc_concepts <- unique(as.integer(
  unlist(blood_test_codelists[fbc_names],
         use.names = FALSE)
))

lft_concepts <- unique(as.integer(
  unlist(blood_test_codelists[lft_names],
         use.names = FALSE)
))

stopifnot(length(intersect(
  fbc_concepts, lft_concepts
)) == 0)


# ------------------------------------------------------------
# 2. Create concept lookup
# ------------------------------------------------------------

blood_concept_lookup <- tibble::tibble(
  measurement_concept_id = c(
    fbc_concepts,
    lft_concepts
  ),
  test_category = c(
    rep("FBC", length(fbc_concepts)),
    rep("LFT", length(lft_concepts))
  )
)

blood_concept_lookup_sql <- dplyr::copy_to(
  dest = CDMConnector::cdmCon(cdm),
  df = blood_concept_lookup,
  name = paste0(
    "blood_concept_lookup_",
    as.integer(Sys.time())
  ),
  temporary = TRUE
)


# ============================================================
# Blood-test monitoring function
# ============================================================

analyseBloodTestMonitoring <- function(
    cdm,
    cohort,
    follow_up,
    blood_concept_lookup_sql
) {

  # 1. Define matched monitoring population
  monitoring_population <- cohort |>
    dplyr::select(
      subject_id,
      cohort_start_date,
      cohort_end_date,
      cohort_name,
      cluster_id,
      weights
    )

  # 2. Identify relevant measurement records
  monitoring_tests <- cdm$measurement |>
    dplyr::inner_join(
      blood_concept_lookup_sql,
      by = "measurement_concept_id"
    ) |>
    dplyr::inner_join(
      monitoring_population,
      by = c("person_id" = "subject_id")
    ) |>
    dplyr::filter(
      measurement_date > cohort_start_date,
      measurement_date <= cohort_end_date
    ) |>
    dplyr::mutate(
      days_since_index = as.integer(
        dbplyr::sql(
          "DATEDIFF(day, cohort_start_date, measurement_date)"
        )
      )
    ) |>
    dplyr::select(
      person_id,
      cohort_name,
      measurement_date,
      test_category,
      days_since_index
    )

  # ------------------------------------------------------------
  # Add combined Any FBC/LFT monitoring category
  # ------------------------------------------------------------

  monitoring_tests_any <- monitoring_tests |>
    dplyr::mutate(
      test_category = "Any FBC/LFT"
    ) |>
    dplyr::distinct(
      person_id,
      cohort_name,
      measurement_date,
      test_category,
      days_since_index
    )

  # Combine individual categories with overall monitoring
  monitoring_tests <- dplyr::union_all(
    monitoring_tests,
    monitoring_tests_any
  )



  # 3. Count distinct testing dates by period
  monitoring_counts <- monitoring_tests |>
    dplyr::mutate(
      follow_up_period = dplyr::if_else(
        days_since_index <= 365,
        "1-365 days",
        "366 days to end of follow-up"
      )
    ) |>
    dplyr::group_by(
      person_id,
      cohort_name,
      test_category,
      follow_up_period
    ) |>
    dplyr::summarise(
      n_test_dates = dplyr::n_distinct(measurement_date),
      .groups = "drop"
    )

  # 4. Overall testing dates
  monitoring_overall <- monitoring_tests |>
    dplyr::group_by(
      person_id,
      cohort_name,
      test_category
    ) |>
    dplyr::summarise(
      n_test_dates = dplyr::n_distinct(measurement_date),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      follow_up_period = "overall"
    )

  columns_needed <- c(
    "person_id",
    "cohort_name",
    "test_category",
    "follow_up_period",
    "n_test_dates"
  )

  monitoring_counts_all <- dplyr::union_all(
    monitoring_overall |>
      dplyr::select(dplyr::all_of(columns_needed)),
    monitoring_counts |>
      dplyr::select(dplyr::all_of(columns_needed))
  )

  # 5. Define denominator populations
  matched_local <- monitoring_population |>
    dplyr::select(
      subject_id,
      cohort_name,
      cohort_start_date,
      cohort_end_date
    ) |>
    dplyr::collect() |>
    dplyr::mutate(
      follow_up_days = as.numeric(
        cohort_end_date - cohort_start_date
      )
    ) |>
    dplyr::filter(follow_up_days > 0)

  denom_overall <- matched_local |>
    dplyr::mutate(
      follow_up_period = "overall"
    )

  denom_early <- matched_local |>
    dplyr::mutate(
      follow_up_period = "1-365 days"
    )

  denom_late <- matched_local |>
    dplyr::filter(follow_up_days > 365) |>
    dplyr::mutate(
      follow_up_period = "366 days to end of follow-up"
    )

  monitoring_denominators <- dplyr::bind_rows(
    denom_overall,
    denom_early,
    denom_late
  )

  # 6. Collect patient-level counts and include zero-test patients
  monitoring_counts_local <- monitoring_counts_all |>
    dplyr::collect() |>
    dplyr::rename(subject_id = person_id)

  monitoring_patient_level <- tidyr::crossing(
    monitoring_denominators,
    test_category = c(
      "FBC",
      "LFT",
      "Any FBC/LFT"
    )
  ) |>
    dplyr::left_join(
      monitoring_counts_local,
      by = c(
        "subject_id",
        "cohort_name",
        "follow_up_period",
        "test_category"
      )
    ) |>
    dplyr::mutate(
      n_test_dates = tidyr::replace_na(n_test_dates, 0),
      period_days = dplyr::case_when(
        follow_up_period == "overall" ~ follow_up_days,
        follow_up_period == "1-365 days" ~
          pmin(follow_up_days, 365),
        follow_up_period == "366 days to end of follow-up" ~
          pmax(follow_up_days - 365, 0)
      ),
      period_years = period_days / 365.25
    )

  # 7. Create descriptive summary
  monitoring_table <- monitoring_patient_level |>
    dplyr::group_by(
      cohort_name,
      follow_up_period,
      test_category
    ) |>
    dplyr::summarise(
      n_participants = dplyr::n(),
      n_tested = sum(n_test_dates > 0),
      percent_tested = 100 * n_tested / n_participants,
      median_tests = median(n_test_dates),
      q1_tests = as.numeric(quantile(n_test_dates, 0.25)),
      q3_tests = as.numeric(quantile(n_test_dates, 0.75)),
      total_test_dates = sum(n_test_dates),
      total_person_years = sum(period_years),
      testing_rate_per_py =
        total_test_dates / total_person_years,
      .groups = "drop"
    ) |>
    dplyr::mutate(
      follow_up = follow_up,
      .before = follow_up_period
    )

  # 8. Validate testing dates
  monitoring_validation <- monitoring_patient_level |>
    dplyr::group_by(
      subject_id,
      cohort_name,
      test_category
    ) |>
    dplyr::summarise(
      overall_dates = sum(
        n_test_dates[follow_up_period == "overall"]
      ),
      period_dates = sum(
        n_test_dates[follow_up_period != "overall"]
      ),
      dates_match = overall_dates == period_dates,
      .groups = "drop"
    )

  stopifnot(all(monitoring_validation$dates_match))

  return(monitoring_table)
}

# ============================================================
# Run monitoring analysis for both follow-up durations
# ============================================================

monitoring_2y <- analyseBloodTestMonitoring(
  cdm = cdm,
  cohort = cdm$tte_study_matched_2y,
  follow_up = "2 years",
  blood_concept_lookup_sql = blood_concept_lookup_sql
)

monitoring_5y <- analyseBloodTestMonitoring(
  cdm = cdm,
  cohort = cdm$tte_study_matched_5y,
  follow_up = "5 years",
  blood_concept_lookup_sql = blood_concept_lookup_sql
)

# Combine summaries
monitoring_table2 <- dplyr::bind_rows(
  monitoring_2y,
  monitoring_5y
)


# ============================================================
# Export blood-test monitoring results
# ============================================================

results[["blood_test_monitoring"]] <- monitoring_table2 |>
  dplyr::mutate(
    cdm_name = omopgenerics::cdmName(cdm),
    package_name = pkg_name,
    package_version = pkg_version,
    result_type = "blood_test_monitoring",
    variable_name = "Blood-test monitoring",
    variable_level = NA_character_
  ) |>
  transformToSummarisedResult(
    group = c("cohort_name"),
    strata = c("test_category"),
    additional = c(
      "follow_up",
      "follow_up_period"
    ),
    estimates = c(
      "n_participants",
      "n_tested",
      "percent_tested",
      "median_tests",
      "q1_tests",
      "q3_tests",
      "total_test_dates",
      "total_person_years",
      "testing_rate_per_py"
    ),
    settings = c(
      "result_type",
      "package_name",
      "package_version"
    )
  )



omopgenerics::logMessage(
  "Blood-test monitoring analysis completed"
)


###This "table 2" currently reports unweighted descriptive monitoring frequencies. This is appropriate for describing observed testing patterns, but it does not account for the variable-ratio matching weights in the comparative analysis.

###To discuss whether to supplement Table 2 with weighted Poisson regression IRRs and cluster-robust 95% confidence intervals.
