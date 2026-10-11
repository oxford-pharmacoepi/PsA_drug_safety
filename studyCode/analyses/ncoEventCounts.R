# ============================================================
# Negative control outcome (NCO) event-count analysis
# ============================================================
#
# PURPOSE:
# Calculate event counts for 52 NCOs using:
#   - 2-year follow-up
#   - 5-year follow-up
#
# No prior-NCO washout or washout-related exclusions.
# Retain the existing matched populations and weights.
# First post-index event is identified from day +1.
# ============================================================

# 1. Check required cohort tables

required_tables <- c(
  "nco_outcomes",
  "tte_study_matched_2y",
  "tte_study_matched_5y"
)

missing_tables <- setdiff(required_tables, names(cdm))

if (length(missing_tables) > 0) {
  stop(
    "Missing required CDM tables: ",
    paste(missing_tables, collapse = ", ")
  )
}

# 2. Get the NCO names

nco_names <- omopgenerics::settings(
  cdm$nco_outcomes
) |>
  dplyr::pull(cohort_name)

stopifnot(
  length(nco_names) == 52,
  !anyDuplicated(nco_names)
)

# 3. Define the two follow-up cohorts

followup_cohorts <- c(
  "2 years" = "tte_study_matched_2y",
  "5 years" = "tte_study_matched_5y"
)

# 4. Validate the required columns

required_columns <- c(
  "subject_id",
  "cohort_name",
  "cluster_id",
  "weights",
  "cohort_start_date",
  "cohort_end_date"
)

for (table_name in followup_cohorts) {
  missing_columns <- setdiff(
    required_columns,
    colnames(cdm[[table_name]])
  )

  if (length(missing_columns) > 0) {
    stop(
      "Missing columns in ", table_name, ": ",
      paste(missing_columns, collapse = ", ")
    )
  }
}

message("NCO input checks passed.")




# ============================================================
# 5. Reusable function to identify first post-index NCO event
# ============================================================
#
# No washout or prior-outcome exclusions.
# Follow-up starts on day +1.
# Follow-up ends at cohort_end_date.
#
# A separate working table is created for each analysis
# to avoid SQL Server duplicate-column errors.
# ============================================================

calculateNcoEvents <- function(cohort, outcome, input_name) {

  # Create a fresh working table
  cdm[[input_name]] <- cohort |>
    dplyr::select(
      cohort_definition_id,
      subject_id,
      cohort_start_date,
      cohort_end_date,
      cohort_name,
      cluster_id,
      weights
    ) |>
    dplyr::compute(name = input_name)

  # Identify days to first post-index NCO event
  event_name <- paste0(outcome, "_event")

  nco_data <- cdm[[input_name]] |>
    PatientProfiles::addCohortIntersectDays(
      targetCohortTable = "nco_outcomes",
      targetCohortId = outcome,
      indexDate = "cohort_start_date",
      censorDate = "cohort_end_date",
      window = list(c(1, Inf)),
      nameStyle = event_name,
      order = "first",
      type = "numeric"
    ) |>
    dplyr::collect() |>
    dplyr::mutate(
      status = dplyr::if_else(
        is.na(.data[[event_name]]),
        0L,
        1L
      ),
      time = dplyr::if_else(
        status == 1L,
        as.numeric(.data[[event_name]]),
        as.numeric(
          as.Date(cohort_end_date) -
            as.Date(cohort_start_date)
        )
      )
    )

  # Validate event times
  if (any(is.na(nco_data$time) | nco_data$time < 0)) {
    stop("Invalid follow-up time for NCO: ", outcome)
  }

  # Aggregate results; no patient-level data are exported
  nco_data |>
    dplyr::group_by(cohort_name) |>
    dplyr::summarise(
      eligible_n = dplyr::n(),
      event_n = sum(status),
      person_years = sum(time) / 365.25,
      .groups = "drop"
    )
}


# ============================================================
# 6. Calculate NCO event counts for both follow-up periods
# ============================================================

nco_counts <- list()

for (follow_up in names(followup_cohorts)) {

  table_name <- followup_cohorts[[follow_up]]

  message("Processing follow-up: ", follow_up)

  for (outcome in nco_names) {

    message("Processing NCO: ", outcome)

    # Unique working-table name for each analysis
    input_name <- CDMConnector::uniqueTableName(
      prefix = "nco"
    )

    # Calculate events
    nco_result <- calculateNcoEvents(
      cohort = cdm[[table_name]],
      outcome = outcome,
      input_name = input_name
    )

    # Add outcome and follow-up labels
    nco_result <- nco_result |>
      dplyr::mutate(
        outcome = outcome,
        follow_up = follow_up,
        .before = 1
      )

    # Store results
    result_name <- paste(
      follow_up,
      outcome,
      sep = "_"
    )

    nco_counts[[result_name]] <- nco_result
  }
}

# Combine results
nco_event_summary <- dplyr::bind_rows(nco_counts)

message("NCO event-count analysis completed.")



# ============================================================
# 7. Validate NCO event counts
# ============================================================

nco_validation <- tibble::tibble(
  n_outcomes = dplyr::n_distinct(nco_event_summary$outcome),
  n_followup_periods =
    dplyr::n_distinct(nco_event_summary$follow_up),
  n_rows = nrow(nco_event_summary),
  missing_events = sum(is.na(nco_event_summary$event_n)),
  invalid_counts = sum(
    nco_event_summary$event_n >
      nco_event_summary$eligible_n,
    na.rm = TRUE
  )
)

nco_validation

# Check impacted cerumen
nco_event_summary |>
  dplyr::filter(outcome == "impacted_cerumen") |>
  dplyr::arrange(follow_up, cohort_name)



# ============================================================
# 8. Assess NCO event availability
# ============================================================

nco_event_assessment <- nco_event_summary |>
  dplyr::group_by(follow_up, outcome) |>
  dplyr::summarise(
    zero_both = all(event_n == 0),
    at_least_5_both = all(event_n >= 5),
    at_least_10_both = all(event_n >= 10),
    .groups = "drop"
  ) |>
  dplyr::group_by(follow_up) |>
  dplyr::summarise(
    total_ncos = dplyr::n(),
    zero_events_both = sum(zero_both),
    at_least_5_both = sum(at_least_5_both),
    at_least_10_both = sum(at_least_10_both),
    .groups = "drop"
  )

nco_event_assessment


# ============================================================
# 9. Prepare disclosure-controlled NCO event counts
# ============================================================

nco_table_share <- nco_event_summary |>
  dplyr::mutate(
    event_display = dplyr::if_else(
      event_n < min_cell_count,
      paste0("<", min_cell_count),
      as.character(event_n)
    )
  ) |>
  dplyr::select(
    outcome,
    follow_up,
    cohort_name,
    event_display
  ) |>
  tidyr::pivot_wider(
    names_from = cohort_name,
    values_from = event_display
  ) |>
  dplyr::rename(
    MTX_events = methotrexate,
    SSZ_events = sulfasalazine
  ) |>
  dplyr::arrange(outcome, follow_up)

# Export
readr::write_csv(
  nco_table_share,
  here::here(
    "Results",
    "NCO_event_counts_2y_5y.csv"
  )
)


# ============================================================
# 10. Prepare NCO incidence estimates
# ============================================================
#
# Report the same estimates as the main outcome analysis:
#
#   number_subjects
#   event_count
#   person_years
#   incidence_10000
#
# For both 2-year and 5-year follow-up.
# ============================================================

nco_incidence <- nco_event_summary |>
  dplyr::transmute(
    outcome,
    follow_up,
    cohort_name,

    number_subjects = eligible_n,
    event_count = event_n,
    person_years = person_years,

    incidence_10000 = dplyr::if_else(
      person_years > 0,
      event_n / person_years * 10000,
      NA_real_
    )
  )

# ============================================================
# 11. Validate NCO incidence estimates
# ============================================================

# Check columns
names(nco_incidence)

# Check number of rows
nrow(nco_incidence)

# Check for missing or negative incidence rates
nco_incidence |>
  dplyr::summarise(
    missing_incidence = sum(is.na(incidence_10000)),
    negative_incidence = sum(
      incidence_10000 < 0,
      na.rm = TRUE
    )
  )


# ============================================================
# 12. Convert NCO incidence estimates to summarised_result
# ============================================================

nco_incidence_export <- nco_incidence |>
  dplyr::mutate(
    cdm_name = omopgenerics::cdmName(cdm),
    package_name = pkg_name,
    package_version = pkg_version,
    result_type = "nco_incidence",
    variable_name = "Incidence rate",
    variable_level = NA_character_,
    outcome_group = "negative control outcome",
    washout = "none",
    .after = outcome
  ) |>
  omopgenerics::transformToSummarisedResult(
    group = "cohort_name",
    strata = c("outcome", "follow_up"),
    additional = c("outcome_group", "washout"),
    estimates = c(
      "number_subjects",
      "event_count",
      "person_years",
      "incidence_10000"
    ),
    settings = c(
      "result_type",
      "package_name",
      "package_version"
    )
  )



# ============================================================
# 13. Export disclosure-controlled NCO incidence results
# ============================================================

# Save the NCO incidence results separately from
# the main study results.

omopgenerics::exportSummarisedResult(
  nco_incidence_export,
  minCellCount = min_cell_count,
  fileName = "NCO_incidence_2y_5y_{date}.csv",
  path = here::here("Results")
)


# ============================================================
# 14. Apply complementary suppression
# ============================================================
#
# PURPOSE:
# Prevent reconstruction of suppressed event counts
# using incidence rates and person-years.
#
# For rows with suppressed event counts:
#   - retain the event-count suppression
#   - suppress the corresponding incidence rate
#
# This prevents event counts being calculated from
# incidence_10000 and person_years.
# ============================================================

# Read the exported results
nco_export_safe <- readr::read_csv(
  here::here(
    "Results",
    "NCO_incidence_2y_5y_2026_10_09.csv"
  ),
  show_col_types = FALSE
)

# Identify combinations with suppressed event counts
suppressed_groups <- nco_export_safe |>
  dplyr::filter(
    estimate_name == "event_count",
    estimate_value == "-"
  ) |>
  dplyr::select(
    group_name,
    group_level,
    strata_name,
    strata_level,
    additional_name,
    additional_level
  ) |>
  dplyr::distinct() |>
  dplyr::mutate(suppress_incidence = TRUE)

# Suppress incidence rates for those combinations
nco_export_safe <- nco_export_safe |>
  dplyr::left_join(
    suppressed_groups,
    by = c(
      "group_name",
      "group_level",
      "strata_name",
      "strata_level",
      "additional_name",
      "additional_level"
    )
  ) |>
  dplyr::mutate(
    estimate_value = dplyr::if_else(
      estimate_name == "incidence_10000" &
        !is.na(suppress_incidence),
      "-",
      estimate_value
    )
  ) |>
  dplyr::select(-suppress_incidence)


nco_export_safe |>
  dplyr::filter(
    estimate_name %in% c(
      "event_count",
      "incidence_10000"
    )
  ) |>
  dplyr::select(
    group_name,
    group_level,
    strata_name,
    strata_level,
    additional_name,
    additional_level,
    estimate_name,
    estimate_value
  ) |>
  tidyr::pivot_wider(
    names_from = estimate_name,
    values_from = estimate_value
  ) |>
  dplyr::summarise(
    suppressed_events = sum(event_count == "-", na.rm = TRUE),
    suppressed_incidence = sum(
      incidence_10000 == "-",
      na.rm = TRUE
    ),
    still_reconstructable = sum(
      event_count == "-" &
        !is.na(suppressWarnings(as.numeric(incidence_10000))),
      na.rm = TRUE
    )
  )

# ============================================================
# 15. Save additionally suppressed NCO incidence results
# ============================================================

readr::write_csv(
  nco_export_safe,
  here::here(
    "Results",
    "NCO_incidence_2y_5y_suppressed.csv"
  )
)

# Confirm the file exists
file.exists(
  here::here(
    "Results",
    "NCO_incidence_2y_5y_suppressed.csv"
  )
)

