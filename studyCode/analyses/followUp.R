
# Matched cohort ----

logMessage("censor cohort end date and add 1 week")

cdm <- insertTable(cdm, name = "matched_data", table = matched_data)

cdm$tte_study_matched <- cdm$tte_study |>
  addCohortName() |>
  inner_join(
    cdm$matched_data,
    by = c("subject_id" = "person_id", "cohort_name")
  ) |>
  compute(name = "tte_study_matched") |>
  newCohortTable()

# Blood-test monitoring analysis ----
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


omopgenerics::logMessage("Blood-test monitoring analysis")

## Import blood-test codelists-----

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


fbc_concepts <- unique(as.integer(
  unlist(blood_test_codelists[fbc_names],
         use.names = FALSE)
))

lft_concepts <- unique(as.integer(
  unlist(blood_test_codelists[lft_names],
         use.names = FALSE)
))


######Creating blood test monitoring cohort-------------

cdm$blood_test_monitoring <- conceptCohort(cdm,
                                           conceptSet = list("fbc" = fbc_concepts, "lft" = lft_concepts),
                                           name = "blood_test_monitoring", subsetCohort = "tte_study_matched") |>
  unionCohorts(keepOriginalCohorts = TRUE, cohortName = "any_blood_test")



# Matched cohort characterisation ----

res <- cdm$tte_study_matched |>
  cohortCharacterisation(exitReason = TRUE, bloodTests = TRUE)

sets <- settings(res) |>
  mutate(matching = "after_matching")

results[["characterisation_matched"]] <-
  res |> newSummarisedResult(settings = sets)

# Two-year matched follow-up ----

cdm$tte_study_matched_2y <- cdm$tte_study_matched |>
  padCohortEnd(
    days = 7L,
    name = "tte_study_matched_2y"
  ) |>
  mutate(
    two_years = as.Date(add_years(cohort_start_date, 2L))
  ) |>
  exitAtFirstDate(
    dateColumns = c("cohort_end_date", "two_years"),
    keepDateColumns = FALSE,
    returnReason = FALSE
  ) |>
  inner_join(cdm$matched_data, by = c("subject_id" = "person_id")) |>
  compute(name = "tte_study_matched_2y")


# Five-year matched follow-up ----

cdm$tte_study_matched_5y <- cdm$tte_study_matched |>
  padCohortEnd(days = 7L, name =  "tte_study_matched_5y") |>
  mutate("five_years" = as.Date(add_years(.data$cohort_start_date, 5L))) |>
  exitAtFirstDate(dateColumns = c("cohort_end_date", "five_years"),
                  keepDateColumns = FALSE,
                  returnReason = FALSE
  ) |>
  inner_join(cdm$matched_data, by = c("subject_id" = "person_id")) |>
  compute(name = "tte_study_matched_5y")


# ============================================================
# Intention-to-treat (ITT) sensitivity analysis ----
# ============================================================
#
# Same propensity score-matched population as the
# actual-treatment analysis.
#
# Participants remain in their original treatment group,
# irrespective of subsequent discontinuation, switching
# or initiation of another csDMARD.
#
# Follow-up ends at the earliest of:
#   - End of continuous observation
#   - Death
#   - Maximum follow-up of 2 or 5 years
#
# No seven-day treatment risk-window extension.
# ============================================================

logMessage("Create intention-to-treat matched cohorts")


# ITT matched cohort ----

cdm$tte_study_matched_itt <- cdm$tte_study_matched |>
  exitAtObservationEnd(
    persistAcrossObservationPeriods = FALSE,
    name = "tte_study_matched_itt"
  ) |>
  PatientProfiles::addDeathDate(
    indexDate = "cohort_start_date",
    censorDate = "cohort_end_date",
    deathDateName = "death_date"
  ) |>
  mutate(
    cohort_end_date = pmin(
      cohort_end_date,
      death_date,
      na.rm = TRUE
    )
  ) |>
  select(-death_date) |>
  compute(name = "tte_study_matched_itt") |>
  newCohortTable()


# Two-year ITT matched follow-up ----

cdm$tte_study_matched_itt_2y <-
  cdm$tte_study_matched_itt |>
  mutate(
    two_years = as.Date(
      add_years(cohort_start_date, 2L)
    )
  ) |>
  exitAtFirstDate(
    dateColumns = c("cohort_end_date", "two_years"),
    keepDateColumns = FALSE,
    returnReason = FALSE,
    name = "tte_study_matched_itt_2y"
  ) |>
  select(-any_of(c("cohort_name", "cluster_id", "weights"))) |>
  addCohortName() |>
  inner_join(
    cdm$matched_data,
    by = c(
      "subject_id" = "person_id",
      "cohort_name"
    )
  ) |>
  compute(name = "tte_study_matched_itt_2y") |>
  CohortConstructor::renameCohort(
    cohortId = "methotrexate",
    newCohortName = "methotrexate_itt"
  ) |>
  CohortConstructor::renameCohort(
    cohortId = "sulfasalazine",
    newCohortName = "sulfasalazine_itt"
  )


# Five-year ITT matched follow-up ----

cdm$tte_study_matched_itt_5y <-
  cdm$tte_study_matched_itt |>
  mutate(
    five_years = as.Date(
      add_years(cohort_start_date, 5L)
    )
  ) |>
  exitAtFirstDate(
    dateColumns = c("cohort_end_date", "five_years"),
    keepDateColumns = FALSE,
    returnReason = FALSE,
    name = "tte_study_matched_itt_5y"
  ) |>
  select(-any_of(c("cohort_name", "cluster_id", "weights"))) |>
  addCohortName() |>
  inner_join(
    cdm$matched_data,
    by = c(
      "subject_id" = "person_id",
      "cohort_name"
    )
  ) |>
  compute(name = "tte_study_matched_itt_5y") |>
  CohortConstructor::renameCohort(
    cohortId = "methotrexate",
    newCohortName = "methotrexate_itt"
  ) |>
  CohortConstructor::renameCohort(
    cohortId = "sulfasalazine",
    newCohortName = "sulfasalazine_itt"
  )


logMessage("ITT matched cohorts created")
