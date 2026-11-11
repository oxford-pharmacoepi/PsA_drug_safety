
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
    two_years = add_years(cohort_start_date, 2L)
  ) |>
  exitAtFirstDate(
    dateColumns = c("cohort_end_date", "two_years"),
    keepDateColumns = FALSE,
    returnReason = FALSE
  ) |>
  compute(name = "tte_study_matched_2y")

# Five-year matched follow-up ----

cdm$tte_study_matched_5y <- cdm$tte_study_matched |>
  padCohortEnd(
    days = 7L,
    name = "tte_study_matched_5y"
  ) |>
  mutate(
    five_years = add_years(cohort_start_date, 5L)
  ) |>
  exitAtFirstDate(
    dateColumns = c("cohort_end_date", "five_years"),
    keepDateColumns = FALSE,
    returnReason = FALSE
  ) |>
  compute(name = "tte_study_matched_5y")


cdm$tte_study_matched_5y <- cdm$tte_study_matched |>
  padCohortEnd(days = 7L, name =  "tte_study_matched_5y") |>
  mutate("five_years" = add_years(.data$cohort_start_date, 5L)) |>
  exitAtFirstDate(dateColumns = c("cohort_end_date", "five_years"),
                  keepDateColumns = FALSE,
                  returnReason = FALSE
  ) |>
  inner_join(cdm$matched_data, by = c("subject_id" = "person_id")) |>
  compute(name = "tte_study_matched_5y")
