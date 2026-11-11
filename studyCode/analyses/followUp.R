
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
