logMessage("censor cohort end date and add 1 week")
cdm <- insertTable(cdm, name = "matched_data", table = matched_data)
cdm$tte_study_matched <- cdm$tte_study |>
  addCohortName() |>
  inner_join(cdm$matched_data, by = c("subject_id" = "person_id", "cohort_name")) |>
  compute(name = "tte_study_matched") |>
  newCohortTable()


res <- cdm$tte_study_matched |>
  cohortCharacterisation(exitReason = TRUE)

sets <- settings(res) |>
  mutate("matching" = "after_matching")

results[["characterisation_matched"]] <- res |> newSummarisedResult(settings = sets)


cdm$tte_study_matched <- cdm$tte_study_matched |>
  padCohortEnd(days = 7L) |>
  mutate("two_years" = add_years(.data$cohort_start_date, 2L)) |>
  exitAtFirstDate(dateColumns = c("cohort_end_date", "two_years"),
                  keepDateColumns = FALSE,
                  returnReason = FALSE
  )


