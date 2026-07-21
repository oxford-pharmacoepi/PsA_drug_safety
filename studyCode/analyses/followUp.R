
cdm <- insertTable(cdm, name = "matched_data", table = matched_data)
cdm$tte_study_matched <- cdm$tte_study |>
  inner_join(cdm$matched_data, by = c("subject_id" = "person_id")) |>
  compute(name = "tte_study_matched") |>
  newCohortTable()




cdm$tte_study_matched <- cdm$tte_study_matched |>
  exitAtFirstDate(dateColumns = c("cohort_end_date", "other_csdmard"),
                  keepDateColumns = FALSE,
                  returnReason = TRUE
  )


cdm$individuals_char <- cdm$individuals_char |>
  left_join(cdm$tte_study_matched |>
              select(subject_id, exit_reason, cohort_name),
            by = c("subject_id", "cohort_name")
  ) |>
  compute(name = "individuals_char")


cdm$tte_study_matched <- cdm$tte_study_matched |>
  padCohortEnd(days = 7L)

res <- cdm$tte_study_matched |>
  cohortCharacterisation()

sets <- settings(res) |>
  mutate("matching" = "after_matching")

results[["characterisation_matched"]] <- res |> newSummarisedResult(settings = sets)
