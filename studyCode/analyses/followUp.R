logMessage("censor cohort end date and add 1 week")
cdm <- insertTable(cdm, name = "matched_data", table = matched_data)
cdm$tte_study_matched <- cdm$tte_study |>
  inner_join(cdm$matched_data, by = c("subject_id" = "person_id", "cohort_name")) |>
  compute(name = "tte_study_matched") |>
  newCohortTable() |>
  addCohortIntersectDate(targetCohortTable = "csdmards",
                       targetCohortId =  c("hydroxychloroquine",
                                           "leflunomide",
                                           "methotrexate",
                                           "sulfasalazine"
                                           ),
                       window = c(1, Inf),
                       nameStyle = "next_{cohort_name}",
                       order = "first") |>
  mutate(other_csdmard = pmin(next_hydroxychloroquine,
                              next_leflunomide,
                              next_methotrexate,
                              next_sulfasalazine)) |>
  select(-starts_with("next")) |>
  compute(name = "tte_study_matched") |>
  exitAtFirstDate(dateColumns = c("cohort_end_date", "other_csdmard"),
                  keepDateColumns = TRUE,
                  returnReason = TRUE
  )

cdm$individuals_char <- cdm$individuals_char |>
  left_join(cdm$tte_study_matched |>
              select(subject_id, exit_reason, cohort_name),
            by = c("subject_id", "cohort_name")
  ) |>
  compute(name = "individuals_char")


res <- cdm$tte_study_matched |>
  cohortCharacterisation()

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


