
results[["survival"]] <- cdm$csdmard_study_cohorts |>
  addCohortName() |>
  left_join(cdm$individuals_char, by = c("subject_id", "cohort_name")) |>
  summariseDiscontinuationAsSurvival(,
    followUpDays = Inf,
    competingOutcomeCohortTable = NULL,
    competingOutcomeCohortId = NULL,
    eventGap = 30,
    estimateGap = 1,
    strata = c("year_group", "country")
  )


