
results[["survival"]] <- cdm$csdmard_study_cohorts |>
  summariseDiscontinuationAsSurvival(,
    followUpDays = Inf,
    competingOutcomeCohortTable = NULL,
    competingOutcomeCohortId = NULL,
    eventGap = 30,
    estimateGap = 1
  )


