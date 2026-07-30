
res <- cdm$csdmard_study_cohorts |>
  addCohortName() |>
  left_join(cdm$individuals_char, by = c("subject_id", "cohort_name")) |>
  summariseDiscontinuationAsSurvival(,
    followUpDays = Inf,
    competingOutcomeCohortTable = NULL,
    competingOutcomeCohortId = NULL,
    eventGap = 30,
    estimateGap = 1,
    strata = list("year_group", "country", "sex", "age_group",
                  c("year_group", "country"),
                  c("age_group", "sex"))
  )

set <- settings(res) |>
  mutate(type = "uncensored")

results[["survival"]] <- newSummarisedResult(res, settings = set)

res <- cdm$csdmard_study_cohorts_censored |>
  addCohortName() |>
  left_join(cdm$individuals_char, by = c("subject_id", "cohort_name")) |>
  summariseDiscontinuationAsSurvival(,
                                     followUpDays = Inf,
                                     competingOutcomeCohortTable = NULL,
                                     competingOutcomeCohortId = NULL,
                                     eventGap = 30,
                                     estimateGap = 1,
                                     strata = list("year_group", "country", "sex", "age_group",
                                                   c("year_group", "country"),
                                                   c("age_group", "sex"))
  )
set <- settings(res) |>
  mutate(type = "censored")
results[["survival_censored"]] <- newSummarisedResult(res, settings = set)
