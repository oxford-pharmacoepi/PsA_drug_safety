cohort_names <- cdm$csdmard_study_cohorts |> settings() |>
  pull(cohort_name) |>
  unique()

new_names <- paste0(cohort_names, "_discontinuation")

cdm$csdmard_incident_outcome <- cdm$csdmard_study_cohorts |>
  mutate(cohort_start_date = cohort_end_date) |>
  left_join(
    cdm$observation_period |>
      select("person_id", "observation_period_end_date"),
    by = c("subject_id" = "person_id")
  ) |>
  filter(cohort_start_date < observation_period_end_date) |>
  select(!"observation_period_end_date") |>
  compute(name = "csdmard_incident_outcome") |>
  renameCohort(cohortId = cohort_names, newCohortName = new_names)


res <- purrr::map2(cohort_names, new_names, \(nm, new_nm){
  estimateSingleEventSurvival(
    cdm = cdm,
    targetCohortTable = "csdmard_study_cohorts",
    targetCohortId = nm,
    outcomeCohortTable = "csdmard_incident_outcome",
    outcomeCohortId = new_nm
  )
}) |>
  bind()

results[["survival"]] <- res
