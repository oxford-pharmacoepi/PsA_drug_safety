tp <- tmpPrefix()
nm <- uniqueTableName(prefix = tp)

logMessage("censor cohort end date and add 1 week")

cdm$methotrexate_tte <- cdm$csdmard_study_cohorts |>
  subsetCohorts(cohortId = c("methotrexate"), name = "methotrexate_tte") |>
  addCohortIntersectDate(targetCohortTable = "csdmards",
                         targetCohortId =  c("hydroxychloroquine",
                                             "leflunomide",
                                             "sulfasalazine"),
                         nameStyle = "next_{cohort_name}",
                         order = "first") |>
                         mutate(other_csdmard = pmin(next_hydroxychloroquine,
                                                     next_leflunomide,
                                                     next_sulfasalazine)) |>
  select(-starts_with("next")) |>
  compute(name = "methotrexate_tte")

cdm$sulfasalazine_tte <- cdm$csdmard_study_cohorts |>
  subsetCohorts(cohortId = c("sulfasalazine"), name = "sulfasalazine_tte") |>
  addCohortIntersectDate(targetCohortTable = "csdmards",
                         targetCohortId =  c("hydroxychloroquine",
                                             "leflunomide",
                                             "methotrexate"),
                         nameStyle = "next_{cohort_name}",
                         order = "first") |>
  mutate(other_csdmard = pmin(next_hydroxychloroquine,
                              next_leflunomide,
                              next_methotrexate)) |>
  select(-starts_with("next")) |>
  compute(name = "sulfasalazine_tte")


cdm <- bind(cdm$methotrexate_tte, cdm$sulfasalazine_tte, name = "tte_study")


individuals_tte <- cdm$individuals_char |>
  inner_join(cdm$tte_study |> addCohortName() , by = c("subject_id", "cohort_name")) |>
  rename("person_id" = "subject_id")

## feature extraction:: Conditions ----

minRecords <- individuals_tte |>
  tally() |>
  pull() * 0.005

logMessage("Extract conditions")
conditions <- cdm$condition_occurrence |>
  select("person_id", "concept_id" = "condition_concept_id", "condition_start_date") |>
  inner_join(
    individuals_tte |>
      select("person_id", "cohort_start_date"),
    by = "person_id"
  ) |>
  filter(condition_start_date < cohort_start_date) |>
  mutate(days = date_count_between(start = cohort_start_date, end = condition_start_date)) |>
  select("person_id", "concept_id", "days") |>
  compute(name = nm)
conditions <- conditions |>
  inner_join(
    conditions |>
      group_by(concept_id) |>
      summarise(n = n_distinct(person_id)) |>
      filter(n > minRecords & concept_id != 0) |>
      select("concept_id"),
    by = "concept_id"
  ) |>
  compute(name = nm) |>
  mutate(window = case_when(
    days < -365 ~ "any_to_m366",
    .default = "m365_to_m1"
  )) |>
  distinct(person_id, concept_id, window) |>
  collect()

## feature extraction:: Drug ----
logMessage("Extract drugs")
drugs <- cdm$drug_exposure |>
  select("person_id", "concept_id" = "drug_concept_id", "drug_exposure_start_date") |>
  inner_join(
    individuals_tte |>
      select("person_id", "cohort_start_date"),
    by = "person_id"
  ) |>
  filter(drug_exposure_start_date < cohort_start_date) |>
  mutate(days = date_count_between(start = cohort_start_date, end = drug_exposure_start_date)) |>
  select("person_id", "concept_id", "days") |>
  filter(days >= -365) |>
  compute(name = nm)
drugs <- drugs |>
  inner_join(
    drugs |>
      group_by(concept_id) |>
      summarise(n = n_distinct(person_id)) |>
      filter(n > minRecords & concept_id != 0) |>
      select("concept_id"),
    by = "concept_id"
  ) |>
  compute(name = nm) |>
  mutate(window = "m365_to_m1") |>
  distinct(person_id, concept_id, window) |>
  collect()

## feature extraction:: Visits ----
logMessage("Extract visits")
visits <- cdm$visit_occurrence |>
  select("person_id", "concept_id" = "visit_concept_id",  "visit_start_date") |>
  inner_join(
    individuals_tte |>
      select("person_id", "cohort_start_date"),
    by = "person_id"
  ) |>
  filter(visit_start_date  < cohort_start_date) |>
  mutate(days = date_count_between(start = cohort_start_date, end = visit_start_date)) |>
  select("person_id", "concept_id", "days") |>
  filter(days >= -365) |>
  group_by(person_id, concept_id) |>
  summarise(n = n(), .groups = "drop") |>
  mutate(window = "m365_to_m1",
         covariate = paste0("cov_", concept_id, "_win_", window)) |>
  compute(name = nm) |>
  collect()

covariates <- drugs |>
  union_all(conditions) |>
  mutate(covariate = paste0("cov_", concept_id, "_win_", window))

rm(drugs, conditions)


## feature extraction:: Visits ----
logMessage("Extract visits")
visits <- cdm$visit_occurrence |>
  select("person_id", "concept_id" = "visit_concept_id",  "visit_start_date") |>
  inner_join(
    individuals_tte |>
      select("person_id", "cohort_start_date"),
    by = "person_id"
  ) |>
  filter(visit_start_date  < cohort_start_date) |>
  mutate(days = date_count_between(start = cohort_start_date, end = visit_start_date)) |>
  select("person_id", "concept_id", "days") |>
  filter(days >= -365) |>
  group_by(person_id, concept_id) |>
  summarise(value = n(), .groups = "drop") |>
  mutate(window = "m365_to_m1",
         covariate = paste0("cov_", concept_id, "_win_", window),
         value = as.integer(.data$value)) |>
  compute(name = nm) |>
  collect()


logMessage("Covariates names")
covs <- covariates |>
  distinct(concept_id) |>
  pull()

visit_covs <- visits |>
  distinct(concept_id) |>
  pull()

covariatesNames <- covariates |>
  distinct(covariate, concept_id, window) |>
  bind_rows(visits |> distinct(covariate, concept_id, window) ) |>
  inner_join(
    cdm$concept |>
      filter(concept_id %in% covs) |>
      select("concept_id", "concept_name") |>
      collect(),
    by = "concept_id"
  ) |>
  mutate(
    concept_name = paste0(concept_name, " (", concept_id, ")"),
    window = case_when(
      window == "any_to_m366" ~ "-Inf to -366",
      window == "m365_to_m1" ~ "-365 to -1"
    )
  ) |>
  select("covariate", "concept_name", "window")

chars <- individuals_tte |>
  select(-"cohort_definition_id", -"cohort_start_date", -"cohort_end_date") |>
  collect()

long_data <- covariates |>
  select(!c("concept_id", "window")) |>
  distinct() |>
  mutate(value = 1) |>
  bind_rows(visits |>
              select(!c("concept_id", "window")) |>
              distinct()) |>
  pivot_wider(names_from = "covariate", values_from = "value") |>
  mutate(across(starts_with("cov_"), \(x) coalesce(x, 0))) |>
  inner_join(chars, by = "person_id") |>
  mutate(y = if_else(.data$cohort_name == "methotrexate", 1, 0)) |>
  select(-cohort_name)


logMessage("Remove tables created during feature extraction")
dropSourceTable(cdm = cdm, name = starts_with(tp))
