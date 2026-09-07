ingredients <- list(
  hydroxychloroquine = 1777087,
  leflunomide = 1101898,
  methotrexate = 1305058,
  sulfasalazine = 964339
)
cdm$csdmard_study_cohorts <- cdm$csdmard_study_cohorts |>
  addCohortName() |>
  left_join(cdm$individuals_char |>
              select("subject_id", "cohort_name", "year_group", "country", "sex", "age_group"),
            by = c("subject_id", "cohort_name")
            ) |>
  compute(name = "csdmard_study_cohorts")
res <- purrr::map(names(codelist_drugs), \(nm){
  summariseDrugUtilisation(
    strata = list("year_group", "country",  "sex", "age_group",
                  c("year_group", "country"),
                  c("year_group", "sex"),
                  c("year_group", "age_group"),
                  c("age_group", "sex")),
    cohort = cdm$csdmard_study_cohorts,
    cohortId = nm,
    ingredientConceptId = ingredients[[nm]],
    conceptSet = codelist_drugs[nm],
    indexDate = "cohort_start_date",
    censorDate = "cohort_end_date",
    restrictIncident = TRUE,
    gapEra = 1,
    numberExposures = FALSE,
    numberEras = FALSE,
    daysExposed = FALSE,
    daysPrescribed = FALSE,
    timeToExposure = FALSE,
    initialExposureDuration = FALSE,
    initialQuantity = TRUE,
    cumulativeQuantity = TRUE,
    initialDailyDose = TRUE,
    cumulativeDose = TRUE
  )

}) |>
  bind()


results[["drug_utilisation"]] <- res
