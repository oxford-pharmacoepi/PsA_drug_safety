ingredients <- list(
  hydroxychloroquine = 1777087,
  leflunomide = 1101898,
  methotrexate = 1305058,
  sulfasalazine = 964339
)
res <- purrr::map(names(codelist_drugs), \(nm){
  summariseDrugUtilisation(
    strata = list("year_group", "country"),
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
