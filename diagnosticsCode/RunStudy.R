# Check code_to_run inputs ----
validateCdmArgument(cdm = cdm, requiredTables = c(
  "person", "observation_period", "condition_occurrence", "drug_exposure",
  "concept"
))
assertNumeric(minCellCount, length = 1)

study_period <- as.Date(c("2000-01-01", NA))

# Create a log file ----
createLogFile(logFile = here("Results", "log_{date}_{time}"))
logMessage("LOG CREATED")


# Instantiate study cohorts ----
logMessage("Instantiating study cohorts")
source(here("Cohorts", "instanstiateCohorts.R"))


# Run PhenotypeR ----
logMessage("Run PhenotypeR")

# PsA and outcome phenotypes ----
psa_outcome_ids <- omopgenerics::settings(
  cdm$phenotype_diagnostics_all
) |>
  dplyr::filter(
    cohort_name %in% omopgenerics::toSnakeCase(
      c("psa_specific", names(codelist_outcomes))
    )
  ) |>
  dplyr::pull(cohort_definition_id)

# Comorbidity and drug phenotypes ----
comorbidity_drug_ids <- omopgenerics::settings(
  cdm$phenotype_diagnostics_all
) |>
  dplyr::filter(
    cohort_name %in% omopgenerics::toSnakeCase(
      c(
        names(codelist_comorbidities),
        "methotrexate",
        "sulfasalazine"
      )
    )
  ) |>
  dplyr::pull(cohort_definition_id)

# Check selected phenotypes ----
cat("PsA and outcomes:", length(psa_outcome_ids), "\n")
cat("Comorbidities and drugs:", length(comorbidity_drug_ids), "\n")
if (length(psa_outcome_ids) != 24 ||
    length(comorbidity_drug_ids) != 29) {
  stop("Phenotype selection incomplete - check cohort names")
}


# PsA and outcomes: Achilles, orphan and cohort code use
results_psa_outcomes <- PhenotypeR::phenotypeDiagnostics(
  cohort = cdm$phenotype_diagnostics_all,
  databaseDiagnostics = list(),
  codelistDiagnostics = list(
    cohortId = psa_outcome_ids,
    achillesCodeUse = TRUE,
    orphanCodeUse = TRUE,
    cohortCodeUse = TRUE
  ),
  cohortDiagnostics = NULL,
  populationDiagnostics = NULL,
  stagingDirectory = here(
    "Results", "IncrementalResults", "psa_outcomes"
  )
)

# Comorbidities and MTX/SSZ: Achilles and orphan code use
results_comorbidities_drugs <- PhenotypeR::phenotypeDiagnostics(
  cohort = cdm$phenotype_diagnostics_all,
  databaseDiagnostics = NULL,
  codelistDiagnostics = list(
    cohortId = comorbidity_drug_ids,
    achillesCodeUse = TRUE,
    orphanCodeUse = TRUE,
    cohortCodeUse = FALSE
  ),
  cohortDiagnostics = NULL,
  populationDiagnostics = NULL,
  stagingDirectory = here(
    "Results", "IncrementalResults", "comorbidities_drugs"
  )
)



# Export results ----

exportSummarisedResult(
  results_psa_outcomes,
  minCellCount = minCellCount,
  fileName = "phenotyper_psa_outcomes_{cdm_name}_{date}.csv",
  path = here("Results")
)

exportSummarisedResult(
  results_comorbidities_drugs,
  minCellCount = minCellCount,
  fileName = "phenotyper_comorbidities_drugs_{cdm_name}_{date}.csv",
  path = here("Results")
)

cli::cli_alert_success("Study finished")
