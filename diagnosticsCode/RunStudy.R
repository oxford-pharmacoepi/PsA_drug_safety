# Check code_to_run inputs ----

omopgenerics::validateCdmArgument(
  cdm = cdm,
  requiredTables = c(
    "person",
    "observation_period",
    "condition_occurrence",
    "drug_exposure",
    "measurement",
    "concept"
  )
)

omopgenerics::assertNumeric(minCellCount, length = 1)

study_period <- as.Date(c("2000-01-01", NA))

# Create a log file ----
omopgenerics::createLogFile(
  logFile = here("Results", "log_{date}_{time}")
)
omopgenerics::logMessage("LOG CREATED")

# Instantiate study cohorts ----
logMessage("Instantiating study cohorts")
source(here("Cohorts", "instanstiateCohorts.R"))



# Run PhenotypeR ----
logMessage("Run PhenotypeR")

# PsA and outcomes ----

results_psa_outcomes <- PhenotypeR::phenotypeDiagnostics(
  cohort = cdm$phenotype_diagnostics_all,
  databaseDiagnostics = list(),
  codelistDiagnostics = list(
    cohortId = c(
      "psa_specific",
      omopgenerics::toSnakeCase(names(codelist_outcomes))
    ),
    achillesCodeUse = TRUE,
    orphanCodeUse = TRUE,
    cohortCodeUse = TRUE,
    measurementDiagnostics = TRUE,
    measurementDiagnosticsSample = 20000
  ),
  cohortDiagnostics = NULL,
  populationDiagnostics = NULL,
  stagingDirectory = here(
    "Results",
    "IncrementalResults",
    "psa_outcomes_with_measurements"
  )
)


# Comorbidities and csDMARDs ----

results_comorbidities_drugs <- PhenotypeR::phenotypeDiagnostics(
  cohort = cdm$phenotype_diagnostics_all,
  databaseDiagnostics = NULL,
  codelistDiagnostics = list(
    cohortId = c(
      omopgenerics::toSnakeCase(names(codelist_comorbidities)),
      names(codelist_drugs)
    ),
    achillesCodeUse = TRUE,
    orphanCodeUse = TRUE,
    cohortCodeUse = FALSE
  ),
  cohortDiagnostics = NULL,
  populationDiagnostics = NULL,

  stagingDirectory = here(
    "Results",
    "IncrementalResults",
    "comorbidities_drugs"
  )
  )


# Export results ----

results <- bind(
  results_psa_outcomes |>
    filterSettings(result_type != "summarise_log_file"),
  results_comorbidities_drugs |>
    filterSettings(result_type != "summarise_log_file")
)

exportSummarisedResult(
  results,
  minCellCount = minCellCount,
  fileName = "phenotyper_psa_drug_safety_{cdm_name}_{date}.csv",
  path = here("Results")
)

cli::cli_alert_success("Study finished")
