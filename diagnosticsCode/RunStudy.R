# Check code_to_run inputs ----
validateCdmArgument(cdm = cdm, requiredTables = c(
  "person", "observation_period", "condition_occurrence",
  "drug_exposure", "measurement", "concept"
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
  #  measurementDiagnostics = TRUE,
  #  measurementDiagnosticsSample = 20000
  ),
  cohortDiagnostics = NULL,
  populationDiagnostics = NULL,
  stagingDirectory = here(
    "Results", "IncrementalResults", "psa_outcomes"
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
    cohortCodeUse = FALSE,
 #   measurementDiagnostics = TRUE,
 #   measurementDiagnosticsSample = 20000
  ),
  cohortDiagnostics = NULL,
  populationDiagnostics = NULL,
  stagingDirectory = here(
    "Results", "IncrementalResults", "comorbidities_drugs"
  )
)


# Blood test measurement diagnostics ----

logMessage("Running blood test measurement diagnostics")

# Import blood test abnormality codelists
codelist_blood_tests <- CodelistGenerator::importCodelist(
  type = "csv",
  path = here(
    "Codelist",
    "outcomes",
    "blood_test_abnormalities"
  ),
  recursive = FALSE
)

# Get names of blood test outcomes
blood_test_cohorts <- omopgenerics::toSnakeCase(
  names(codelist_blood_tests)
)

# Check cohort names
available_cohorts <- omopgenerics::cohortSet(
  cdm$phenotype_diagnostics_all
)$cohort_name

missing_cohorts <- setdiff(
  blood_test_cohorts,
  available_cohorts
)

if (length(missing_cohorts) > 0) {
  stop(
    "Blood test cohorts not found: ",
    paste(missing_cohorts, collapse = ", ")
  )
}

# Run measurement diagnostics
results_blood_measurements <- PhenotypeR::phenotypeDiagnostics(
  cohort = cdm$phenotype_diagnostics_all,
  databaseDiagnostics = NULL,
  codelistDiagnostics = list(
    cohortId = blood_test_cohorts,
    achillesCodeUse = FALSE,
    orphanCodeUse = FALSE,
    cohortCodeUse = FALSE,
    drugDiagnostics = FALSE,
    measurementDiagnostics = TRUE,
    measurementDiagnosticsSample = 20000
  ),
  cohortDiagnostics = NULL,
  populationDiagnostics = NULL,
  stagingDirectory = here(
    "Results",
    "IncrementalResults",
    "blood_test_measurements"
  )
)


# Export results ----

results <- bind(
  results_psa_outcomes |>
    filterSettings(
      result_type != "summarise_log_file"
    ),

  results_comorbidities_drugs |>
    filterSettings(
      result_type != "summarise_log_file"
    ),

  results_blood_measurements |>
    filterSettings(
      result_type != "summarise_log_file"
    )
)

exportSummarisedResult(
  results,
  minCellCount = minCellCount,
  fileName = "phenotyper_psa_drug_safety_{cdm_name}_{date}.csv",
  path = here("Results")
)

cli::cli_alert_success("Study finished")
