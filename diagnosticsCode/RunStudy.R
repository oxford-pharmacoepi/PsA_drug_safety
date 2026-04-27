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

# Run phenotyper ----
logMessage("Run PhenotypeR")
results_phenotyper <- phenotypeDiagnostics(
  cdm$csdmard_study_cohorts,
  databaseDiagnostics = list(),
  codelistDiagnostics = list(cohortId =  c("hydroxychloroquine",
                                           "leflunomide",
                                           "methotrexate",
                                           "sulfasalazine"),
                             orphanCodeUse = FALSE),
  cohortDiagnostics = list(),
  populationDiagnostics = list(),
  stagingDirectory = here("Results", "IncrementalResults")
)

# Export results ----
exportSummarisedResult(
  results_phenotyper,
  minCellCount = minCellCount,
  fileName = "results_{cdm_name}_{date}.csv",
  path = here("Results")
)

cli::cli_alert_success("Study finished")
