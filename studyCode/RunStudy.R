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
source(here("Cohorts", "instantiate_cohorts.R"))
results <- list()
logMessage("Run PhenotypeR")

results$phenotyper <- phenotypeDiagnostics(
  cdm$study_cohorts,
  databaseDiagnostics = NULL,
  populationDiagnostics = NULL,
  stagingDirectory = here("Results", "IncrementalResults")
)

results <- results |>
  bind()
exportSummarisedResult(
  results,
  minCellCount = minCellCount,
  fileName = "results_{cdm_name}_{date}.csv",
  path = here("Results")
)

cli::cli_alert_success("Study finished")