# Check code_to_run inputs ----
validateCdmArgument(cdm = cdm, requiredTables = c(
  "person", "observation_period", "condition_occurrence", "drug_exposure", 
  "concept"
))
assertNumeric(minCellCount, length = 1)

# Create a log file ----
createLogFile(logFile = here("Results", "log_{date}_{time}"))
logMessage("LOG CREATED")

# Source functions -----
source(here("Analyses", "functions.R"))

# Initialise list to store results as we go -----
results <- list()

# CDM summary -----
logMessage("Extract snapshot")
results[["snapshot"]] <- summariseOmopSnapshot(cdm)

logMessage("Summarise observation period")
results[["obs_period"]] <- summariseObservationPeriod(cdm)

# Instantiate study cohorts ----
logMessage("Instantiating study cohorts")
source(here("Cohorts", "instantiate_cohorts.R"))

# Run analyses ----
logMessage("START ANALYSES")


logMessage("ANALYSES FINISHED")

# Finish ----
logMessage("Bind results")
results <- bind(results)

exportSummarisedResult(
  results,
  minCellCount = minCellCount,
  fileName = "results_{cdm_name}_{date}.csv",
  path = here("Results")
)

cli::cli_alert_success("Study finished")