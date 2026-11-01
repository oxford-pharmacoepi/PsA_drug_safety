
# Check codeToRun inputs ----
omopgenerics::validateCdmArgument(cdm,
                                  requiredTables = c("person",
                                                     "observation_period",
                                                     "condition_occurrence",
                                                     "drug_exposure",
                                                     "concept"))
omopgenerics::assertNumeric(min_cell_count)

# Create a log file ----
createLogFile(logFile = tempfile(pattern = "log_{date}_{time}"))
logMessage("LOG CREATED")

# Define analysis settings -----
study_period <- as.Date(c("2000-01-01", NA))

pkg_version <- "0.0.1"
pkg_name <- "PsA_drug_safety"

# Initialise list to store results as we go -----
results <- list()

# CDM modifications -----
# CDM summary -----
results[["snapshot"]] <- summariseOmopSnapshot(cdm)
results[["obs_period"]] <- summariseObservationPeriod(cdm$observation_period)

# Shared helper functions ----
source(here("analyses", "functions.R"))

# Instantiate study cohorts ----
logMessage("Instantiating study cohorts")
source(here("cohorts", "instantiateCohorts.R"))
logMessage("Study cohorts instantiated")

# Run analyses ----
logMessage("Run study analyses")
source(here("analyses", "cohortCharacteristics.R"))
#source(here("analyses", "cohortSurvival.R"))
source(here("analyses", "drugUtilisation.R"))

logMessage("Extract features")
source(here("analyses", "featureExtraction.R"))

logMessage("Match cohorts")
source(here("analyses", "matching.R"))


# ------------------------------------------------------------
# Attach existing blood-test monitoring cohort
# CPRD GOLD
# ------------------------------------------------------------

logMessage("Attach blood-test monitoring cohort")

con <- CDMConnector::cdmCon(cdm)

stopifnot(
  DBI::dbExistsTable(
    con,
    DBI::Id(
      schema = "results",
      table = "av_av_blood_test_monitoring"
    )
  )
)

monitoring_table <- dplyr::tbl(
  con,
  dbplyr::in_schema(
    "results",
    "av_av_blood_test_monitoring"
  )
)

monitoring_cdm_table <- omopgenerics::newCdmTable(
  table = monitoring_table,
  src = omopgenerics::cdmSource(cdm),
  name = "blood_test_monitoring"
)

cdm[["blood_test_monitoring"]] <- monitoring_cdm_table

blood_test_cohort_set <- tibble::tibble(
  cohort_definition_id = c(1L, 2L, 3L),
  cohort_name = c(
    "fbc",
    "lft",
    "any_blood_test"
  )
)

cdm$blood_test_monitoring <- omopgenerics::newCohortTable(
  table = cdm$blood_test_monitoring,
  cohortSetRef = blood_test_cohort_set,
  cohortAttritionRef = NULL,
  cohortCodelistRef = NULL
)

# Post-index blood-test monitoring characterisation
logMessage("Characterise blood-test monitoring")

monitoring_only <- TRUE


tryCatch(
  source(here("analyses", "cohortCharacteristics.R")),
  finally = {
    if (exists("monitoring_only")) {
      rm(monitoring_only)
    }
  }
)

logMessage("Evaluate confounding")
source(here("analyses", "confounding.R"))

logMessage("Analyse follow up")
source(here("analyses", "followUp.R"))

# Previous descriptive blood-test monitoring analysis, replaced by cohortIntersectCount approach
#logMessage("Analyse blood-test monitoring")
#source(here("analyses", "bloodTestMonitoring.R"))

logMessage("Instantiating outcome cohorts")
source(here("cohorts", "outcomeCohorts.R"))

logMessage("Create outcome-specific populations")
source(here("analyses", "outcomePopulations.R"))

logMessage("Diagnostics outcome cohorts")
# source(here("analyses", "diagnostics.R"))

logMessage("NCO analysis")
source(here("analyses", "ncoEventCounts.R"))
logMessage("Analyses finished")

# Capture log file ----
results[["log"]] <- summariseLogFile(cdmName = omopgenerics::cdmName(cdm))

# Finish ----
results <- results |>
  vctrs::list_drop_empty() |>
  omopgenerics::bind()
exportSummarisedResult(results,
                       minCellCount = min_cell_count,
                       fileName = "results_{cdm_name}_{date}.csv",
                       path = here("Results"))

cli::cli_alert_success("Study finished")
