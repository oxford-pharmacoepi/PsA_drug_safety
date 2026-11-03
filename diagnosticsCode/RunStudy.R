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

# NOTE:
# Outcome and comorbidity cohorts were previously generated
# in CPRD Aurum and are recovered here to avoid regeneration.
# This workflow currently depends on these saved database tables.
# ============================================================
# Recover existing outcome and comorbidity cohorts
# CPRD Aurum
# ============================================================

recoverPhenotypeCohort <- function(cdm, cohort_name) {

  con <- CDMConnector::cdmCon(cdm)

  table_name <- paste0("av_", cohort_name)

  cohort_table <- dplyr::tbl(
    con,
    dbplyr::in_schema("results", table_name)
  )

  cohort_set <- dplyr::tbl(
    con,
    dbplyr::in_schema("results", paste0(table_name, "_set"))
  ) |>
    dplyr::collect()

  cohort_attrition <- dplyr::tbl(
    con,
    dbplyr::in_schema("results", paste0(table_name, "_attrition"))
  ) |>
    dplyr::collect()

  cohort_codelist <- dplyr::tbl(
    con,
    dbplyr::in_schema("results", paste0(table_name, "_codelist"))
  ) |>
    dplyr::collect()

  cohort_cdm <- omopgenerics::newCdmTable(
    table = cohort_table,
    src = omopgenerics::cdmSource(cdm),
    name = cohort_name
  )

  cdm[[cohort_name]] <- cohort_cdm

  cdm[[cohort_name]] <- omopgenerics::newCohortTable(
    table = cdm[[cohort_name]],
    cohortSetRef = cohort_set,
    cohortAttritionRef = cohort_attrition,
    cohortCodelistRef = cohort_codelist
  )

  cdm
}

# Recover previously generated phenotypes
cdm <- recoverPhenotypeCohort(
  cdm, "phenotype_outcomes"
)

cdm <- recoverPhenotypeCohort(
  cdm, "phenotype_comorbidities"
)

stopifnot(
  inherits(cdm$phenotype_outcomes, "cohort_table"),
  inherits(cdm$phenotype_comorbidities, "cohort_table"),
  nrow(omopgenerics::settings(cdm$phenotype_outcomes)) == 23,
  nrow(omopgenerics::settings(cdm$phenotype_comorbidities)) == 27
)

# ============================================================
# Combine diagnostic phenotypes
# ============================================================

logMessage("Combine diagnostic cohorts")

# Check required cohort tables
required_tables <- c(
  "psa",
  "hydroxychloroquine",
  "leflunomide",
  "methotrexate",
  "sulfasalazine",
  "phenotype_outcomes",
  "phenotype_comorbidities"
)

stopifnot(
  all(required_tables %in% names(cdm))
)

# Check cohort names are unique
diagnostic_names <- unlist(lapply(
  required_tables,
  function(nm) {
    omopgenerics::settings(cdm[[nm]])$cohort_name
  }
))

stopifnot(
  !anyDuplicated(diagnostic_names)
)


# Check number of phenotype definitions
cohort_definition_counts <- sapply(
  required_tables,
  function(nm) {
    nrow(omopgenerics::settings(cdm[[nm]]))
  }
)

print(cohort_definition_counts)

stopifnot(
  sum(cohort_definition_counts) == 55
)


# Combine cohorts
cdm <- omopgenerics::bind(
  cdm$psa,
  cdm$hydroxychloroquine,
  cdm$leflunomide,
  cdm$methotrexate,
  cdm$sulfasalazine,
  cdm$phenotype_outcomes,
  cdm$phenotype_comorbidities,
  name = "phenotype_diagnostics_all"
)

# Validate combined definitions
stopifnot(
  nrow(
    omopgenerics::settings(
      cdm$phenotype_diagnostics_all
    )
  ) == 55
)



# ============================================================
# Run combined PhenotypeR diagnostics
# ============================================================

logMessage("Run PhenotypeR")

results_phenotyper <- PhenotypeR::phenotypeDiagnostics(
  cohort = cdm$phenotype_diagnostics_all,

  databaseDiagnostics = list(),

  codelistDiagnostics = list(
    orphanCodeUse = FALSE
  ),

  cohortDiagnostics = list(),

  populationDiagnostics = list(),

  stagingDirectory = here(
    "Results", "IncrementalResults"
  )
)


# Export results ----
exportSummarisedResult(
  results_phenotyper,
  minCellCount = minCellCount,
  fileName = "results_{cdm_name}_{date}.csv",
  path = here("Results")
)

cli::cli_alert_success("Study finished")
