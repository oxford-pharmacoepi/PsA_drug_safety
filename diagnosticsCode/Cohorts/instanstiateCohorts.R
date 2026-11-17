
# Import PsA codelist ----
codelist_psa <- omopgenerics::importCodelist(
  type = "csv",
  path = here("Codelist")
)



# Import outcome codelists ----

outcome_dirs <- unique(c(
  here("Codelist", "outcomes"),
  list.dirs(
    here("Codelist", "outcomes"),
    recursive = TRUE,
    full.names = TRUE
  )
))

# Only use folders containing CSV files
outcome_dirs <- outcome_dirs[
  vapply(
    outcome_dirs,
    function(folder) {
      length(list.files(
        folder,
        pattern = "\\.csv$",
        ignore.case = TRUE
      )) > 0
    },
    logical(1)
  )
]

# Import all outcome codelists
codelist_outcomes <- do.call(
  c,
  lapply(outcome_dirs, function(folder) {
    omopgenerics::importCodelist(
      type = "csv",
      path = folder
    )
  })
)







# Import comorbidity codelists ----

comorbidity_dirs <- unique(c(
  here("Codelist", "comorbidities"),
  list.dirs(
    here("Codelist", "comorbidities"),
    recursive = TRUE,
    full.names = TRUE
  )
))

# Only use folders containing CSV files
comorbidity_dirs <- comorbidity_dirs[
  vapply(
    comorbidity_dirs,
    function(folder) {
      length(list.files(
        folder,
        pattern = "\\.csv$",
        ignore.case = TRUE
      )) > 0
    },
    logical(1)
  )
]

# Import all comorbidity codelists
codelist_comorbidities <- do.call(
  c,
  lapply(comorbidity_dirs, function(folder) {
    omopgenerics::importCodelist(
      type = "csv",
      path = folder
    )
  })
)




# csDMARD concept cohorts ----
logMessage(message = " -- csdmards concept cohort")
cdm$csdmards <- conceptCohort(cdm=cdm,
                              conceptSet = codelist_drugs,
                              exit = "event_start_date",
                              name = "csdmards"
) |>
  requireInDateRange(dateRange = study_period)


# PsA concept cohorts ----
logMessage(message = " -- psa concept cohort")
cdm$psa <- conceptCohort(cdm=cdm,
                         conceptSet = codelist_psa["psa_specific"],
                         name = "psa") |>
  requireIsFirstEntry(name = "psa") |>
  exitAtObservationEnd()


# Outcome cohorts ----
cdm$phenotype_outcomes <- conceptCohort(
  cdm = cdm,
  conceptSet = codelist_outcomes,
  name = "phenotype_outcomes"
) |>
  requireInDateRange(dateRange = study_period)

# Comorbidity cohorts ----
cdm$phenotype_comorbidities <- conceptCohort(
  cdm = cdm,
  conceptSet = codelist_comorbidities,
  name = "phenotype_comorbidities"
) |>
  requireInDateRange(dateRange = study_period)


# Combine phenotype cohorts for diagnostics ----

cdm <- omopgenerics::bind(
  cdm$psa,
  cdm$csdmards,
  cdm$phenotype_outcomes,
  cdm$phenotype_comorbidities,
  name = "phenotype_diagnostics_all"
)
