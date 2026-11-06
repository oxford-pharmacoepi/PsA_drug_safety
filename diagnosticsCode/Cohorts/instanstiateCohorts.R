
# Import PsA codelist ----
codelist_psa <- CodelistGenerator::importCodelist(
  type = "csv",
  path = here("Codelist"),
  recursive = FALSE
)

# Import drug codelists ----
codelist_drugs <- CodelistGenerator::importCodelist(
  type = "csv",
  path = here("Codelist", "drugs"),
  recursive = FALSE
)

# Import outcome and comorbidity codelists ----

codelist_outcomes <- CodelistGenerator::importCodelist(
  type = "csv",
  path = here("Codelist", "outcomes"),
  recursive = TRUE
)

codelist_comorbidities <- CodelistGenerator::importCodelist(
  type = "csv",
  path = here("Codelist", "comorbidities"),
  recursive = TRUE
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
