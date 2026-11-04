
codelist <- importCodelist(type="csv", path=here("Codelist"))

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


# concept cohorts -----
logMessage(message = " -- csdmards concept cohort")
cdm$csdmards <- conceptCohort(cdm=cdm,
                              conceptSet = codelist[c("hydroxychloroquine",
                                                      "leflunomide",
                                                      "methotrexate",
                                                      "sulfasalazine")],
                              exit = "event_start_date",
                              name = "csdmards")

logMessage(message = " -- psa concept cohort")
cdm$psa <- conceptCohort(cdm=cdm,
                         conceptSet = codelist["psa_specific"],
                         name = "psa") |>
  requireIsFirstEntry(name = "psa") |>
  exitAtObservationEnd()

# csdmard specific cohorts -----
logMessage(message = " -- hydroxychloroquine cohort")
cdm$hydroxychloroquine <- cdm$csdmards |>
  subsetCohorts(cohortId = "hydroxychloroquine",
                name = "hydroxychloroquine") |>
  requireIsFirstEntry(name = "hydroxychloroquine")  |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, 0),
                         intersections = c(0,0),
                         targetCohortId = c("leflunomide",
                                            "methotrexate",
                                            "sulfasalazine"),
                         name = "hydroxychloroquine") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-180, 0),
                         intersections = c(1, Inf),
                         name = "hydroxychloroquine") |>
  requireInDateRange(dateRange = study_period,
                     name = "hydroxychloroquine") |>
  requirePriorObservation(365)

logMessage(message = " -- leflunomide cohort")
cdm$leflunomide <- cdm$csdmards |>
  subsetCohorts(cohortId = "leflunomide",
                name = "leflunomide") |>
  requireIsFirstEntry(name = "leflunomide")  |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, 0),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "methotrexate",
                                            "sulfasalazine"),
                         name = "leflunomide") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-180, 0),
                         intersections = c(1, Inf),
                         name = "leflunomide") |>
  requireInDateRange(dateRange = study_period,
                     name = "leflunomide") |>
  requirePriorObservation(365)

logMessage(message = " -- methotrexate cohort")
cdm$methotrexate <- cdm$csdmards |>
  subsetCohorts(cohortId = "methotrexate",
                name = "methotrexate") |>
  requireIsFirstEntry(name = "methotrexate")  |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, 0),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "leflunomide",
                                            "sulfasalazine"),
                         name = "methotrexate") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-180, 0),
                         intersections = c(1, Inf),
                         name = "methotrexate") |>
  requireInDateRange(dateRange = study_period,
                     name = "methotrexate") |>
  requirePriorObservation(365)

logMessage(message = " -- sulfasalazine cohort")
cdm$sulfasalazine <- cdm$csdmards |>
  subsetCohorts(cohortId = "sulfasalazine",
                name = "sulfasalazine") |>
  requireIsFirstEntry(name = "sulfasalazine")  |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, 0),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "leflunomide",
                                            "methotrexate"),
                         name = "sulfasalazine") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-180, 0),
                         intersections = c(1, Inf),
                         name = "sulfasalazine") |>
  requireInDateRange(dateRange = study_period,
                     name = "sulfasalazine") |>
  requirePriorObservation(365)

logMessage(message = " -- bind csdmard cohorts")
cdm <- bind(cdm$hydroxychloroquine,
            cdm$leflunomide,
            cdm$methotrexate,
            cdm$sulfasalazine,
            name = "csdmard_study")

# any csdmard cohort -----
logMessage(message = " -- any csdmard cohort")
cdm$csdmard_study_cohorts <- cdm$csdmard_study |>
  unionCohorts(cohortName = "any_csdmard",
               keepOriginalCohorts = TRUE,
               name = "csdmard_study_cohorts")

attr(cdm$csdmard_study_cohorts, "cohort_codelist") <- attr(cdm$csdmard_study_cohorts, "cohort_codelist") |>
  dplyr::filter(codelist_type == "index event")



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
  cdm$hydroxychloroquine,
  cdm$leflunomide,
  cdm$methotrexate,
  cdm$sulfasalazine,
  cdm$phenotype_outcomes,
  cdm$phenotype_comorbidities,
  name = "phenotype_diagnostics_all"
)
