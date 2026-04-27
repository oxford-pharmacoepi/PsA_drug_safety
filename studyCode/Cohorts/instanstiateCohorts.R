logMessage(message = "Instantiate cohorts")

codelist <- importCodelist(type="csv", path=here("Codelist"))
# concept cohorts -----
cdm$csdmards <- conceptCohort(cdm=cdm, 
                              conceptSet = codelist[c("hydroxychloroquine", 
                                                      "leflunomide", 
                                                      "methotrexate", 
                                                      "sulfasalazine")], 
                              exit = "event_start_date",
                              name = "csdmards")

cdm$psa <- conceptCohort(cdm=cdm,
                         conceptSet = codelist["psa_specific"], 
                         name = "psa") |>
  requireIsFirstEntry(name = "psa") |> 
  exitAtObservationEnd()


# csdmard specific cohorts -----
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
                     name = "hydroxychloroquine")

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
                     name = "leflunomide")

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
                     name = "methotrexate")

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
                     name = "sulfasalazine")

cdm <- bind(cdm$hydroxychloroquine,
            cdm$leflunomide,
            cdm$methotrexate, 
            cdm$sulfasalazine, 
            name = "csdmard_study")

# any csdmard cohort -----
cdm$csdmard_study <- cdm$csdmard_study |> 
  unionCohorts(cohortName = "any_csdmard",
               keepOriginalCohorts = TRUE, 
               name = "csdmard_study")

# psa_csdmard  -----
# patients in psa who are in one of the dmard cohorts
cdm$psa_csdmard <- cdm$psa |> 
  requireCohortIntersect(targetCohortTable = "csdmard_study", 
                         targetCohortId = "any_csdmard",
                         window = c(-Inf, Inf), 
                         intersections = c(1, Inf), 
                         name = "psa_csdmard") |> 
  renameCohort("psa_csdmard")


# single study cohort table -----
cdm <- bind(cdm$csdmard_study, 
            cdm$psa, 
            cdm$psa_csdmard, 
            name = "study_cohorts")
