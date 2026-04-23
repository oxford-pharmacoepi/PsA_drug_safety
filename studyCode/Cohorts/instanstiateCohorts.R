logMessage(message = "Instantiate cohorts")

codelist <- importCodelist(type="csv", path=here("Codelist"))


cdm$psa <- conceptCohort(cdm=cdm,
                         conceptSet = codelist["psa_specific"], 
                         name = "psa"
                         ) |>
  requireIsFirstEntry()



cdm$csdmards <- conceptCohort(cdm=cdm, 
                              conceptSet = codelist[c("hydroxychloroquine", "leflunomide", "methotrexate", "sulfasalazine")], 
                              name = "csdmards") |>
  requireIsFirstEntry() |>
  requireInDateRange(dateRange = study_period) |>
  requireCohortIntersect(targetCohortTable = "psa", 
                         window = c(-180, 0), 
                         intersections = c(1, Inf))
  

cdm$hydroxychloroquine <- copyCohorts(cdm$csdmards, name = "hydroxychloroquine", n=1, cohortId = "hydroxychloroquine") |>
  requireCohortIntersect(targetCohortTable = "csdmards", 
                         targetCohortId = c("leflunomide", "methotrexate", "sulfasalazine"),
                         window = c(-Inf, 0), 
                         intersections = 0L)
  
  
cdm$leflunomide <- copyCohorts(cdm$csdmards, name = "leflunomide", n=1, cohortId = "leflunomide") |>
  requireCohortIntersect(targetCohortTable = "csdmards", 
                         targetCohortId = c("hydroxychloroquine", "methotrexate", "sulfasalazine"),
                         window = c(-Inf, 0), 
                         intersections = 0L)

cdm$methotrexate <- copyCohorts(cdm$csdmards, name = "methotrexate", n=1, cohortId = "methotrexate") |>
  requireCohortIntersect(targetCohortTable = "csdmards", 
                         targetCohortId = c("hydroxychloroquine", "leflunomide", "sulfasalazine"),
                         window = c(-Inf, 0), 
                         intersections = 0L)



cdm$sulfasalazine <- copyCohorts(cdm$csdmards, name = "sulfasalazine", n=1, cohortId = "sulfasalazine") |>
  requireCohortIntersect(targetCohortTable = "csdmards", 
                         targetCohortId = c("hydroxychloroquine", "leflunomide", "methotrexate"),
                         window = c(-Inf, 0), 
                         intersections = 0L)

cdm$csdmards <- cdm$csdmards |>
  group_by(.data$subject_id, .data$cohort_start_date) |>
  filter(n()==1) |>
  ungroup() |>
  recordCohortAttrition("Exclude subjects with multiple drugs on same day") |>
  unionCohorts(cohortName = "any_csdmards") |>
  requireIsFirstEntry()


cdm <- bind(cdm$csdmards, cdm$sulfasalazine, cdm$methotrexate, cdm$leflunomide, cdm$hydroxychloroquine, name = "study_cohorts")
