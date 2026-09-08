#Write code for characterisation of cohort- for how long they stay in the cohort

results <- list()

#Attrition: When patients have been excluded
cohort_names <- settings(cdm$csdmard_study_cohorts ) |> pull(cohort_name)
new_names <- paste0(cohort_names, "_6_months")
cdm$csdmard_study_cohorts_6_months <-  cdm$csdmard_study_cohorts |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-365, 0),
                         targetEndDate = NULL,
                         intersections = c(1, Inf),
                         name = "csdmard_study_cohorts_6_months")  |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-180, 0),
                         targetEndDate = NULL,
                         intersections = c(1, Inf),
                         name = "csdmard_study_cohorts_6_months") |>
  renameCohort(cohortId = cohort_names, newCohortName = new_names)

results[["attrition_psa"]] <- summariseCohortAttrition(cdm$csdmard_study_cohorts_6_months)

results[["attrition"]] <- summariseCohortAttrition(cdm$csdmard_study_cohorts)



results[["overlap"]] <- summariseCohortOverlap(cdm$csdmard_study_cohorts)

results[["char_baseline"]] <- cohortCharacterisation(cdm$csdmard_study_cohorts)


cdm$nco_find <- cdm$csdmard_study_cohorts |>
  unionCohorts(cohortId = c("methotrexate", "sulfasalazine"), name = "nco_find" ) |>
  requireIsFirstEntry()

# omopgenerics::logMessage(message = "Get candidate NCO")
#
# res <- CohortCharacteristics::summariseLargeScaleCharacteristics(cdm$nco_find,
#                                                                  window = list(c(0, 730)),
#                                                                  eventInWindow = "condition_occurrence",
#                                                                  indexDate = "cohort_start_date",
#                                                                  minimumFrequency = 0.005
# )
#
# set <- omopgenerics::settings(res) |>
#   dplyr::mutate(analysis = "nco_candidates")
# results[["lsc"]] <- res |>
#   omopgenerics::tidy() |>
#   dplyr::arrange(.data$count) |>
#   dplyr::slice_head(n = 200) |>
#   omopgenerics::transformToSummarisedResult(
#     group = "cohort_name",
#     additional = "concept_id",
#     estimates = c("count", "percentage")
#   ) |>
#   omopgenerics::newSummarisedResult(settings = set)
#



