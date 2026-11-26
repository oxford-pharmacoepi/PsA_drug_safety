
# Baseline cohort characterisation ----



  # Cohort attrition ----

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


