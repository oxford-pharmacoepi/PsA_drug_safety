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


#AV cohort characteristics (aka table 1)

# table one for comorbidities
results[["tableone"]] <-
  cdm$csdmard_study_cohorts |>
  CohortCharacteristics::summariseCharacteristics(
    strata = list("year_group", "country"),
    ageGroup = list(
      "18-19" = c(18, 19),
      "20-29" = c(20, 29),
      "30-39" = c(30, 39),
      "40-49" = c(40, 49),
      "50-59" = c(50, 59),
      "60-69" = c(60, 69),
      "70-79" = c(70, 79),
      "80-89" = c(80, 89),
      "90-150" = c(90, 150)
    ),
    cohortIntersectFlag = list(
      "Comorbidities (anytime prior)" = list(targetCohortTable = "com_cohort", #com_cohort = instanciated tables with your comorbidities
                                             window = list(c(-Inf, 0)),
                                             targetEndDate = NULL),
      "Route" = list(targetCohortTable = "csdmard_by_route",
                     window = c(0, 0)
                     )
    ),
    cohortIntersectDays = list(
      "Days from first diagnosis of PsA" = list(targetCohortTable = "psa",
                                                window = list(c(-Inf, 0))

    )
  ),
  otherVariables = c("townsend", "race", "smoking_status", "alcol_consumption_status", "country","bmi", "bmi_category")
  )



