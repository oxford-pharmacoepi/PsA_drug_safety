#Write code for characterisation of cohort- for how long they stay in the cohort

results <- list()

#Attrition: When patients have been excluded
results[["attrition"]] <- summariseCohortAttrition(cdm$csdmards)



results[["overlap"]] <- summariseCohortOverlap(cdm$csdmards)

results[["chars"]] <- summariseCharacteristics(cdm$CohortCharacteristics::tableCharacteristics(results["chars"]))



#AV cohort characteristics (aka table 1)

# table one for comorbidities
results[["tableone"]] <-
  cdm$csdmards |> # cdm[[csdmards]] |>
  CohortCharacteristics::summariseCharacteristics(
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
                                             targetEndDate = NULL)
    )
  )


