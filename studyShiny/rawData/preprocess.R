# shiny is prepared to work with this resultList:
resultList <- list(
  summarise_cohort_overlap = list(result_type = "summarise_cohort_overlap"),
  summarise_cohort_attrition = list(result_type = "summarise_cohort_attrition"),
  summarise_characteristics = list(result_type = "summarise_characteristics"),
  summarise_drug_utilisation = list(result_type = "summarise_drug_utilisation"),
  summarise_discontinuation_as_survival = list(result_type = "summarise_discontinuation_as_survival")
)

source(file.path(getwd(), "functions.R"))

result <- omopgenerics::importSummarisedResult(file.path(getwd(), "rawData"))
data <- prepareResult(result, resultList)

data$summarise_drug_utilisation <- data$summarise_drug_utilisation  |>
  dplyr:: mutate(
    estimate_value = if_else(
      .data$group_level == "methotrexate" & 
        .data$estimate_type == "numeric" & 
        .data$variable_name == "Initial daily dose milligram",
      as.character(as.numeric(.data$estimate_value) * 7),
      .data$estimate_value
    ), 
    variable_name = if_else(.data$variable_name == "Initial daily dose milligram", "Initial dose milligram", .data$variable_name)
  )
  

values <- getValues(result, resultList)

values$summarise_drug_utilisation_variable_name <- c("cumulative dose milligram", "cumulative quantity", "initial dose milligram", "initial quantity", "number records", "number subjects" )
# edit choices and values of interest
choices <- values
selected <- getSelected(values)

save(data, choices, selected, values, file = file.path(getwd(), "data", "studyData.RData"))

rm(result, values, choices, selected, resultList, data)
