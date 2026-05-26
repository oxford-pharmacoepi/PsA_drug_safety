# shiny is prepared to work with this resultList:
resultList <- list(
  summarise_cohort_overlap = list(result_type = "summarise_cohort_overlap"),
  summarise_cohort_attrition = list(result_type = "summarise_cohort_attrition"),
  summarise_characteristics = list(result_type = "summarise_characteristics"),
  summarise_drug_utilisation = list(result_type = "summarise_drug_utilisation"),
  survival = list(result_type = c("survival_summary", "survival_estimates", "survival_events", "survival_attrition")),
  summarise_log_file = list(result_type = "summarise_log_file")
)

source(file.path(getwd(), "functions.R"))

result <- omopgenerics::importSummarisedResult(file.path(getwd(), "rawData"))
data <- prepareResult(result, resultList)
values <- getValues(result, resultList)

# edit choices and values of interest
choices <- values
selected <- getSelected(values)

save(data, choices, selected, values, file = file.path(getwd(), "data", "studyData.RData"))

rm(result, values, choices, selected, resultList, data)
