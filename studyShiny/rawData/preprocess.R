# shiny is prepared to work with this resultList:
resultList <- list(
  summarise_omop_snapshot = list(result_type = "summarise_omop_snapshot"),
  summarise_observation_period = list(result_type = "summarise_observation_period"),
  orphan_code_use = list(result_type = "orphan_code_use"),
  cohort_code_use = list(result_type = "cohort_code_use"),
  summarise_cohort_overlap = list(result_type = "summarise_cohort_overlap"),
  summarise_cohort_count = list(result_type = "summarise_cohort_count"),
  summarise_cohort_attrition = list(result_type = "summarise_cohort_attrition"),
  summarise_characteristics = list(result_type = "summarise_characteristics", table_name = "csdmard_study_cohorts"),
  summarise_large_scale_characteristics = list(result_type = "summarise_large_scale_characteristics"),
  summarise_drug_utilisation = list(result_type = "summarise_drug_utilisation"),
  summarise_log_file = list(result_type = "summarise_log_file"),
  summarise_discontinuation_as_survival = list(result_type = "summarise_discontinuation_as_survival"),
  coefficients = list(result_type = "coefficients"),
  distribution_ps = list(result_type = "distribution_ps"),
  smd = list(result_type = "smd"),
  summarise_characteristics_matched = list(result_type = "summarise_characteristics", table_name = "tte_study_matched"),
  outcome_incidence_2y = list(result_type = "outcome_incidence", follow_up = "2 years"),
  outcome_incidence_5y = list(result_type = "outcome_incidence", follow_up = "5 years")
)

source(file.path(getwd(), "functions.R"))
csv_files <- list.files(path = file.path(getwd(), "rawData"), pattern = "\\.csv$", full.names = TRUE)
result <- purrr::map(csv_files, \(csv_file){
  omopgenerics::importSummarisedResult(csv_file) 
}) |> omopgenerics::bind()
data <- prepareResult(result, resultList)
values <- getValues(result, resultList)

# edit choices and values of interest
choices <- values
selected <- getSelected(values)

save(data, choices, selected, values, file = file.path(getwd(), "data", "studyData.RData"))

rm(result, values, choices, selected, resultList, data)
