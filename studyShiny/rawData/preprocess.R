# shiny is prepared to work with this resultList:
resultList <- list(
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
  summarise_characteristics_matched = list(result_type = "summarise_characteristics", table_name = "tte_study_matched")
)

source(file.path(getwd(), "functions.R"))
csv_files <- list.files(path = file.path(getwd(), "rawData"), pattern = "\\.csv$", full.names = TRUE)
result <- purrr::map(csv_files, \(csv_file){
  if(grepl("results_CPRD Gold_2026_08_06.csv", csv_file)) {
  omopgenerics::importSummarisedResult(csv_file) |>
      omopgenerics::filterSettings(result_type != "summarise_discontinuation_as_survival")
  }
  else{
    omopgenerics::importSummarisedResult(csv_file) |>
      omopgenerics::filterSettings(result_type != "summarise_log_file")
  }

}) |> omopgenerics::bind()
data <- prepareResult(result, resultList)
values <- getValues(result, resultList)

# edit choices and values of interest
choices <- values
selected <- getSelected(values)

save(data, choices, selected, values, file = file.path(getwd(), "data", "studyData.RData"))

rm(result, values, choices, selected, resultList, data)
