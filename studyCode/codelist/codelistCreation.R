cdm <- omock::mockCdmFromDataset(datasetName = "empty_cdm_5.4")

library(here)
library(readxl)
library(purrr)

file_path <- here("codelist", "Source", "Read_codes_infections_CPRD_study.xlsx")

# get all sheet names
sheet_names <- excel_sheets(file_path)

# read every sheet into a named list of data frames
all_sheets <- map(sheet_names, ~ read_excel(file_path, sheet = .x))
names(all_sheets) <- sheet_names

concepts <- cdm$concept |>
  dplyr::collect() |>
  dplyr::select(concept_id, concept_name, concept_code)
for (sh in sheet_names) {
  all_sheets[[sh]] <- all_sheets[[sh]] |>
    dplyr::left_join(concepts, by = c("Read code" = "concept_code"))
}

# save everything back to Excel (each list element -> its own sheet)
output_path <- here("codelist", "Source", "Read_codes_infections_CPRD_study_joined.xlsx")
write_xlsx(all_sheets, path = output_path)
