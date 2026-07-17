

library(here)
library(readxl)
library(purrr)
library(writexl)

file_path <- here("codelist", "Source", "Read_codes_infections_CPRD_study.xlsx")

# get all sheet names
sheet_names <- excel_sheets(file_path)

# read every sheet into a named list of data frames
all_sheets <- map(sheet_names, ~ read_excel(file_path, sheet = .x))
names(all_sheets) <- sheet_names

concepts <- cdm$concept |>
  dplyr::collect() |>
  dplyr::select(concept_id, concept_name, concept_code)
relationship <- cdm$concept_relationship |>
  dplyr::filter(relationship_id == "Maps to") |>
  dplyr::select("source_concept_id" = "concept_id_1", "concept_id" = "concept_id_2") |>
  dplyr::collect()
for (sh in sheet_names) {
  all_sheets[[sh]] <- all_sheets[[sh]] |>
    dplyr::left_join(concepts, by = c("Read code" = "concept_code")) |>
    dplyr::rename("source_concept_id" = "concept_id", "source_concept_name" = "concept_name") |>
    dplyr::left_join(relationship , by = c("source_concept_id")) |>
    dplyr::left_join(concepts |>
                       dplyr::select(-concept_code), by = c("concept_id"))
}




# save everything back to Excel (each list element -> its own sheet)
output_path <- here("codelist", "Source", "infections_read_standard.xlsx")
write_xlsx(all_sheets, path = output_path)
