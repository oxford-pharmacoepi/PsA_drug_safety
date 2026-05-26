library(here)
library(dplyr)
library(readr)
library(purrr)

# List all CSVs in the folder
files <- list.files(
  path = here("Codelist", "Source"),
  pattern = "\\.csv$",
  full.names = TRUE
)
map(files, function(f) {
  file_name <- tools::file_path_sans_ext(basename(f))
  print(file_name)
  x <- list(read_csv(f) %>%
    filter(.data[[file_name]] == T) |>
    pull(concept_id))
  names(x) <- file_name
    omopgenerics::exportCodelist(x, path = here::here("Codelist"), type = "csv")
})
