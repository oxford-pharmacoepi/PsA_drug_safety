chars_cols <- colnames(chars)
chars_cols <- chars_cols[chars_cols!="switch_drug"]
x <- long_data |>
  select("y", "person_id", "age", "sex", all_of(selectedLassoFeatures_original), any_of(chars_cols)) |>
  mutate(cohort_name = if_else(.data$y == 1, "methotrexate", "sulfasalazine" ))


col_classes <- sapply(x|> select(-any_of(c("person_id", "y", "cohort_name"))), function(col) {
  if (is.logical(col)) {
    "binary"
  } else if (is.numeric(col)) {
    if (length(unique(na.omit(col))) <= 2 && all(na.omit(col) %in% c(0, 1))) {
      "binary"       # dummy-coded 0/1 indicator
    } else {
      "numeric"       # continuous or count variable
    }
  } else if (is.factor(col) || is.character(col)) {
    "categorical"     # always categorical, regardless of number of levels
  } else {
    "other"
  }
})


binary <- names(col_classes[col_classes == "binary"])
categorical <- names(col_classes[col_classes == "categorical"])
numeric <- names(col_classes[col_classes == "numeric"])
notAdjusted <- smdBinary(x, variables = binary) |>
      bind_rows(smdCategorical(x, variables = categorical)) |>
      bind_rows(smdNumeric(x, variables = numeric)) |>
      mutate(type = "crude")

x <- x |>
      inner_join(
        matched_data |>
          select("person_id"),
        by = "person_id"
      )

adjusted <- smdBinary(x, binary) |>
      bind_rows(smdCategorical(x, categorical)) |>
      bind_rows(smdNumeric(x, numeric)) |>
      mutate(type = "matched")

results[["smd"]] <- notAdjusted |>
  union_all(adjusted) |>
  left_join(
    covariatesNames |>
      rename(variable_name = "covariate"),
    by = "variable_name"
  ) |>
  mutate(
    variable_name = coalesce(concept_name, variable_name),
    variable_level = coalesce(window, variable_level)
  ) |>
  select(!c("concept_name", "window")) |>
  mutate(
    reference = "sulfasalazine",
    comparator = "methotrexate",
    cdm_name = cdmName(cdm),
    result_type = "smd",
    package_name = pkg_name,
    package_version = pkg_version
    ) |>
  transformToSummarisedResult(
        group = c("reference", "comparator"),
        strata = "type",
        estimates = c("smd", "asmd"),
        settings = c("result_type", "package_name", "package_version")
      )
