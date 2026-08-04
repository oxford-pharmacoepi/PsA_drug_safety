cohortCharacterisation <- function(cohort, exitReason = FALSE) {

  cohort <- cohort |> addCohortName()

  overlapCols <- setdiff(
    intersect(colnames(cohort), colnames(cdm$individuals_char)),
    c("subject_id", "cohort_name")
  )

  joined <- cohort |>
    left_join(
      cdm$individuals_char |> select(-any_of(overlapCols)),
      by = c("subject_id", "cohort_name")
    )

  variables <- colnames(joined)
  variables <- variables[!variables %in% c("subject_id", "cohort_definition_id", "cohort_start_date", "cohort_end_date", "cohort_name", "exit_reason"[!exitReason])]
  comorbs <- variables[grepl("minf_to_0",variables)]
  estimates <- rep(list(c("count", "percentage")), length(comorbs))
  names(estimates) <- comorbs
  joined |>
    summariseCharacteristics(
      strata = list("year_group", "country", c("year_group", "country")),
      cohortIntersectFlag = list(


        "Route" = list(targetCohortTable = "csdmard_by_route",
                       window = c(0, 0)
                       )

      ),
      tableIntersectCount = list(
        "GP visits [-365, 0]" =
          list(tableName = "visit_occurrence",
               window = c(-365, 0)
               )
      ),
      otherVariables = variables,
      estimates = estimates
    )
}

export_ps_density <- function(plot_data, bw = "nrd0", n = 256, kernel = "gaussian") {

  rng <- range(plot_data$propensity_score, na.rm = TRUE)  # common x-range

  dens_df <- lapply(split(plot_data, plot_data$y), function(df) {

    d <- stats::density(
      df$propensity_score,
      from = rng[1], to = rng[2],
      bw = bw, n = n, kernel = kernel, na.rm = TRUE
    )
    data.frame(
      cohort_name = as.character(df$cohort_name[1]),
      x = d$x,
      y = d$y
    )
  }) |> dplyr::bind_rows()

  return(dens_df)

}

smdBinary <- function(x, variables) {
  x |>
    select("cohort_name", all_of(variables)) |>
    pivot_longer(!"cohort_name") |>
    group_by(cohort_name, name) |>
    summarise(n = mean(value), .groups = "drop") |>
    mutate(cohort_name = paste0("percentage_", cohort_name)) |>
    pivot_wider(names_from = "cohort_name", values_from = "n") |>
    mutate(
      smd = if_else(
        percentage_methotrexate  == percentage_sulfasalazine                              ,
        0,
        (percentage_methotrexate  - percentage_sulfasalazine) / sqrt((percentage_methotrexate  * (1 - percentage_methotrexate ) + (percentage_sulfasalazine * (1 - percentage_sulfasalazine))) / 2)
      ),
      asmd = abs(smd),
      variable_level = NA_character_
    ) |>
    rename(variable_name = "name") |>
    select(-starts_with("percentage"))
}
smdNumeric <- function(x, variables) {
  x |>
    select("cohort_name", all_of(variables)) |>
    pivot_longer(!"cohort_name", values_transform = as.character) |>
    mutate(value = as.numeric(value)) |>
    group_by(cohort_name, name) |>
    summarise(mean = mean(value, na.rm = TRUE), var = var(value, na.rm = TRUE), .groups = "drop") |>
    pivot_longer(!c("cohort_name", "name"), names_to = "func") |>
    pivot_wider(names_from = c("func", "cohort_name"), values_from = "value") |>
    mutate(
      smd = (mean_methotrexate - mean_sulfasalazine) / sqrt(var_methotrexate + var_sulfasalazine),
      asmd = abs(smd),
      variable_level = NA_character_
    ) |>
    rename(variable_name = "name") |>
    select(-starts_with("mean"), -starts_with("var_"))
}
smdCategorical <- function(x, variables) {
  variables |>
    map(\(xv) {
      x |>
        select("cohort_name", "person_id", name = all_of(xv)) |>
        mutate(value = 1) |>
        pivot_wider() |>
        mutate(across(!c("cohort_name", "person_id"), \(x) coalesce(x, 0))) |>
        smdBinary(sort(unique(x[[xv]]))) |>
        select(!"variable_level") |>
        mutate(
          variable_level = variable_name,
          variable_name = xv
        )
    }) |>
    bind_rows()
}
