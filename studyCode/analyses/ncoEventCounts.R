
# Negative control outcome (NCO) event-count analysis

#
# PURPOSE:
# Calculate event counts for 52 NCOs using:
#   - 2-year follow-up
#   - 5-year follow-up
#
# No prior-NCO washout or washout-related exclusions.
# Retain the existing matched populations and weights.
# First post-index event is identified from day +1.

# 2. Get the NCO names

nco <- importCodelistWithDetails(here::here("codelist","Outcome", "NCO"), type = "csv")
nco_codelist <- nco[[1]]$concept_id
names(nco_codelist) <- toSnakeCase(nco[[1]]$concept_name)
nco_codelist <- nco_codelist |> as.list() |> newCodelist()
omopgenerics::logMessage("Negative control outcomes")

cdm$nco_outcomes <- conceptCohort(cdm = cdm,
                                  conceptSet = nco_codelist,
                                  subsetCohort = "tte_study_matched",
                                  name = "nco_outcomes")

nco_names <- settings(
  cdm$nco_outcomes
) |>
  dplyr::pull(cohort_name)


# Named list that collects one incidence table per outcome
incidence_2y <- list()
incidence_5y <- list()

# Cox results
cox_results_2y <- list()
cox_results_5y <- list()

prefix <- tmpPrefix()
for (nco in nco_names) {

  # Build the at-risk population, then add follow-up time and status
  data_2y <- cdm$tte_study_matched_2y |>   # matched cohort, 2-year follow-up
    copyCohorts(name = uniqueTableName(prefix)) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "nco_outcomes",
      outcome_name = nco
    )


  incidence_2y[[nco]] <- data_2y |>
    group_by(cohort_name) |>
    summarise(number_subjects = n(),
              event_count = sum(status),
              person_years = sum(time)/365.25) |>
    mutate(incidence_10000 = event_count / person_years * 10000,
           follow_up = "2 years")
  cox_results_2y[[nco]] <- fitOutcomeCox(data = data_2y,
                                      outcome_name = nco) |>
    mutate(follow_up = "2 years")

  data_5y <- cdm$tte_study_matched_5y |>   # matched cohort, 2-year follow-up
    copyCohorts(name = uniqueTableName(prefix)) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "nco_outcomes",
      outcome_name = nco
    )


  incidence_5y[[nco]] <- data_5y |>
    group_by(cohort_name) |>
    summarise(number_subjects = n(),
              event_count = sum(status),
              person_years = sum(time)/365.25) |>
    mutate(incidence_10000 = event_count / person_years * 10000,
           follow_up = "5 years")
  cox_results_5y[[nco]] <- fitOutcomeCox(data = data_5y,
                                         outcome_name = nco) |>
    mutate(follow_up = "5 years")

}

dropSourceTable(cdm = cdm, name = dplyr::starts_with(prefix))

results[["nco_incidence"]] <- bind_rows(incidence_2y, .id = "outcome") |>
  bind_rows(
  bind_rows(incidence_5y, .id = "outcome") )|>
  dplyr::mutate(
    cdm_name = cdmName(cdm),
    package_name = pkg_name,
    package_version = pkg_version,
    result_type = "nco_incidence",
    variable_name = "Incidence rate",
    variable_level = NA_character_,
    outcome_group = "NCO",
    .after = outcome
  ) |>
  transformToSummarisedResult(group = c("cohort_name"),
                              strata = c("outcome"),
                              additional = c("outcome_group", "follow_up"),
                              estimates = c("number_subjects", "event_count", "person_years", "incidence_10000"),
                              settings = c("result_type", "package_name", "package_version"))





results[["outcome_cox"]] <- bind_rows(cox_results_2y, .id = "outcome") |>
  bind_rows(
    bind_rows(cox_results_5y, .id = "outcome") ) |>
  dplyr::mutate(
    cdm_name = cdmName(cdm),
    package_name = pkg_name,
    package_version = pkg_version,
    result_type = "nco_cox",
    variable_name = "Cox model",
    variable_level = NA_character_,
    outcome_group = "NCO",
    .after = outcome
  ) |>
  transformToSummarisedResult(group = c("comparator"),
                              strata = c("outcome"),
                              additional = c("follow_up", "outcome_group", "reference"),
                              estimates = c("hazard_ratio", "ci_lower", "ci_upper", "p_value", "robust_se", "ph_p_value"),
                              settings = c("result_type", "package_name", "package_version"))
