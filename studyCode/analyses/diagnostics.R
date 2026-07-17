
cdm$nco_find <- cdm$csdmard_study_cohorts |>
  unionCohorts(cohortId = c("methotrexate", "sulfasalazine"), name = "nco_find" ) |>
  requireIsFirstEntry()

omopgenerics::logMessage(message = "Get candidate NCO")

res <- CohortCharacteristics::summariseLargeScaleCharacteristics(cdm$nco_find,
                                                                 window = list(c(0, 180)),
                                                                 eventInWindow = "condition_occurrence",
                                                                 indexDate = "cohort_start_date",
                                                                 minimumFrequency = 0.005
)

set <- omopgenerics::settings(res) |>
  dplyr::mutate(analysis = "nco_candidates")
results[["lsc"]] <- res |>
  omopgenerics::tidy() |>
  dplyr::arrange(.data$count) |>
  dplyr::slice_head(n = 200) |>
  omopgenerics::transformToSummarisedResult(
    group = "cohort_name",
    additional = "concept_id",
    estimates = c("count", "percentage")
  ) |>
  omopgenerics::newSummarisedResult(settings = set)
