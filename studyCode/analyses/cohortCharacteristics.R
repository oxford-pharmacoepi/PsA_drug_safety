
# ============================================================
# Baseline cohort characterisation
# ============================================================

if (!exists("monitoring_only") || !isTRUE(monitoring_only)) {


#Write code for characterisation of cohort- for how long they stay in the cohort



#Attrition: When patients have been excluded
cohort_names <- settings(cdm$csdmard_study_cohorts ) |> pull(cohort_name)
new_names <- paste0(cohort_names, "_6_months")
cdm$csdmard_study_cohorts_6_months <-  cdm$csdmard_study_cohorts |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-365, 0),
                         targetEndDate = NULL,
                         intersections = c(1, Inf),
                         name = "csdmard_study_cohorts_6_months")  |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-180, 0),
                         targetEndDate = NULL,
                         intersections = c(1, Inf),
                         name = "csdmard_study_cohorts_6_months") |>
  renameCohort(cohortId = cohort_names, newCohortName = new_names)

results[["attrition_psa"]] <- summariseCohortAttrition(cdm$csdmard_study_cohorts_6_months)

results[["attrition"]] <- summariseCohortAttrition(cdm$csdmard_study_cohorts)



results[["overlap"]] <- summariseCohortOverlap(cdm$csdmard_study_cohorts)

results[["char_baseline"]] <- cohortCharacterisation(cdm$csdmard_study_cohorts)


cdm$nco_find <- cdm$csdmard_study_cohorts |>
  unionCohorts(cohortId = c("methotrexate", "sulfasalazine"), name = "nco_find" ) |>
  requireIsFirstEntry()

# omopgenerics::logMessage(message = "Get candidate NCO")
#
# res <- CohortCharacteristics::summariseLargeScaleCharacteristics(cdm$nco_find,
#                                                                  window = list(c(0, 730)),
#                                                                  eventInWindow = "condition_occurrence",
#                                                                  indexDate = "cohort_start_date",
#                                                                  minimumFrequency = 0.005
# )
#
# set <- omopgenerics::settings(res) |>
#   dplyr::mutate(analysis = "nco_candidates")
# results[["lsc"]] <- res |>
#   omopgenerics::tidy() |>
#   dplyr::arrange(.data$count) |>
#   dplyr::slice_head(n = 200) |>
#   omopgenerics::transformToSummarisedResult(
#     group = "cohort_name",
#     additional = "concept_id",
#     estimates = c("count", "percentage")
#   ) |>
#   omopgenerics::newSummarisedResult(settings = set)
#

} # End baseline characterisation



# ============================================================
# Post-index blood-test monitoring characterisation
# Matched MTX versus SSZ
# ============================================================

if (exists("monitoring_only") && isTRUE(monitoring_only)) {

  stopifnot(
    "blood_test_monitoring" %in% names(cdm),
    "tte_study_matched_2y" %in% names(cdm),
    "tte_study_matched_5y" %in% names(cdm)
  )

  # Create monitoring specifications
  make_monitoring_specs <- function(end_day) {

    categories <- c(
      fbc = "FBC",
      lft = "LFT",
      any_blood_test = "Any FBC/LFT"
    )

    periods <- list(
      "first year" = c(1, 365),
      "later period" = c(366, end_day),
      "overall" = c(1, end_day)
    )

    specs <- list()

    for (category in names(categories)) {
      for (period in names(periods)) {

        label <- paste(categories[[category]], period)

        specs[[label]] <- list(
          targetCohortTable = "blood_test_monitoring",
          targetCohortId = category,
          window = periods[[period]]
        )
      }
    }

    specs
  }

  # Run monitoring characterisation for one follow-up duration
  run_monitoring <- function(cohort, end_day) {

    # Full matched population
    full_specs <- make_monitoring_specs(end_day)

    # Exclude later-period specifications from full population
    full_specs <- full_specs[
      !grepl("later period$", names(full_specs))
    ]

    monitoring_full <-
      CohortCharacteristics::summariseCharacteristics(
        cohort = cohort,
        demographics = FALSE,
        cohortIntersectCount = full_specs
      )

    # Later-period eligible population
    late_cohort <- cohort |>
      dplyr::filter(
        cohort_end_date >
          dbplyr::sql(
            "DATEADD(day, 365, cohort_start_date)"
          )
      )

    late_specs <- make_monitoring_specs(end_day)

    late_specs <- late_specs[
      grepl("later period$", names(late_specs))
    ]

    monitoring_late <-
      CohortCharacteristics::summariseCharacteristics(
        cohort = late_cohort,
        demographics = FALSE,
        cohortIntersectCount = late_specs
      )

    list(
      full = monitoring_full,
      late = monitoring_late
    )
  }

  # Two-year matched cohort
  monitoring_2y <- run_monitoring(
    cdm$tte_study_matched_2y,
    end_day = 730
  )

  # Five-year matched cohort
  monitoring_5y <- run_monitoring(
    cdm$tte_study_matched_5y,
    end_day = 1825
  )

  # Store results in SummarisedResult format
  results[["monitoring_2y_full"]] <- monitoring_2y$full
  results[["monitoring_2y_late"]] <- monitoring_2y$late

  results[["monitoring_5y_full"]] <- monitoring_5y$full
  results[["monitoring_5y_late"]] <- monitoring_5y$late

  # Give each monitoring analysis a unique result identifier

  monitoring_labels <- c(
    monitoring_2y_full = "blood_monitoring_2y_full",
    monitoring_2y_late = "blood_monitoring_2y_late",
    monitoring_5y_full = "blood_monitoring_5y_full",
    monitoring_5y_late = "blood_monitoring_5y_late"
  )

  for (nm in names(monitoring_labels)) {

    x <- results[[nm]]

    settings_new <- omopgenerics::settings(x)
    settings_new$result_type <- monitoring_labels[[nm]]

    results[[nm]] <- omopgenerics::newSummarisedResult(
      x,
      settings = settings_new
    )
  }

  logMessage("Blood-test monitoring characterisation completed")

}
