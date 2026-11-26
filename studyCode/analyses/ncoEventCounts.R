# Negative control outcome (NCO) event-count analysis
#
# PURPOSE:
# Calculate event counts, incidence and Cox hazard ratios for 47 NCO cohorts
# derived from 52 original concepts using:
#   - 2-year follow-up
#   - 5-year follow-up
#
# No prior-NCO washout or washout-related exclusions.
# Retain the existing matched populations and weights.
# First post-index event is identified from day +1.
#
# Uses summariseIncidence() and fitOutcomeCox() from the main outcome analysis
# script, so that the results have the same format as the other outcomes.


# ============================================================
# 1. Import NCO codelist and group related concepts
# ============================================================

nco <- importCodelistWithDetails(
  here::here("codelist", "Outcome", "NCO"),
  type = "csv"
)

# Extract the NCO CSV
nco_csv <- nco[[1]]

nco_codelist <- split(
  nco_csv$concept_id,
  nco_csv$cohort_name
)

# Convert to omopgenerics codelist
nco_codelist <- omopgenerics::newCodelist(nco_codelist)


# ============================================================
# 2. Create the NCO cohorts
# ============================================================

omopgenerics::logMessage("Negative control outcomes")

cdm$nco_outcomes <- conceptCohort(
  cdm = cdm,
  conceptSet = nco_codelist,
  subsetCohort = "tte_study_matched",
  name = "nco_outcomes"
)

nco_names <- settings(cdm$nco_outcomes) |>
  dplyr::pull(cohort_name)


# ============================================================
# 3. Run each NCO for 2-year and 5-year follow-up
# ============================================================

# One list per result type. Each list gets one entry per outcome.
incidence_2y   <- list()
incidence_5y   <- list()
cox_results_2y <- list()
cox_results_5y <- list()

prefix <- tmpPrefix()

for (outcome in nco_names) {

  # ---- 2-year follow-up ----
  data_2y <- cdm$tte_study_matched_2y |>
    copyCohorts(name = uniqueTableName(prefix)) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "nco_outcomes",
      outcome_name = outcome
    )

  incidence_2y[[outcome]] <- summariseIncidence(data_2y, outcome, "2 years", byPeriod = FALSE)
  cox_results_2y[[outcome]] <- fitOutcomeCox(data_2y, outcome, "2 years")

  # ---- 5-year follow-up ----
  data_5y <- cdm$tte_study_matched_5y |>
    copyCohorts(name = uniqueTableName(prefix)) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "nco_outcomes",
      outcome_name = outcome
    )

  incidence_5y[[outcome]] <- summariseIncidence(data_5y, outcome, "5 years", byPeriod = FALSE)

  cox_results_5y[[outcome]] <- fitOutcomeCox(data_5y, outcome, "5 years")
}

dropSourceTable(cdm = cdm, name = dplyr::starts_with(prefix))


# ============================================================
# 4. Export
# ============================================================

## Incidence: events, person-years and rate ----
# follow_up_period is "2 years" or "5 years" for the whole follow-up, plus
# "1-365 days" and "366 days to end of follow-up" within each.
results[["nco_incidence"]] <- bind_rows(bind_rows(incidence_2y), bind_rows(incidence_5y)) |>
  mutate(
    cdm_name        = cdmName(cdm),
    package_name    = pkg_name,
    package_version = pkg_version,
    result_type     = "nco_incidence",
    variable_name   = "Incidence rate",
    variable_level  = NA_character_,
    outcome_group   = "NCO"
  ) |>
  transformToSummarisedResult(
    group      = "cohort_name",
    strata     = "outcome",
    additional = c("follow_up_period", "outcome_group"),
    estimates  = c("n_subjects", "n_events", "person_years", "incidence_per_1000_py"),
    settings   = c("result_type", "package_name", "package_version")
  )

## Cox: hazard ratios ----
results[["nco_cox"]] <- bind_rows(bind_rows(cox_results_2y), bind_rows(cox_results_5y))|>
  mutate(
    cdm_name        = cdmName(cdm),
    package_name    = pkg_name,
    package_version = pkg_version,
    result_type     = "nco_cox",
    variable_name   = "Cox model",
    variable_level  = NA_character_,
    outcome_group   = "NCO"
  ) |>
  transformToSummarisedResult(
    group      = "follow_up_period",
    strata     = "outcome",
    additional = c("outcome_group", "comparator", "reference"),
    estimates  = c("hazard_ratio", "ci_lower", "ci_upper", "p_value", "robust_se", "ph_p_value"),
    settings   = c("result_type", "package_name", "package_version")
  )
