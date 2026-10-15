
# Starting from a matched cohort (one SSZ patient per `cluster_id`, matched to
# 1 to 5 MTX patients), the script does the following for each outcome:
#
#   1. createOutcomePopulation():
#        - flags prior occurrence of the outcome in a washout window
#        - removes people/clusters with a prior outcome (i.e. keeps only
#          people at risk of a *first* event)
#        - recalculates the matching weights for the sets that remain
#   2. createOutcomePopulationWithEvent():
#        - adds follow-up time and an event indicator (status)
#   3. Summarises events, person-years and incidence per 10,000 person-years
#      for each cohort (SSZ vs MTX).
#
# Outcome groups analysed
#   - infections            : 90-day washout   (short-term cohort, 2y follow-up)
#   - abnormal_blood_test   : 365-day washout  (short-term cohort, 2y follow-up)
#   - long_term_outcomes    : any prior event  (long-term cohort, 5y follow-up)
#

#' Build the at-risk population for one outcome and recompute matching weights
#'
#' Flags prior occurrence of an outcome during a washout window, excludes
#' patients who are not at risk of a first event, and recalculates the matching
#' weights for the matched sets that remain.
#'
#' if an SSZ patient had the outcome in the
#'     washout window, the whole cluster is removed (the SSZ patient and
#'     all of their matched MTX patients).
#' MTX patients with the outcome in the
#'     washout window are removed individually. The rest of their cluster stays.
#' Clusters that lose their SSZ patient or all their MTX patients are
#'     dropped, because they no longer form a comparison.
#'
#' Weights are recomputed within each remaining cluster. The SSZ patient gets
#' weight 1 and the MTX patients share a total weight of 1 (`n_ssz / n_mtx`,
#' i.e. 1, 1/2, ... 1/5). Since the original matching weights were based on the
#' number of controls in the original set, they are no longer valid once
#' controls have been removed.
#'

createOutcomePopulation <- function(
    cohort,
    target_cohort_table,
    outcome_name,
    washout_window
) {

  # Name of the washout flag column, e.g. "<outcome>_washout"
  washout_name <- paste0(
    outcome_name,
    "_washout"
  )

  # Name of the table this function creates, e.g. "<outcome>_population".
  # Note: this is an R variable and is different from the `cohort_name`
  # column in the data (SSZ / MTX).
  cohort_name <- paste0(outcome_name, "_population")


  # ---- Step 1: flag prior outcome in the washout window ----------------------
  # Adds a 0/1 column (`washout_name`) that is 1 when the patient had the
  # outcome between `washout_window[1]` and `washout_window[2]` days around
  # cohort_start_date. The result is written to a new table `cohort_name`.
  cdm[[cohort_name]] <- cohort |>
    PatientProfiles::addCohortIntersectFlag(
      targetCohortTable = target_cohort_table,
      targetCohortId = outcome_name,
      indexDate = "cohort_start_date",
      targetStartDate = "cohort_start_date",
      targetEndDate = "cohort_end_date",
      window = washout_window,
      nameStyle = washout_name,
      type = "numeric",
      name = cohort_name
    )


  # ---- Step 2: identify clusters where the SSZ patient fails the washout -----
  # If the treated patient is not at risk of a first event, the whole matched
  # set is unusable, so collect the cluster IDs to remove entirely.
  ssz_clusters_to_exclude <- cdm[[cohort_name]] |>
    dplyr::filter(
      .data$cohort_name == "sulfasalazine",
      .data[[washout_name]] == 1
    ) |>
    dplyr::distinct(cluster_id) |>
    dplyr::pull(cluster_id)


  # ---- Step 3: apply the exclusions -------------------------------------------
  # (a) drop clusters whose SSZ patient had a prior outcome
  # (b) drop individual MTX patients with a prior outcome

  if (length(ssz_clusters_to_exclude) > 0) {
    cdm[[cohort_name]] <- cdm[[cohort_name]] |>
      dplyr::filter(!(.data$cluster_id %in% ssz_clusters_to_exclude))
  }
  cdm[[cohort_name]] <- cdm[[cohort_name]] |>
    dplyr::filter(
      !(
        .data$cohort_name == "methotrexate" &
          .data[[washout_name]] == 1
      )
    ) |>
    compute(name = cohort_name)


  # ---- Step 4: recompute matching weights on the remaining sets ---------------
  # Count SSZ and MTX patients left in each cluster. The 1L / 0L inside
  # if_else() is used because SQL Server cannot SUM a boolean (BIT) column.
  # Then:
  #   - drop clusters with no SSZ patient or no MTX patient left
  #   - SSZ weight = 1; MTX weight = n_ssz / n_mtx (= 1 / n_mtx).
  #     as.numeric() avoids integer division in SQL Server.
  #   - remove the helper columns
  cdm[[cohort_name]] <- cdm[[cohort_name]] |>
    dplyr::group_by(cluster_id) |>
    dplyr::mutate(
      n_ssz = sum(dplyr::if_else(cohort_name == "sulfasalazine", 1L, 0L), na.rm = TRUE),
      n_mtx = sum(dplyr::if_else(cohort_name == "methotrexate", 1L, 0L), na.rm = TRUE)
    ) |>
    dplyr::ungroup() |>
    dplyr::filter(n_ssz > 0, n_mtx > 0) |>
    dplyr::mutate(
      weights = dplyr::if_else(
        cohort_name == "sulfasalazine",
        1,
        as.numeric(n_ssz) / as.numeric(n_mtx)
      )
    ) |>
    select(-any_of(c(washout_name,  "n_ssz", "n_mtx"))) |>
    compute(name = cohort_name)


  return(cdm[[cohort_name]])
}


#' Add follow-up time and an event indicator to an outcome population
#'
#' For each patient, finds the first occurrence of the outcome after
#' `cohort_start_date` (day 1 onwards) and no later than `cohort_end_date`.
#' Patients with an event are followed until the event; patients without an
#' event are censored at `cohort_end_date`.

createOutcomePopulationWithEvent <- function(
    cohort,
    target_cohort_table,
    outcome_name
) {

  # Temporary column holding days to first event
  event_name <- paste0(
    outcome_name,
    "_event"
  )

  # Reuse the table name of the input so the table is overwritten in place
  cohort_name <- tableName(cohort)

  cohort  |>
    # Days from index to the first outcome starting in [1, Inf) days after
    # cohort_start_date. `censorDate` ignores events after cohort_end_date,
    # so they come back as NA.
    PatientProfiles::addCohortIntersectDays(
      targetCohortTable = target_cohort_table,
      targetCohortId = outcome_name,
      indexDate = "cohort_start_date",
      censorDate = "cohort_end_date",
      window = list(c(1, Inf)),
      nameStyle = event_name,
      order = "first",
      type = "numeric",
      name = cohort_name
    ) |>
    collect() |>
    mutate(
      # status: 1 = event observed, 0 = censored at cohort_end_date
      status = if_else(is.na(.data[[event_name]]), 0L, 1L),
      # time (days): to event if observed, otherwise to end of follow-up
      time = if_else(
        !is.na(.data[[event_name]]),
        .data[[event_name]],
        date_count_between(
          start = cohort_start_date,
          end = cohort_end_date,
          precision = "day"
        )
      )
    ) |>
    select(-any_of(event_name))
}


# Kaplan-Meier survival analysis

#
# PURPOSE:
# Estimate event-free survival separately for MTX and SSZ
# using the outcome-specific matching weights.
#


fitOutcomeSurvival <- function(data, outcome_name) {

  data <- data |>
    mutate(
      cohort_name = factor(
        cohort_name,
        levels = c("sulfasalazine", "methotrexate")
      )
    )

  km_fit <- survival::survfit(
    survival::Surv(time, status) ~ cohort_name,
    data = data,
    weights = weights
  )
  s <- summary(km_fit)
  treatment_vec <- sub("&.*$", "", stringr::str_replace(s$strata , "^cohort_name=", ""))

  tibble(
    time = s$time,
    survival = s$surv,
    lower_survival = s$lower,
    upper_survival = s$upper,
    treatment = treatment_vec
  ) |>
    mutate(
      outcome = outcome_name
    )

}


# ============================================================
# Overall Cox model
# ============================================================


fitOutcomeCox <- function(data, outcome_name) {

  data <- data |>
    mutate(
      cohort_name = factor(
        cohort_name,
        levels = c(
          "sulfasalazine",
          "methotrexate"
        )
      )
    )

  fit <- survival::coxph(
    survival::Surv(time, status) ~ cohort_name,
    data = data,
    weights = weights,
    cluster = cluster_id,
    robust = TRUE,
    ties = "efron"
  )

  if (is.null(fit) ||
      sum(fit$nevent) == 0 ||
      all(is.na(fit$coefficients))) return(tibble::tibble())

  s <- summary(fit)

  hr <- s$conf.int[1, "exp(coef)"]
  lower <- s$conf.int[1, "lower .95"]
  upper <- s$conf.int[1, "upper .95"]
  p <- s$coefficients[1, "Pr(>|z|)"]
  se <- s$coefficients[1, "robust se"]
  comparator <- sub("&.*$", "", stringr::str_replace(rownames(s$coefficients)  , "^cohort_name", ""))
  reference <- if(comparator == "methotrexate") "sulfasalazine" else "methotrexate"

  ph_p <- tryCatch(
    unname(
      survival::cox.zph(fit)$table[
        "cohort_name", "p"
      ]
    ),
    error = function(e) NA_real_
  )


  tibble(
    outcome = outcome_name,
    hazard_ratio = hr,
    ci_lower = lower,
    ci_upper = upper,
    p_value = p,
    robust_se = se,
    ph_p_value = ph_p,
    comparator = comparator,
    reference = reference
)

}

# ============================================================
# Time-period-specific Cox models
# Days 1-365 and day 366 onwards
# ============================================================

fitOutcomeCoxByPeriod <- function(data, outcome_name) {

  data <- data |>
    dplyr::mutate(
      cohort_name = factor(
        cohort_name,
        levels = c("sulfasalazine", "methotrexate")
      )
    ) |>
    dplyr::filter(
      !is.na(time),
      !is.na(status),
      !is.na(weights),
      !is.na(cluster_id),
      time > 0
    )

  # Split follow-up at day 365
  split_data <- survival::survSplit(
    data = data,
    cut = 365,
    start = "start",
    end = "time",
    event = "status",
    episode = "interval"
  )

  fit_period <- function(period_id, period_label) {

    d <- split_data |>
      dplyr::filter(interval == period_id)

    n_events <- sum(d$status == 1, na.rm = TRUE)

    n_ssz <- sum(
      d$status == 1 &
        d$cohort_name == "sulfasalazine",
      na.rm = TRUE
    )

    n_mtx <- sum(
      d$status == 1 &
        d$cohort_name == "methotrexate",
      na.rm = TRUE
    )

    empty_result <- function(status_label) {
      tibble::tibble(
        outcome = outcome_name,
        follow_up_period = period_label,
        hazard_ratio = NA_real_,
        ci_lower = NA_real_,
        ci_upper = NA_real_,
        p_value = NA_real_,
        robust_se = NA_real_,
        comparator = "methotrexate",
        reference = "sulfasalazine",
        n_events = n_events,
        model_status = status_label
      )
    }

    # Cannot estimate a meaningful HR if either group has zero events
    if (nrow(d) == 0 || n_ssz == 0 || n_mtx == 0) {
      return(empty_result("not_estimable"))
    }

    fit <- tryCatch(
      survival::coxph(
        survival::Surv(start, time, status) ~ cohort_name,
        data = d,
        weights = weights,
        cluster = cluster_id,
        robust = TRUE,
        ties = "efron"
      ),
      error = function(e) NULL
    )

    if (is.null(fit)) {
      return(empty_result("model_error"))
    }

    if (all(is.na(coef(fit))) ||
        any(!is.finite(coef(fit)))) {
      return(empty_result("not_estimable"))
    }

    s <- summary(fit)

    tibble::tibble(
      outcome = outcome_name,
      follow_up_period = period_label,
      hazard_ratio = unname(
        s$conf.int[1, "exp(coef)"]
      ),
      ci_lower = unname(
        s$conf.int[1, "lower .95"]
      ),
      ci_upper = unname(
        s$conf.int[1, "upper .95"]
      ),
      p_value = unname(
        s$coefficients[1, "Pr(>|z|)"]
      ),
      robust_se = unname(
        s$coefficients[1, "robust se"]
      ),
      comparator = "methotrexate",
      reference = "sulfasalazine",
      n_events = n_events,
      model_status = "success"
    )
  }

  dplyr::bind_rows(
    fit_period(1, "1-365 days"),
    fit_period(2, "366 days to end of follow-up")
  )
}

# Main analysis ----



# Named list that collects one incidence table per outcome
incidence <- list()

# Store Kaplan-Meier survival results
survival_results <- list()

# Cox results
cox_results <- list()

# Cox results by time
cox_period_results <- list()

## ---- Infections (short-term, 90-day washout) ---------------------------------
# Outcome names come from the settings of the infections cohort table.
infections <- cdm$infections |>
  settings() |>
  distinct(cohort_name) |>
  pull()

for (outcome in infections) {
  # Build the at-risk population, then add follow-up time and status
  data <- createOutcomePopulation(
    cohort = cdm$tte_study_matched_2y,   # matched cohort, 2-year follow-up
    target_cohort_table = "infections",
    outcome_name = outcome,
    washout_window = c(-90, 0)           # no infection in the 90 days before index
  ) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "infections",
      outcome_name = outcome
    )

  # Incidence per cohort (SSZ vs MTX):
  #   eligible_subjects : number of people at risk
  #   event_count       : number with an event
  #   person_years      : total follow-up, converted from days
  #   incidence_10000   : events per 10,000 person-years
  incidence[[outcome]] <- data |>
    group_by(cohort_name) |>
    summarise(number_subjects = n(),
              event_count = sum(status),
              person_years = sum(time)/365.25) |>
    mutate(incidence_10000 = event_count / person_years * 10000)

  # Kaplan-Meier survival analysis
  survival_results[[outcome]] <- fitOutcomeSurvival(
    data = data,
    outcome_name = outcome
  )

  cox_results[[outcome]] <- fitOutcomeCox(data = data,
                                       outcome_name = outcome)

  cox_period_results[[outcome]] <- fitOutcomeCoxByPeriod(
    data = data,
    outcome_name = outcome
  )

}


## ---- Abnormal blood tests (short-term, 365-day washout) ----------------------
abnormalities <- cdm$abnormal_blood_test |>
  settings() |>
  distinct(cohort_name) |>
  pull()

for (outcome in abnormalities) {
  data <- createOutcomePopulation(
    cohort = cdm$tte_study_matched_2y,
    target_cohort_table = "abnormal_blood_test",
    outcome_name = outcome,
    washout_window = c(-365, 0)          # no abnormality in the year before index
  ) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "abnormal_blood_test",
      outcome_name = outcome
    )

  incidence[[outcome]] <- data |>
    group_by(cohort_name) |>
    summarise(number_subjects = n(),
              event_count = sum(status),
              person_years = sum(time)/365.25) |>
    mutate(incidence_10000 = event_count / person_years * 10000)

  # Kaplan-Meier survival analysis
  survival_results[[outcome]] <- fitOutcomeSurvival(
    data = data,
    outcome_name = outcome
  )

  cox_results[[outcome]] <- fitOutcomeCox(data = data,
                                          outcome_name = outcome)

  cox_period_results[[outcome]] <- fitOutcomeCoxByPeriod(
    data = data,
    outcome_name = outcome
  )

}


## ---- Long-term outcomes (5-year cohort, any prior history excluded) ----------
long_term_outcomes <- cdm$long_term_outcomes |>
  settings() |>
  distinct(cohort_name) |>
  pull()

for (outcome in long_term_outcomes) {
  data <- createOutcomePopulation(
    cohort = cdm$tte_study_matched_5y,   # matched cohort, 5-year follow-up
    target_cohort_table = "long_term_outcomes",
    outcome_name = outcome,
    washout_window = c(-Inf, 0)          # no prior occurrence at any time
  ) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "long_term_outcomes",
      outcome_name = outcome
    )


  incidence[[outcome]] <- data |>
    group_by(cohort_name) |>
    summarise(number_subjects = n(),
              event_count = sum(status),
              person_years = sum(time)/365.25) |>
    mutate(incidence_10000 = event_count / person_years * 10000)

  # Kaplan-Meier survival analysis
  survival_results[[outcome]] <- fitOutcomeSurvival(
    data = data,
    outcome_name = outcome
  )

  cox_results[[outcome]] <- fitOutcomeCox(data = data,
                                          outcome_name = outcome)

  cox_period_results[[outcome]] <- fitOutcomeCoxByPeriod(
    data = data,
    outcome_name = outcome
  )

}

results[["outcome_incidence"]] <- bind_rows(incidence, .id = "outcome") |>
  dplyr::mutate(
    cdm_name = cdmName(cdm),
    package_name = pkg_name,
    package_version = pkg_version,
    result_type = "outcome_incidence",
    variable_name = "Incidence rate",
    variable_level = NA_character_,
    outcome_group = dplyr::case_when(
      outcome %in% infections ~ "infection",
      outcome %in% abnormalities ~ "abnormal blood test",
      outcome %in% long_term_outcomes ~ "long-term outcome"
    ),
    washout = dplyr::case_when(
      outcome_group == "infection" ~ "-90 to 0 days",
      outcome_group == "abnormal blood test" ~ "-365 to 0 days",
      outcome_group == "long-term outcome" ~ "-Inf to 0 days"
    ),
    follow_up = dplyr::case_when(
      outcome_group %in% c("infection", "abnormal blood test") ~ "2 years",
      outcome_group == "long-term outcome" ~ "5 years"
    ),
    .after = outcome
  ) |>
  transformToSummarisedResult(group = c("cohort_name"),
                              strata = c("outcome"),
                              additional = c("outcome_group", "washout", "follow_up"),
                              estimates = c("number_subjects", "event_count", "person_years", "incidence_10000"),
                              settings = c("result_type", "package_name", "package_version"))



results[["outcome_survival"]] <- bind_rows(survival_results, .id = "outcome") |>
  dplyr::mutate(
    cdm_name = cdmName(cdm),
    package_name = pkg_name,
    package_version = pkg_version,
    result_type = "outcome_survival",
    variable_name = "Time",
    variable_level = as.character(.data$time),
    outcome_group = dplyr::case_when(
      outcome %in% infections ~ "infection",
      outcome %in% abnormalities ~ "abnormal blood test",
      outcome %in% long_term_outcomes ~ "long-term outcome"
    ),
    .after = outcome
  ) |>
  transformToSummarisedResult(group = c("treatment"),
                              strata = c("outcome"),
                              additional = c("outcome_group"),
                              estimates = c("survival", "lower_survival", "upper_survival"),
                              settings = c("result_type", "package_name", "package_version"))


results[["outcome_cox"]] <- bind_rows(cox_results, .id = "outcome") |>
  dplyr::mutate(
    cdm_name = cdmName(cdm),
    package_name = pkg_name,
    package_version = pkg_version,
    result_type = "outcome_cox",
    variable_name = "Cox model",
    variable_level = NA_character_,
    outcome_group = dplyr::case_when(
      outcome %in% infections ~ "infection",
      outcome %in% abnormalities ~ "abnormal blood test",
      outcome %in% long_term_outcomes ~ "long-term outcome"
    ),
    .after = outcome
  ) |>
  transformToSummarisedResult(group = c("comparator"),
                              strata = c("outcome"),
                              additional = c("outcome_group", "reference"),
                              estimates = c("hazard_ratio", "ci_lower", "ci_upper", "p_value", "robust_se", "ph_p_value"),
                              settings = c("result_type", "package_name", "package_version"))



# ============================================================
# Export time-period-specific Cox model results
# Days 1-365 and day 366 onwards
# ============================================================

# Combine results across outcomes
cox_period_export <- dplyr::bind_rows(
  cox_period_results,
  .id = "outcome_list"
) |>
  dplyr::select(-dplyr::any_of("outcome_list"))

# Check number of results
stopifnot(nrow(cox_period_export) == 2 * length(cox_period_results))

# Prepare results for summarised_result format
cox_period_export <- cox_period_export |>
  dplyr::mutate(
    cdm_name = cdmName(cdm),
    package_name = pkg_name,
    package_version = pkg_version,
    result_type = "outcome_cox_period",
    variable_name = "Cox model by follow-up period",
    variable_level = NA_character_,

    outcome_group = dplyr::case_when(
      outcome %in% infections ~ "infection",
      outcome %in% abnormalities ~ "abnormal blood test",
      outcome %in% long_term_outcomes ~ "long-term outcome"
    ),

    follow_up = dplyr::case_when(
      outcome_group %in% c(
        "infection",
        "abnormal blood test"
      ) ~ "2 years",
      outcome_group == "long-term outcome" ~ "5 years"
    )
  )

# Convert to summarised_result format
results[["outcome_cox_period"]] <-
  cox_period_export |>
  transformToSummarisedResult(
    group = c("comparator"),
    strata = c("outcome", "follow_up_period"),
    additional = c(
      "outcome_group",
      "reference",
      "follow_up",
      "model_status"
    ),
    estimates = c(
      "hazard_ratio",
      "ci_lower",
      "ci_upper",
      "p_value",
      "robust_se",
      "n_events"
    ),
    settings = c(
      "result_type",
      "package_name",
      "package_version"
    )
  )
