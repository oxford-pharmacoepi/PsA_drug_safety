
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


# Overall Cox model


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
    reference = reference,
    follow_up_period = "overall"
)

}


plotSchoenfeld <- function(data, outcome_name) {

  # Set treatment reference group
  data <- data |>
    dplyr::mutate(
      cohort_name = factor(
        cohort_name,
        levels = c("sulfasalazine", "methotrexate")
      )
    )

  # Fit the same weighted Cox model as your main analysis
  fit <- survival::coxph(
    survival::Surv(time, status) ~ cohort_name,
    data = data,
    weights = weights,
    cluster = cluster_id,
    robust = TRUE,
    ties = "efron"
  )

  # Extract fitted log hazard ratio
  log_hr <- as.numeric(coef(fit)[1])

  # Calculate scaled Schoenfeld residuals
  ph <- survival::cox.zph(
    fit,
    transform = "identity"
  )

  # Extract residuals and event times
  plot_data <- data.frame(
    time = ph$x,
    residual = as.numeric(ph$y[, 1])
  )

  plot_data <- plot_data[complete.cases(plot_data), ]

  # Plot residuals against time
  p <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = time, y = residual)
  ) +
    ggplot2::geom_point(
      colour = "grey50",
      alpha = 0.4,
      size = 1
    ) +
    ggplot2::geom_smooth(
      method = "loess",
      formula = y ~ x,
      se = FALSE,
      colour = "red",
      linewidth = 1
    ) +
    ggplot2::geom_hline(
      yintercept = log_hr,
      linetype = "dashed",
      colour = "blue",
      linewidth = 0.8
    ) +
    ggplot2::labs(
      title = paste("Schoenfeld residuals:", outcome_name),
      x = "Time since cohort entry (days)",
      y = "Estimated time-varying log hazard ratio"
    ) +
    ggplot2::theme_minimal()

  return(p)
}


# Time-period-specific Cox models
# Days 1-365 and day 366 onwards


fitOutcomeCoxByPeriod <- function(data, outcome_name) {

  data <- data |>
    dplyr::mutate(
      cohort_name = factor(
        cohort_name,
        levels = c("sulfasalazine", "methotrexate")
      )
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

    if (is.null(fit) ||
        sum(fit$nevent) == 0 ||
        all(is.na(fit$coefficients))) return(tibble::tibble())

    s <- summary(fit)
    hr <- s$conf.int[1, "exp(coef)"]
    lower <- s$conf.int[1, "lower .95"]
    upper <- s$conf.int[1, "upper .95"]
    p <- s$coefficients[1, "Pr(>|z|)"]
    se <- s$coefficients[1, "robust se"]
    follow_up_period = period_label
    comparator <- sub("&.*$", "", stringr::str_replace(rownames(s$coefficients)  , "^cohort_name", ""))
    reference <- if(comparator == "methotrexate") "sulfasalazine" else "methotrexate"

    tibble(
      outcome = outcome_name,
      hazard_ratio = hr,
      ci_lower = lower,
      ci_upper = upper,
      p_value = p,
      robust_se = se,
      comparator = comparator,
      reference = reference,
      follow_up_period = follow_up_period
    )



  }

  dplyr::bind_rows(
    fit_period(1, "1-365 days"),
    fit_period(2, "366 days to end of follow-up")
  )
}


# ============================================================
# Descriptive event counts and incidence rates by period
# ============================================================

summariseOutcomeEventsByPeriod <- function(data, outcome_name) {

  data <- data |>
    dplyr::filter(
      !is.na(time),
      !is.na(status),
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

  # Overall descriptive statistics
  overall <- data |>
    dplyr::group_by(cohort_name) |>
    dplyr::summarise(
      n_subjects = dplyr::n_distinct(subject_id),
      n_events = sum(status == 1, na.rm = TRUE),
      person_years = sum(time) / 365.25,
      .groups = "drop"
    ) |>
    dplyr::mutate(
      follow_up_period = "overall"
    )

  # Period-specific descriptive statistics
  by_period <- split_data |>
    dplyr::group_by(interval, cohort_name) |>
    dplyr::summarise(
      n_subjects = dplyr::n_distinct(subject_id),
      n_events = sum(status == 1, na.rm = TRUE),
      person_years = sum(time - start) / 365.25,
      .groups = "drop"
    ) |>
    dplyr::mutate(
      follow_up_period = dplyr::if_else(
        interval == 1,
        "1-365 days",
        "366 days to end of follow-up"
      )
    ) |>
    dplyr::select(-interval)

  dplyr::bind_rows(
    overall,
    by_period
  ) |>
    dplyr::mutate(
      outcome = outcome_name,
      incidence_per_1000_py = dplyr::if_else(
        person_years > 0,
        n_events / person_years * 1000,
        NA_real_
      )
    ) |>
    dplyr::select(
      outcome,
      follow_up_period,
      cohort_name,
      n_subjects,
      n_events,
      person_years,
      incidence_per_1000_py
    )
}



# ============================================================
# Austin-based absolute risk differences
# Overall, days 1-365, and day 366 onwards
# Matched-set bootstrap 95% confidence intervals
# ============================================================

fitOutcomeARD <- function(
    data,
    outcome_name,
    end_time,
    n_boot = 500,
    seed = 42
) {

  required <- c(
    "time", "status", "cohort_name",
    "weights", "cluster_id"
  )

  stopifnot(
    all(required %in% names(data)),
    end_time > 365,
    n_boot >= 2
  )

  data <- data |>
    dplyr::filter(
      !is.na(time),
      !is.na(status),
      !is.na(cohort_name),
      !is.na(weights),
      !is.na(cluster_id),
      is.finite(time),
      time > 0,
      is.finite(weights),
      weights > 0
    ) |>
    dplyr::mutate(
      cohort_name = factor(
        as.character(cohort_name),
        levels = c("sulfasalazine", "methotrexate")
      ),
      status = as.integer(status == 1 & time <= end_time),
      time = pmin(time, end_time)
    )

  periods <- c(
    "overall",
    "1-365 days",
    "366 days to end of follow-up"
  )

  # Estimate survival from one weighted Cox model.
  # Treatment-only model: standardisation across participants
  # gives the same prediction within each treatment arm.
  predict_interval <- function(d, start, stop) {

    if (start == 0) {
      interval_data <- d |>
        dplyr::mutate(
          interval_start = 0,
          interval_end = pmin(time, stop),
          interval_status = as.integer(
            status == 1 & time <= stop
          )
        ) |>
        dplyr::filter(interval_end > interval_start)
    } else {
      interval_data <- d |>
        dplyr::filter(time > start) |>
        dplyr::mutate(
          interval_start = start,
          interval_end = pmin(time, stop),
          interval_status = as.integer(
            status == 1 & time <= stop
          )
        ) |>
        dplyr::filter(interval_end > interval_start)
    }

    if (
      nrow(interval_data) == 0 ||
      sum(interval_data$interval_status) == 0 ||
      dplyr::n_distinct(interval_data$cohort_name) < 2
    ) {
      return(c(
        risk_mtx = NA_real_,
        risk_ssz = NA_real_,
        rd = NA_real_
      ))
    }

    fit <- survival::coxph(
      survival::Surv(
        interval_start,
        interval_end,
        interval_status
      ) ~ cohort_name,
      data = interval_data,
      weights = weights,
      cluster = cluster_id,
      robust = TRUE,
      ties = "efron"
    )

    if (any(!is.finite(stats::coef(fit)))) {
      stop("Cox model did not converge")
    }

    newdata <- data.frame(
      cohort_name = factor(
        c("sulfasalazine", "methotrexate"),
        levels = c("sulfasalazine", "methotrexate")
      )
    )

    sf <- survival::survfit(
      fit,
      newdata = newdata
    )

    pred <- summary(
      sf,
      times = stop,
      extend = TRUE
    )$surv

    pred <- as.numeric(pred)

    if (length(pred) != 2 || any(!is.finite(pred))) {
      stop("Invalid Cox survival predictions")
    }

    risk_ssz <- 1 - pred[1]
    risk_mtx <- 1 - pred[2]

    c(
      risk_mtx = risk_mtx,
      risk_ssz = risk_ssz,
      rd = risk_mtx - risk_ssz
    )
  }

  estimate_all <- function(d) {

    overall <- predict_interval(d, 0, end_time)
    early <- predict_interval(d, 0, 365)
    late <- predict_interval(d, 365, end_time)

    rbind(overall, early, late)
  }

  # Point estimates
  point <- estimate_all(data)

  # Bootstrap complete matched sets
  set.seed(seed)

  ids <- unique(data$cluster_id)

  boot_statistic <- function(cluster_ids, indices) {

    sampled <- cluster_ids[indices]

    boot_data <- dplyr::bind_rows(
      lapply(seq_along(sampled), function(i) {

        rows <- data[
          data$cluster_id == sampled[i],
          ,
          drop = FALSE
        ]

        rows$cluster_id <- i
        rows
      })
    )

    tryCatch(
      as.numeric(estimate_all(boot_data)[, "rd"]),
      error = function(e) rep(NA_real_, 3)
    )
  }

  boot_out <- boot::boot(
    data = ids,
    statistic = boot_statistic,
    R = n_boot
  )

  boot_rd <- as.matrix(boot_out$t)

  successful <- colSums(is.finite(boot_rd))

  get_ci <- function(x, prob) {
    x <- x[is.finite(x)]
    if (length(x) < 0.9 * n_boot) {
      return(NA_real_)
    }
    as.numeric(stats::quantile(x, prob))
  }

  ci_lower <- apply(boot_rd, 2, get_ci, prob = 0.025)
  ci_upper <- apply(boot_rd, 2, get_ci, prob = 0.975)

  tibble::tibble(
    outcome = outcome_name,
    follow_up_period = periods,
    risk_mtx = unname(point[, "risk_mtx"]),
    risk_ssz = unname(point[, "risk_ssz"]),
    risk_difference = unname(point[, "rd"]),
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    rd_per_1000 = risk_difference * 1000,
    n_boot = n_boot,
    n_boot_success = successful,
    comparator = "methotrexate",
    reference = "sulfasalazine"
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

# Event counts and incidence rates by follow-up period
event_summary_results <- list()

# Store Schoenfeld residual plots
schoenfeld_plots <- list()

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

  # Schoenfeld residual plot
  schoenfeld_plots[[outcome]] <- tryCatch(
    plotSchoenfeld(
      data = data,
      outcome_name = outcome
    ),
    error = function(e) {
      warning(paste("Schoenfeld plot failed for", outcome, e$message))
      NULL
    }
  )

  cox_period_results[[outcome]] <- fitOutcomeCoxByPeriod(
    data = data,
    outcome_name = outcome
  )

  # Event counts and incidence rates
  event_summary_results[[outcome]] <-
    summariseOutcomeEventsByPeriod(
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


  # Schoenfeld residual plot
  schoenfeld_plots[[outcome]] <- tryCatch(
    plotSchoenfeld(
      data = data,
      outcome_name = outcome
    ),
    error = function(e) {
      warning(paste("Schoenfeld plot failed for", outcome, e$message))
      NULL
    }
  )

  cox_period_results[[outcome]] <- fitOutcomeCoxByPeriod(
    data = data,
    outcome_name = outcome
  )

  # Event counts and incidence rates
  event_summary_results[[outcome]] <-
    summariseOutcomeEventsByPeriod(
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

  # Schoenfeld residual plot
  schoenfeld_plots[[outcome]] <- tryCatch(
    plotSchoenfeld(
      data = data,
      outcome_name = outcome
    ),
    error = function(e) {
      warning(paste("Schoenfeld plot failed for", outcome, e$message))
      NULL
    }
  )

  cox_period_results[[outcome]] <- fitOutcomeCoxByPeriod(
    data = data,
    outcome_name = outcome
  )


  # Event counts and incidence rates
  event_summary_results[[outcome]] <-
    summariseOutcomeEventsByPeriod(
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


# ============================================================
# Export Cox HRs with participant numbers and event rates
# ============================================================

# Combine overall and time-period-specific Cox results
cox_combined <- dplyr::bind_rows(
  dplyr::bind_rows(unname(cox_results)),
  dplyr::bind_rows(unname(cox_period_results))
)

# Combine event summaries
event_summary_check <- dplyr::bind_rows(
  event_summary_results
)

# Put MTX and SSZ statistics side by side
event_summary_wide <- event_summary_check |>
  dplyr::mutate(
    cohort_name = dplyr::recode(
      cohort_name,
      "methotrexate" = "mtx",
      "sulfasalazine" = "ssz"
    )
  ) |>
  tidyr::pivot_wider(
    id_cols = c(outcome, follow_up_period),
    names_from = cohort_name,
    values_from = c(
      n_subjects,
      n_events,
      person_years,
      incidence_per_1000_py
    ),
    names_glue = "{.value}_{cohort_name}"
  )

# Join descriptive statistics with Cox results
cox_with_events <- event_summary_wide |>
  dplyr::left_join(
    cox_combined,
    by = c("outcome", "follow_up_period")
  )


# Export in existing SummarisedResult format
results[["outcome_cox"]] <- cox_with_events |>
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
  transformToSummarisedResult(
    group = c("follow_up_period"),
    strata = c("outcome"),
    additional = c(
      "outcome_group",
      "comparator",
      "reference"
    ),
    estimates = c(
      "hazard_ratio",
      "ci_lower",
      "ci_upper",
      "p_value",
      "robust_se",
      "ph_p_value",
      "n_subjects_mtx",
      "n_subjects_ssz",
      "n_events_mtx",
      "n_events_ssz",
      "person_years_mtx",
      "person_years_ssz",
      "incidence_per_1000_py_mtx",
      "incidence_per_1000_py_ssz"
    ),
    settings = c(
      "result_type",
      "package_name",
      "package_version"
    )
  )


# Create folder for Schoenfeld plots
dir.create("schoenfeld_plots", showWarnings = FALSE)

# Save each plot
for (outcome in names(schoenfeld_plots)) {

  p <- schoenfeld_plots[[outcome]]

  if (!is.null(p)) {
    ggplot2::ggsave(
      filename = file.path(
        "schoenfeld_plots",
        paste0(make.names(outcome), "_schoenfeld.png")
      ),
      plot = p,
      width = 8,
      height = 5,
      dpi = 300
    )
  }
}

