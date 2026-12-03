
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
  washout_name <- paste0(outcome_name, "_washout")

  # Name of the table this function creates, e.g. "<outcome>_population".
  # (Not to be confused with the `cohort_name` column in the data, which holds
  # "sulfasalazine" / "methotrexate".)
  table_name <- paste0(outcome_name, "_population")


  # ---- Step 1: flag prior outcome in the washout window ----------------------
  # Adds a 0/1 column (`washout_name`) that is 1 when the patient had the
  # outcome in the washout window around cohort_start_date.
  cdm[[table_name]] <- cohort |>
    PatientProfiles::addCohortIntersectFlag(
      targetCohortTable = target_cohort_table,
      targetCohortId = outcome_name,
      indexDate = "cohort_start_date",
      targetStartDate = "cohort_start_date",
      targetEndDate = "cohort_end_date",
      window = washout_window,
      nameStyle = washout_name,
      type = "numeric",
      name = table_name
    )


  # ---- Step 2: clusters where the SSZ patient fails the washout --------------
  # If the treated patient is not at risk of a first event, the whole matched
  # set is unusable, so collect the cluster IDs to remove entirely.
  ssz_clusters_to_exclude <- cdm[[table_name]] |>
    filter(
      .data$cohort_name == "sulfasalazine",
      .data[[washout_name]] == 1
    ) |>
    distinct(cluster_id) |>
    pull(cluster_id)


  # ---- Step 3: apply the exclusions ------------------------------------------
  # (a) drop clusters whose SSZ patient had a prior outcome
  # (b) drop individual MTX patients with a prior outcome
  if (length(ssz_clusters_to_exclude) > 0) {
    cdm[[table_name]] <- cdm[[table_name]] |>
      filter(!(.data$cluster_id %in% ssz_clusters_to_exclude))
  }

  cdm[[table_name]] <- cdm[[table_name]] |>
    filter(
      !(
        .data$cohort_name == "methotrexate" &
          .data[[washout_name]] == 1
      )
    ) |>
    compute(name = table_name)


  # ---- Step 4: recompute matching weights on the remaining sets --------------
  # Count SSZ and MTX patients left in each cluster. 1L / 0L inside if_else()
  # is used because SQL Server cannot SUM a boolean (BIT) column.
  # Then:
  #   - drop clusters with no SSZ patient or no MTX patient left
  #   - SSZ weight = 1; MTX weight = n_ssz / n_mtx (= 1 / n_mtx).
  #     as.numeric() avoids integer division in SQL Server.
  #   - remove the helper columns
  cdm[[table_name]] <- cdm[[table_name]] |>
    group_by(cluster_id) |>
    mutate(
      n_ssz = sum(if_else(cohort_name == "sulfasalazine", 1L, 0L), na.rm = TRUE),
      n_mtx = sum(if_else(cohort_name == "methotrexate", 1L, 0L), na.rm = TRUE)
    ) |>
    ungroup() |>
    filter(n_ssz > 0, n_mtx > 0) |>
    mutate(
      weights = if_else(
        cohort_name == "sulfasalazine",
        1,
        as.numeric(n_ssz) / as.numeric(n_mtx)
      )
    ) |>
    select(-any_of(c(washout_name, "n_ssz", "n_mtx"))) |>
    compute(name = table_name)

  return(cdm[[table_name]])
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
  event_name <- paste0(outcome_name, "_event")

  # Reuse the table name of the input so the table is overwritten in place
  table_name <- tableName(cohort)

  cohort |>
    # Days from index to the first outcome starting 1+ days after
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
      name = table_name
    ) |>
    collect() |>
    mutate(
      # status: 1 = event observed, 0 = censored at cohort_end_date
      status = if_else(is.na(.data[[event_name]]), 0L, 1L),
      # time (days): to event if observed, otherwise to end of follow-up
      time = if_else(
        !is.na(.data[[event_name]]),
        .data[[event_name]],
        clock::date_count_between(
          start = cohort_start_date,
          end = cohort_end_date,
          precision = "day"
        )
      )
    ) |>
    select(-any_of(event_name))
}

# Incidence: events, person-years and rate (overall, and optionally by period)
summariseIncidence <- function(data, outcome_name, overall_label,
                               byPeriod = TRUE, cut = 365) {

  data <- data |>
    filter(!is.na(time), !is.na(status), time > 0) |>
    select(subject_id, cohort_name, time, status)

  # Overall = a single interval starting at day 0
  intervals <- data |>
    mutate(start = 0, follow_up_period = overall_label)

  # By period = the same data split at day `cut` (only if requested)
  if (byPeriod) {
    period_data <- survival::survSplit(
      data = data,
      cut = cut,
      start = "start",
      end = "time",
      event = "status",
      episode = "interval"
    ) |>
      mutate(
        follow_up_period = if_else(
          interval == 1,
          period_labels[["early"]],
          period_labels[["late"]]
        )
      ) |>
      select(-interval)

    intervals <- bind_rows(intervals, period_data)
  }

  # One summary for everything
  intervals |>
    group_by(follow_up_period, cohort_name) |>
    summarise(
      n_subjects   = n_distinct(subject_id),
      n_events     = sum(status == 1, na.rm = TRUE),
      person_years = sum(time - start) / 365.25,
      .groups = "drop"
    ) |>
    mutate(
      outcome = outcome_name,
      incidence_per_1000_py = if_else(
        person_years > 0,
        n_events / person_years * 1000,
        NA_real_
      )
    ) |>
    select(
      outcome, follow_up_period, cohort_name,
      n_subjects, n_events, person_years, incidence_per_1000_py
    )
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
      cohort_name = factor(cohort_name, levels = c("sulfasalazine", "methotrexate"))
    )

  km_fit <- survival::survfit(
    survival::Surv(time, status) ~ cohort_name,
    data = data,
    weights = weights
  )
  s <- summary(km_fit)
  treatment_vec <- sub("&.*$", "", stringr::str_replace(s$strata, "^cohort_name=", ""))

  tibble(
    time = s$time,
    survival = s$surv,
    lower_survival = s$lower,
    upper_survival = s$upper,
    treatment = treatment_vec
  ) |>
    mutate(outcome = outcome_name)
}



# Minimum event requirement for HR and ARD ----
# At least 5 events in each treatment arm
# Rechecked separately for each follow-up period

hasMinimumEvents <- function(
    data,
    event_col = "status",
    min_events = 5L
) {

  n_mtx <- sum(
    data$cohort_name == "methotrexate" &
      data[[event_col]] == 1L,
    na.rm = TRUE
  )

  n_ssz <- sum(
    data$cohort_name == "sulfasalazine" &
      data[[event_col]] == 1L,
    na.rm = TRUE
  )

  return(
    n_mtx >= min_events &
      n_ssz >= min_events
  )
}


# Check Cox model convergence ----
# Check with Ceci if this section is required or not


# fitCoxSafely <- function(...) {
#
#   convergence_warning <- FALSE
#
#   fit <- tryCatch(
#     withCallingHandlers(
#       survival::coxph(...),
#
#       warning = function(w) {
#
#         if (grepl(
#           "converg|infinite|ran out of iterations",
#           conditionMessage(w),
#           ignore.case = TRUE
#         )) {
#           convergence_warning <<- TRUE
#         }
#       }
#     ),
#
#     error = function(e) {
#       message("Cox model failed: ", conditionMessage(e))
#       NULL
#     }
#   )
#
#   if (
#     is.null(fit) ||
#     convergence_warning ||
#     any(!is.finite(stats::coef(fit)))
#   ) {
#     return(NULL)
#   }
#
#   return(fit)
# }
#

# Overall Cox model

fitOutcomeCox <- function(data, outcome_name, overall_label) {

  data <- data |>
    mutate(
      cohort_name = factor(
        cohort_name,
        levels = c("sulfasalazine", "methotrexate")
      )
    )

  # Minimum 5 events in each treatment arm

  if (!hasMinimumEvents(data)) {

    message(
      "Overall HR not estimated for ", outcome_name,
      ": fewer than 5 events in at least one treatment arm."
    )

    return(tibble(
      outcome = outcome_name,
      hazard_ratio = NA_real_,
      ci_lower = NA_real_,
      ci_upper = NA_real_,
      p_value = NA_real_,
      robust_se = NA_real_,
      ph_p_value = NA_real_,
      comparator = "methotrexate",
      reference = "sulfasalazine",
      follow_up_period = overall_label
    ))
  }

  fit <- tryCatch(
    survival::coxph(
      survival::Surv(time, status) ~ cohort_name,
      data = data,
      weights = weights,
      cluster = cluster_id,
      robust = TRUE,
      ties = "efron"
    ),
    error = function(e) NULL
  )

  if (is.null(fit) ||
      sum(fit$nevent) == 0 ||
      all(is.na(fit$coefficients))) return(tibble())

  s <- summary(fit)

  comparator <- sub(
    "&.*$", "",
    stringr::str_replace(
      rownames(s$coefficients), "^cohort_name", ""
    )
  )

  reference <- if (comparator == "methotrexate") {
    "sulfasalazine"
  } else {
    "methotrexate"
  }

  # Test of the proportional hazards assumption

  ph_p <- tryCatch(
    unname(survival::cox.zph(fit)$table["cohort_name", "p"]),
    error = function(e) NA_real_
  )

  tibble(
    outcome = outcome_name,
    hazard_ratio = s$conf.int[1, "exp(coef)"],
    ci_lower = s$conf.int[1, "lower .95"],
    ci_upper = s$conf.int[1, "upper .95"],
    p_value = s$coefficients[1, "Pr(>|z|)"],
    robust_se = s$coefficients[1, "robust se"],
    ph_p_value = ph_p,
    comparator = comparator,
    reference = reference,
    follow_up_period = overall_label
  )
}


# Cox models by period: days 1-365 and day 366 onwards
fitOutcomeCoxByPeriod <- function(data, outcome_name) {

  data <- data |>
    mutate(
      cohort_name = factor(cohort_name, levels = c("sulfasalazine", "methotrexate"))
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
      filter(interval == period_id)


    # Minimum 5 events in each treatment arm
    # Rechecked separately for each follow-up period

    if (!hasMinimumEvents(d)) {

      message(
        "HR not estimated for ", outcome_name,
        " (", period_label, ")",
        ": fewer than 5 events in at least one treatment arm."
      )

      return(tibble(
        outcome = outcome_name,
        hazard_ratio = NA_real_,
        ci_lower = NA_real_,
        ci_upper = NA_real_,
        p_value = NA_real_,
        robust_se = NA_real_,
        comparator = "methotrexate",
        reference = "sulfasalazine",
        follow_up_period = period_label
      ))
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

    if (is.null(fit) ||
        sum(fit$nevent) == 0 ||
        all(is.na(fit$coefficients))) return(tibble())

    s <- summary(fit)

    comparator <- sub("&.*$", "", stringr::str_replace(rownames(s$coefficients), "^cohort_name", ""))
    reference  <- if (comparator == "methotrexate") "sulfasalazine" else "methotrexate"

    tibble(
      outcome = outcome_name,
      hazard_ratio = s$conf.int[1, "exp(coef)"],
      ci_lower = s$conf.int[1, "lower .95"],
      ci_upper = s$conf.int[1, "upper .95"],
      p_value = s$coefficients[1, "Pr(>|z|)"],
      robust_se = s$coefficients[1, "robust se"],
      comparator = comparator,
      reference = reference,
      follow_up_period = period_label
    )
  }

  bind_rows(
    fit_period(1, period_labels[["early"]]),
    fit_period(2, period_labels[["late"]])
  )
}


# Schoenfeld residual plot (checks the proportional hazards assumption)

plotSchoenfeld <- function(data, outcome_name) {

  data <- data |>
    mutate(
      cohort_name = factor(cohort_name, levels = c("sulfasalazine", "methotrexate"))
    )


  # Minimum 5 events in each treatment arm
  # Only generate plots for eligible overall Cox models

  if (!hasMinimumEvents(data)) {

    message(
      "Schoenfeld plot not generated for ", outcome_name,
      ": fewer than 5 events in at least one treatment arm."
    )

    return(NULL)
  }


  # Same weighted Cox model as the main analysis
  fit <- survival::coxph(
    survival::Surv(time, status) ~ cohort_name,
    data = data,
    weights = weights,
    cluster = cluster_id,
    robust = TRUE,
    ties = "efron"
  )

  log_hr <- as.numeric(stats::coef(fit)[1])

  # Scaled Schoenfeld residuals
  ph <- survival::cox.zph(fit, transform = "identity")

  plot_data <- data.frame(
    time = ph$x,
    residual = as.numeric(ph$y[, 1])
  )
  plot_data <- plot_data[stats::complete.cases(plot_data), ]

  ggplot2::ggplot(plot_data, ggplot2::aes(x = time, y = residual)) +
    ggplot2::geom_point(colour = "grey50", alpha = 0.4, size = 1) +
    ggplot2::geom_smooth(
      method = "loess", formula = y ~ x, se = FALSE,
      colour = "red", linewidth = 1
    ) +
    ggplot2::geom_hline(
      yintercept = log_hr, linetype = "dashed",
      colour = "blue", linewidth = 0.8
    ) +
    ggplot2::labs(
      title = paste("Schoenfeld residuals:", outcome_name),
      x = "Time since cohort entry (days)",
      y = "Estimated time-varying log hazard ratio"
    ) +
    ggplot2::theme_minimal()
}




# Austin-based absolute risk differences
# Overall, days 1-365, and day 366 onwards
# Matched-set bootstrap 95% confidence intervals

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
    filter(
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
    mutate(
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


  # Minimum 5 events in each treatment arm
  # Rechecked separately for each follow-up period

  eligible_periods <- c(
    overall = hasMinimumEvents(data),

    early = hasMinimumEvents(
      data |>
        filter(time <= 365)
    ),

    late = hasMinimumEvents(
      data |>
        filter(time > 365)
    )
  )

  for (i in seq_along(periods)) {

    if (!eligible_periods[i]) {

      message(
        "ARD not estimated for ", outcome_name,
        " (", periods[i], ")",
        ": fewer than 5 events in at least one treatment arm."
      )
    }
  }



  # Skip bootstrapping if no follow-up period
  # meets the minimum event requirement

  if (!any(eligible_periods)) {

    return(tibble(
      outcome = outcome_name,
      follow_up_period = periods,
      risk_mtx = NA_real_,
      risk_ssz = NA_real_,
      risk_difference = NA_real_,
      ci_lower = NA_real_,
      ci_upper = NA_real_,
      rd_per_1000 = NA_real_,
      n_boot = 0L,
      n_boot_success = 0L,
      comparator = "methotrexate",
      reference = "sulfasalazine"
    ))
  }





  # Estimate survival from one weighted Cox model.
  # Treatment-only model: standardisation across participants
  # gives the same prediction within each treatment arm.
  predict_interval <- function(d, start, stop) {

    if (start == 0) {
      interval_data <- d |>
        mutate(
          interval_start = 0,
          interval_end = pmin(time, stop),
          interval_status = as.integer(
            status == 1 & time <= stop
          )
        ) |>
        filter(interval_end > interval_start)
    } else {
      interval_data <- d |>
        filter(time > start) |>
        mutate(
          interval_start = start,
          interval_end = pmin(time, stop),
          interval_status = as.integer(
            status == 1 & time <= stop
          )
        ) |>
        filter(interval_end > interval_start)
    }

    if (
      nrow(interval_data) == 0 ||
      sum(interval_data$interval_status) == 0 ||
      n_distinct(interval_data$cohort_name) < 2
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

  # Check with Ceci:
  # Is it appropriate to handle bootstrap model errors separately
  # for each follow-up period, rather than discard all three
  # estimates when one model fails?
  # This may affect the number of successful bootstrap iterations
  # and the resulting confidence intervals.

  estimate_all <- function(d) {

    missing_estimate <- c(
      risk_mtx = NA_real_,
      risk_ssz = NA_real_,
      rd = NA_real_
    )

    # Handle model errors separately for each follow-up period

    overall <- if (eligible_periods[["overall"]]) {
      tryCatch(
        predict_interval(d, 0, end_time),
        error = function(e) missing_estimate
      )
    } else {
      missing_estimate
    }

    early <- if (eligible_periods[["early"]]) {
      tryCatch(
        predict_interval(d, 0, 365),
        error = function(e) missing_estimate
      )
    } else {
      missing_estimate
    }

    late <- if (eligible_periods[["late"]]) {
      tryCatch(
        predict_interval(d, 365, end_time),
        error = function(e) missing_estimate
      )
    } else {
      missing_estimate
    }

    rbind(overall, early, late)
  }


  # Point estimates
  point <- estimate_all(data)

  # Bootstrap complete matched sets
  set.seed(seed)

  ids <- unique(data$cluster_id)

  boot_statistic <- function(cluster_ids, indices) {

    sampled <- cluster_ids[indices]

    boot_data <- bind_rows(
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

  # Do not report confidence intervals if the
  # original point estimate could not be calculated

  ci_lower[!is.finite(point[, "rd"])] <- NA_real_
  ci_upper[!is.finite(point[, "rd"])] <- NA_real_

  tibble(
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

period_labels <- c(
  early   = "1-365 days",
  late    = "366 days to end of follow-up"
)

# One list per result type. Each list gets one entry per outcome.
incidence          <- list()   # events, person-years, incidence rate
survival_results   <- list()   # Kaplan-Meier curves
cox_results        <- list()   # overall hazard ratio
cox_period_results <- list()   # hazard ratio by follow-up period
schoenfeld_plots   <- list()   # proportional hazards check
ard_results        <- list()  # NEW: Austin ARD

## Infections (short-term, 90-day washout) ---------------------------------
infections <- cdm$infections |>
  settings() |>
  distinct(cohort_name) |>
  pull()
follow_up_label <- "2 years"
for (outcome in infections) {

  data <- createOutcomePopulation(
    cohort = cdm$tte_study_matched_2y,     # matched cohort, 2-year follow-up
    target_cohort_table = "infections",
    outcome_name = outcome,
    washout_window = c(-90, 0)             # no infection in the 90 days before index
  ) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "infections",
      outcome_name = outcome
    )

  incidence[[outcome]]          <- summariseIncidence(data, outcome, follow_up_label)
  survival_results[[outcome]]   <- fitOutcomeSurvival(data, outcome)
  cox_results[[outcome]]        <- fitOutcomeCox(data, outcome, follow_up_label)
  cox_period_results[[outcome]] <- fitOutcomeCoxByPeriod(data, outcome)

  ard_results[[outcome]] <- fitOutcomeARD(
    data = data,
    outcome_name = outcome,
    end_time = 730,
    n_boot = 100 # TEST RUN - change to 500 for final analysis
  )

  schoenfeld_plots[[outcome]]   <- tryCatch(
    plotSchoenfeld(data, outcome),
    error = function(e) {
      warning(paste("Schoenfeld plot failed for", outcome, e$message))
      NULL
    }
  )
}


## Abnormal blood tests (short-term, 365-day washout) ----------------------
abnormalities <- cdm$abnormal_blood_test |>
  settings() |>
  distinct(cohort_name) |>
  pull()
follow_up_label <- "2 years"
for (outcome in abnormalities) {

  data <- createOutcomePopulation(
    cohort = cdm$tte_study_matched_2y,
    target_cohort_table = "abnormal_blood_test",
    outcome_name = outcome,
    washout_window = c(-365, 0)            # no abnormality in the year before index
  ) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "abnormal_blood_test",
      outcome_name = outcome
    )

  incidence[[outcome]]          <- summariseIncidence(data, outcome, follow_up_label)
  survival_results[[outcome]]   <- fitOutcomeSurvival(data, outcome)
  cox_results[[outcome]]        <- fitOutcomeCox(data, outcome, follow_up_label)
  cox_period_results[[outcome]] <- fitOutcomeCoxByPeriod(data, outcome)

  ard_results[[outcome]] <- fitOutcomeARD(
    data = data,
    outcome_name = outcome,
    end_time = 730,
    n_boot = 100 # TEST RUN - change to 500 for final analysis
  )

  schoenfeld_plots[[outcome]]   <- tryCatch(
    plotSchoenfeld(data, outcome),
    error = function(e) {
      warning(paste("Schoenfeld plot failed for", outcome, e$message))
      NULL
    }
  )
}


# Long-term outcomes (5-year cohort, any prior history excluded) ----------
long_term_outcomes <- cdm$long_term_outcomes |>
  settings() |>
  distinct(cohort_name) |>
  pull()
follow_up_label <- "5 years"
for (outcome in long_term_outcomes) {

  data <- createOutcomePopulation(
    cohort = cdm$tte_study_matched_5y,     # matched cohort, 5-year follow-up
    target_cohort_table = "long_term_outcomes",
    outcome_name = outcome,
    washout_window = c(-Inf, 0)            # no prior occurrence at any time
  ) |>
    createOutcomePopulationWithEvent(
      target_cohort_table = "long_term_outcomes",
      outcome_name = outcome
    )

  incidence[[outcome]]          <- summariseIncidence(data, outcome, follow_up_label)
  survival_results[[outcome]]   <- fitOutcomeSurvival(data, outcome)
  cox_results[[outcome]]        <- fitOutcomeCox(data, outcome, follow_up_label)
  cox_period_results[[outcome]] <- fitOutcomeCoxByPeriod(data, outcome)

  ard_results[[outcome]] <- fitOutcomeARD(
    data = data,
    outcome_name = outcome,
    end_time = 1825,
    n_boot = 100 # TEST RUN - change to 500 for final analysis
  )


  schoenfeld_plots[[outcome]]   <- tryCatch(
    plotSchoenfeld(data, outcome),
    error = function(e) {
      warning(paste("Schoenfeld plot failed for", outcome, e$message))
      NULL
    }
  )
}



# EXPORT ----

outcome_info <- bind_rows(
  tibble(outcome = infections,         outcome_group = "infection",           washout = "-90 to 0 days"),
  tibble(outcome = abnormalities,      outcome_group = "abnormal blood test", washout = "-365 to 0 days"),
  tibble(outcome = long_term_outcomes, outcome_group = "long-term outcome",   washout = "-Inf to 0 days")
)

## Helper: adds the standard columns and formats the table ----
exportResult <- function(x, result_type, variable_name, group, additional, estimates) {

  if (!"variable_level" %in% names(x)) x$variable_level <- NA_character_

  x |>
    left_join(outcome_info, by = "outcome") |>
    mutate(
      cdm_name        = cdmName(cdm),
      package_name    = pkg_name,
      package_version = pkg_version,
      result_type     = result_type,
      variable_name   = variable_name
    ) |>
    transformToSummarisedResult(
      group      = group,
      strata     = "outcome",
      additional = additional,
      estimates  = estimates,
      settings   = c("result_type", "package_name", "package_version")
    )
}

## Incidence: events, person-years and rate, overall and by period ----
results[["outcome_incidence"]] <- bind_rows(incidence) |>
  exportResult(
    result_type   = "outcome_incidence",
    variable_name = "Incidence rate",
    group         = "cohort_name",
    additional    = c("follow_up_period", "outcome_group", "washout"),
    estimates     = c("n_subjects", "n_events", "person_years", "incidence_per_1000_py")
  )

## Survival: Kaplan-Meier curves ----
results[["outcome_survival"]] <- bind_rows(survival_results) |>
  mutate(variable_level = as.character(time)) |>
  exportResult(
    result_type   = "outcome_survival",
    variable_name = "Time",
    group         = "treatment",
    additional    = "outcome_group",
    estimates     = c("survival", "lower_survival", "upper_survival")
  )

## Cox: hazard ratios, overall and by period ----
results[["outcome_cox"]] <- bind_rows( bind_rows(cox_results),  bind_rows(cox_period_results)) |>
  exportResult(
    result_type   = "outcome_cox",
    variable_name = "Cox model",
    group         = "follow_up_period",
    additional    = c("outcome_group", "comparator", "reference"),
    estimates     = c("hazard_ratio", "ci_lower", "ci_upper", "p_value", "robust_se", "ph_p_value")
  )



## Austin Cox: absolute risk differences ----

results[["outcome_ard"]] <- bind_rows(ard_results) |>
  exportResult(
    result_type = "outcome_ard",
    variable_name = "Absolute risk difference",
    group = "follow_up_period",
    additional = c(
      "outcome_group",
      "comparator",
      "reference"
    ),
    estimates = c(
      "risk_mtx",
      "risk_ssz",
      "risk_difference",
      "ci_lower",
      "ci_upper",
      "rd_per_1000",
      "n_boot",
      "n_boot_success"
    )
  )


## Save the Schoenfeld plots ----

dir.create("schoenfeld_plots", showWarnings = FALSE)

for (outcome in names(schoenfeld_plots)) {

  p <- schoenfeld_plots[[outcome]]

  if (!is.null(p)) {

    ggplot2::ggsave(
      filename = file.path(
        "schoenfeld_plots",
        paste0(make.names(outcome), "_schoenfeld.pdf")
      ),
      plot = p,
      device = "pdf",
      width = 8,
      height = 5
    )

  }
}
