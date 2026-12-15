# ============================================================
# Intention-to-treat (ITT) sensitivity analysis
# ============================================================
#
# Comparative safety of methotrexate versus sulfasalazine
# in people with incident psoriatic arthritis.
#
# Same matched population, initial treatment allocation,
# outcome definitions and washout criteria as the
# actual-treatment analysis.
#
# Follow-up continues irrespective of treatment
# discontinuation or switching.
#
# Short-term outcomes: 2 years
# Long-term outcomes: 5 years
#
# No IPCW.
# ============================================================

logMessage("Starting intention-to-treat outcome analysis")


# Number of bootstrap replicates ----

n_boot_itt <- 100L

# TEST RUN - change to 500L for final analysis


# Initialise separate ITT result lists ----

incidence_itt          <- list()
survival_results_itt   <- list()
cox_results_itt        <- list()
cox_period_results_itt <- list()
ard_results_itt        <- list()
schoenfeld_plots_itt   <- list()

itt_results <- list()


# Follow-up period labels ----

period_labels <- c(
  early = "1-365 days",
  late = "366 days to end of follow-up"
)


# ============================================================
# ITT outcome analysis settings
# ============================================================

itt_outcome_groups <- list(

  infections = list(
    cohort_table = "tte_study_matched_itt_2y",
    outcome_table = "infections",
    washout_window = c(-90, 0),
    follow_up_label = "2 years",
    end_time = 730
  ),

  abnormal_blood_test = list(
    cohort_table = "tte_study_matched_itt_2y",
    outcome_table = "abnormal_blood_test",
    washout_window = c(-365, 0),
    follow_up_label = "2 years",
    end_time = 730
  ),

  long_term_outcomes = list(
    cohort_table = "tte_study_matched_itt_5y",
    outcome_table = "long_term_outcomes",
    washout_window = c(-Inf, 0),
    follow_up_label = "5 years",
    end_time = 1825
  )

)


# ============================================================
# Main ITT analysis
# ============================================================

for (outcome_group in names(itt_outcome_groups)) {

  cfg <- itt_outcome_groups[[outcome_group]]

  outcome_names <- cdm[[cfg$outcome_table]] |>
    settings() |>
    distinct(cohort_name) |>
    pull(cohort_name)

  for (outcome in outcome_names) {

    logMessage(
      paste("ITT analysis:", outcome)
    )


    # Create outcome-specific population ----

    data_itt <- createOutcomePopulation(
      cohort = cdm[[cfg$cohort_table]],
      target_cohort_table = cfg$outcome_table,
      outcome_name = outcome,
      washout_window = cfg$washout_window,
      table_suffix = "_itt"
    ) |>
      createOutcomePopulationWithEvent(
        target_cohort_table = cfg$outcome_table,
        outcome_name = outcome
      )


    # Incidence rates ----

    incidence_itt[[outcome]] <- summariseIncidence(
      data_itt,
      outcome,
      cfg$follow_up_label
    )


    # Kaplan-Meier survival ----

    survival_results_itt[[outcome]] <- tryCatch(
      fitOutcomeSurvival(data_itt, outcome),
      error = function(e) {
        warning(paste(
          "ITT survival analysis failed:",
          outcome,
          e$message
        ))
        NULL
      }
    )


    # Overall hazard ratios ----

    cox_results_itt[[outcome]] <- fitOutcomeCox(
      data_itt,
      outcome,
      cfg$follow_up_label
    )


    # Hazard ratios by follow-up period ----

    cox_period_results_itt[[outcome]] <-
      fitOutcomeCoxByPeriod(
        data_itt,
        outcome
      )


    # Absolute risk differences ----

    ard_results_itt[[outcome]] <- fitOutcomeARD(
      data = data_itt,
      outcome_name = outcome,
      end_time = cfg$end_time,
      n_boot = n_boot_itt
    )


    # Schoenfeld residual plots ----

    schoenfeld_plots_itt[[outcome]] <- tryCatch(

      plotSchoenfeld(data_itt, outcome),

      error = function(e) {

        warning(
          paste(
            "ITT Schoenfeld plot failed for",
            outcome,
            e$message
          )
        )

        NULL
      }

    )

  }

}

logMessage("ITT outcome analyses completed")


# ============================================================
# Export ITT results
# ============================================================


# Incidence rates ----

itt_results[["outcome_incidence_itt"]] <-
  bind_rows(incidence_itt) |>
  exportResult(
    result_type = "outcome_incidence_itt",
    variable_name = "Incidence rate",
    group = "cohort_name",
    additional = c(
      "follow_up_period",
      "outcome_group",
      "washout"
    ),
    estimates = c(
      "n_subjects",
      "n_events",
      "person_years",
      "incidence_per_1000_py"
    )
  )


# Kaplan-Meier survival ----

itt_results[["outcome_survival_itt"]] <-
  bind_rows(survival_results_itt) |>
  mutate(variable_level = as.character(time)) |>
  exportResult(
    result_type = "outcome_survival_itt",
    variable_name = "Time",
    group = "treatment",
    additional = "outcome_group",
    estimates = c(
      "survival",
      "lower_survival",
      "upper_survival"
    )
  )


# Overall and period-specific hazard ratios ----

itt_results[["outcome_cox_itt"]] <-
  bind_rows(
    bind_rows(cox_results_itt),
    bind_rows(cox_period_results_itt)
  ) |>
  exportResult(
    result_type = "outcome_cox_itt",
    variable_name = "Cox model",
    group = "follow_up_period",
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
      "ph_p_value"
    )
  )


# Absolute risk differences ----

itt_results[["outcome_ard_itt"]] <-
  bind_rows(ard_results_itt) |>
  exportResult(
    result_type = "outcome_ard_itt",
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
      "n_boot",
      "n_boot_success"
    )
  )


# ============================================================
# Save ITT Schoenfeld plots
# ============================================================

itt_plot_dir <- here(
  "Results",
  "Schoenfeld plots ITT"
)

dir.create(
  itt_plot_dir,
  recursive = TRUE,
  showWarnings = FALSE
)

cdm_name <- cdmName(cdm)

for (outcome in names(schoenfeld_plots_itt)) {

  p <- schoenfeld_plots_itt[[outcome]]

  if (!is.null(p)) {

    ggplot2::ggsave(
      filename = file.path(
        itt_plot_dir,
        paste0(
          cdm_name,
          "_",
          make.names(outcome),
          "_ITT_schoenfeld.pdf"
        )
      ),
      plot = p,
      device = "pdf",
      width = 8,
      height = 5
    )

  }

}

logMessage("ITT analysis finished")
