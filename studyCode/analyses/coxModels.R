# ============================================================
# Cox proportional hazards analysis
# ============================================================
#
# PURPOSE:
# Estimate hazard ratios comparing methotrexate (MTX)
# with sulfasalazine (SSZ) for the safety outcomes.
#
# Reuses survival_data generated in outcomePopulations.R.
#
# SSZ is the reference treatment.
# Uses outcome-specific matching weights.
# Robust standard errors account for matched-set clustering.
#
# Follow-up:
#   Infections / blood tests: 2 years
#   CLD / ILD: 5 years
#
# ============================================================

# 1. Check required inputs

if (!exists("survival_data")) {
  stop("survival_data does not exist.")
}

if (length(survival_data) != 15) {
  stop("Expected 15 outcome datasets.")
}

required_vars <- c(
  "time",
  "status",
  "cohort_name",
  "cluster_id",
  "weights"
)

variable_checks <- vapply(
  survival_data,
  function(x) all(required_vars %in% names(x)),
  logical(1)
)

if (!all(variable_checks)) {
  stop(
    "Missing required variables in: ",
    paste(names(variable_checks)[!variable_checks],
          collapse = ", ")
  )
}

message("Cox model input checks passed.")

# ============================================================
# 2. Reusable Cox model function
# ============================================================

fitOutcomeCox <- function(data, outcome_name) {

  data <- data |>
    dplyr::mutate(
      cohort_name = factor(
        cohort_name,
        levels = c(
          "sulfasalazine",
          "methotrexate"
        )
      )
    )

  survival::coxph(
    survival::Surv(time, status) ~ cohort_name,
    data = data,
    weights = weights,
    cluster = cluster_id,
    robust = TRUE,
    ties = "efron"
  )
}

# ============================================================
# 3. Fit Cox models for all outcomes
# ============================================================
#
# PURPOSE:
# Fit the weighted Cox model for each safety outcome.
#
# Record model errors and warnings rather than stopping
# the entire analysis.
#
# Keep fitted models inside the approved analysis environment.
# ============================================================

cox_fits <- list()
cox_model_status <- list()

for (outcome in names(survival_data)) {

  message("Fitting Cox model: ", outcome)

  data <- survival_data[[outcome]]

  model_warnings <- character()

  fit <- tryCatch(
    withCallingHandlers(
      fitOutcomeCox(
        data = data,
        outcome_name = outcome
      ),
      warning = function(w) {
        model_warnings <<- c(
          model_warnings,
          conditionMessage(w)
        )
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) e
  )

  if (inherits(fit, "error")) {

    cox_model_status[[outcome]] <- tibble::tibble(
      outcome = outcome,
      model_status = "error",
      message = conditionMessage(fit)
    )

  } else {

    cox_fits[[outcome]] <- fit

    cox_model_status[[outcome]] <- tibble::tibble(
      outcome = outcome,
      model_status = if (
        length(model_warnings) > 0
      ) "warning" else "success",
      message = paste(model_warnings, collapse = "; ")
    )
  }
}

cox_model_status <- dplyr::bind_rows(
  cox_model_status
)

cox_model_status


# ============================================================
# 4. Extract Cox model results
# ============================================================
#
# PURPOSE:
# Extract HR, robust 95% CI, p-value and PH diagnostics.
#
# Models with zero events are marked not estimable.
# Other sparse-event models are flagged for review.
# ============================================================

cox_summary_list <- lapply(names(survival_data), function(outcome) {

  data <- survival_data[[outcome]]
  fit <- cox_fits[[outcome]]

  n_events <- sum(data$status == 1, na.rm = TRUE)
  n_subjects <- nrow(data)

  if (n_events == 0 || is.null(fit)) {
    return(tibble::tibble(
      outcome = outcome,
      n_subjects = n_subjects,
      n_events = n_events,
      hazard_ratio = NA_real_,
      ci_lower = NA_real_,
      ci_upper = NA_real_,
      p_value = NA_real_,
      robust_se = NA_real_,
      ph_p_value = NA_real_,
      model_status = if (n_events == 0) {
        "not_estimable_no_events"
      } else {
        "model_error"
      }
    ))
  }

  s <- summary(fit)

  hr <- unname(s$conf.int[1, "exp(coef)"])
  lower <- unname(s$conf.int[1, "lower .95"])
  upper <- unname(s$conf.int[1, "upper .95"])
  p <- unname(s$coefficients[1, "Pr(>|z|)"])
  se <- unname(s$coefficients[1, "robust se"])

  ph_p <- tryCatch(
    unname(
      survival::cox.zph(fit)$table[
        "cohort_name", "p"
      ]
    ),
    error = function(e) NA_real_
  )

  group_events <- data |>
    dplyr::group_by(cohort_name) |>
    dplyr::summarise(
      events = sum(status == 1, na.rm = TRUE),
      .groups = "drop"
    )

  min_group_events <- min(group_events$events)

  status <- dplyr::case_when(
    !is.finite(hr) ||
      !is.finite(lower) ||
      !is.finite(upper) ~ "not_estimable",
    min_group_events < 5 ~ "sparse_events_review",
    TRUE ~ "success"
  )

  tibble::tibble(
    outcome = outcome,
    n_subjects = n_subjects,
    n_events = n_events,
    hazard_ratio = hr,
    ci_lower = lower,
    ci_upper = upper,
    p_value = p,
    robust_se = se,
    ph_p_value = ph_p,
    model_status = status
  )
})

cox_summary <- dplyr::bind_rows(cox_summary_list)
