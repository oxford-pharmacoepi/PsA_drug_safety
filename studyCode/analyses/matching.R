# lasso to select variables

y <- long_data$y


# ============================================================
# Prepare covariates for LASSO
# ============================================================
#
# Time since psoriasis diagnosis is retained in long_data for
# descriptive analyses / Table 1, but is excluded from the
# propensity-score LASSO model because it is structurally
# missing for participants without psoriasis.

df <- long_data |>
  dplyr::select(
    -dplyr::any_of(
      c(
        "y",
        "person_id",
        "bmi",
        "year",
        "switch_drug",
        "days_from_first_diagnosis_of_psoriasis"
      )
    )
  ) |>
  dplyr::mutate(
    dplyr::across(
      c(
        sex,
        townsend,
        race,
        smoking_status,
        alcol_consumption_status,
        country,
        bmi_category
      ),
      as.factor
    )
  )

dff <- model.matrix(
  ~ .,
  data = df
)[, -1]




# Age group and sex are prespecified covariates and are
# therefore retained in the propensity-score model.

forced_vars <- c(
  "age_group",
  "sex"
)

penalty.factor <- ifelse(
  purrr::map_lgl(colnames(dff), function(cn) any(str_starts(cn, forced_vars))),
  0,   # 0 = never penalized, always kept in the model
  1    # 1 = normal lasso penalty, can be shrunk to zero
)

set.seed(2025)
foldid <- sample(rep(1:10, length.out = length(y)))
set.seed(2025)
lasso_fit <- cv.glmnet(x = dff,
                       y = y,
                       family = "binomial",
                       alpha = 1,
                       foldid = foldid,
                       penalty.factor = penalty.factor)

coefs <- coef.glmnet(lasso_fit, s = "lambda.1se")
selectedLassoFeatures <- names(coefs[(coefs[, 1] != 0), 1])
selectedLassoFeatures <- selectedLassoFeatures[selectedLassoFeatures != "(Intercept)"]

# map dummy-coded names (e.g. "sexmale", "raceblack") back to original variable names
orig_vars <- names(df)
selectedLassoFeatures_original <- orig_vars[
  purrr::map_lgl(orig_vars, function(v) any(str_starts(selectedLassoFeatures, v)))
]

selectedLassoFeatures_original <- unique(c(selectedLassoFeatures_original, forced_vars))


propensity_scores <- predict(lasso_fit, newx = dff, s = "lambda.1se", type = "response")[, 1]



# ============================================================
# Create dataset for propensity-score matching
# ============================================================
#
# psoriasis_minf_to_0 is retained explicitly because it is
# required for exact matching, regardless of whether psoriasis
# is selected by LASSO.

x <- long_data |>
  dplyr::select(
    y,
    person_id,
    age,
    sex,
    year,
    psoriasis_minf_to_0,
    dplyr::all_of(selectedLassoFeatures_original)
  ) |>
  dplyr::distinct()

x$pscore <- propensity_scores


# Previous matching specification — retained for reference only- can delete

# matching
#formula <- paste0(
 # "y ~ ",
#  paste0(selectedLassoFeatures_original, collapse = " + ")
#) |>
#  as.formula()

#match_obj <- matchit(
 # formula     = formula,
  #data        = x,
  #distance    = x$pscore,
  #method      = "nearest",
  #ratio       = 5,
  #replace     = FALSE,
  #caliper     = c(pscore = 0.2, year = 2),
  #std.caliper = c(TRUE, FALSE)
#)



# ============================================================
# Revised propensity-score matching
# ============================================================
#
# PURPOSE:
# Revised following the supervisor meeting:
#
#   - MTX is the focal/treated group (y = 1)
#   - match each MTX participant to up to 5 SSZ participants
#   - exact match on prior psoriasis status
#   - retain the existing propensity-score caliper
#   - retain the existing +/-2 year calendar-time restriction
#   - no replacement
#
# Prior psoriasis is used for exact matching below.
# It is not forced into the LASSO model.
# ============================================================

formula <- paste0(
  "y ~ ",
  paste0(selectedLassoFeatures_original, collapse = " + ")
) |>
  as.formula()

match_obj <- matchit(
  formula     = formula,
  data        = x,
  distance    = x$pscore,
  method      = "nearest",

  # MTX (y = 1) is the focal treatment group.
  estimand    = "ATT",

  # Match each MTX patient to up to five SSZ patients.
  ratio       = 5,

  replace     = FALSE,

  # Require matched MTX and SSZ patients to have the same
  # prior psoriasis status.
  exact       = ~ psoriasis_minf_to_0,

  # Existing propensity-score and calendar-time restrictions.
  caliper     = c(
    pscore = 0.2,
    year   = 2
  ),

  std.caliper = c(TRUE, FALSE)
)


matched_data <- match.data(match_obj) |>
  mutate(
    cohort_name = if_else(
      y == 0,
      "sulfasalazine",
      "methotrexate"
    ),
    cluster_id = as.numeric(.data$subclass)
  ) |>
  select(
    "cohort_name",
    "person_id",
    "cluster_id",
    "weights"
  )



# ============================================================
# Validate revised matching
# ============================================================
#
# PURPOSE:
# Check the structure of the revised matching following:
#
#   - MTX as the focal treatment group
#   - up to 5 SSZ comparators per MTX
#   - exact matching on prior psoriasis
#
# These checks do not alter the matched population.
# ============================================================


# ------------------------------------------------------------
# 1. Number of participants retained by treatment
# ------------------------------------------------------------

matched_counts <- matched_data |>
  dplyr::count(cohort_name)

matched_counts


# ------------------------------------------------------------
# 2. Number of MTX and SSZ participants within each matched set
# ------------------------------------------------------------
#
# Expected:
#   - exactly 1 MTX per matched set
#   - between 1 and 5 SSZ per matched set

matched_set_structure <- matched_data |>
  dplyr::group_by(cluster_id) |>
  dplyr::summarise(
    n_mtx = sum(cohort_name == "methotrexate"),
    n_ssz = sum(cohort_name == "sulfasalazine"),
    .groups = "drop"
  ) |>
  dplyr::count(
    n_mtx,
    n_ssz
  ) |>
  dplyr::arrange(n_ssz)

matched_set_structure


# ------------------------------------------------------------
# 3. Validate exact matching on prior psoriasis
# ------------------------------------------------------------
#
# Add prior-PsO status back to the matched dataset solely for
# validation.
#
# Within every matched set there should be only ONE unique
# psoriasis value.
#
# Therefore:
#   n_pso_values = 1  -> exact matching worked
#   n_pso_values > 1  -> discordant PsO status within a set

pso_match_check <- matched_data |>
  dplyr::left_join(
    x |>
      dplyr::select(
        person_id,
        psoriasis_minf_to_0
      ) |>
      dplyr::distinct(),
    by = "person_id"
  ) |>
  dplyr::group_by(cluster_id) |>
  dplyr::summarise(
    n_pso_values =
      dplyr::n_distinct(psoriasis_minf_to_0),
    .groups = "drop"
  )


pso_match_validation <- pso_match_check |>
  dplyr::count(n_pso_values)

pso_match_validation




results[["coefficients"]] <- tibble::enframe(coefs[selectedLassoFeatures, ],
                                             name = "term",
                                             value = "coefficient") |>
  left_join(
    covariatesNames |>
      select("term" = "covariate", "concept_name", "window"),
    by = "term"
  ) |>

  mutate(
    variable_name = coalesce(concept_name, term),
    variable_level = window,
    cdm_name = cdmName(cdm),
    result_type = "coefficients",
    package_name = pkg_name,
    package_version = pkg_version,
    comparator = "sulfasalazine",
    reference = "methotrexate"
  ) |>
  select(!c("term","concept_name", "window")) |>
  transformToSummarisedResult(
    group = c("reference", "comparator"),
    estimates = c("coefficient"),
    settings = c("result_type", "package_name", "package_version")
  )


plot_data <- dplyr::tibble(
  propensity_score = propensity_scores,
  y = base::as.factor(y)
) |>
  mutate(cohort_name = if_else(y==1, "methotrexate", "sulfasalazine" ))

results[["density_points"]] <- export_ps_density(plot_data) |>
 mutate(
    idx          = dplyr::row_number(),
    density_x    = .data$x,
    density_y    = .data$y
  ) |>
  mutate(variable_level = paste("density", .data$idx, sep = "_"),
    cdm_name = cdmName(cdm),
    variable_name = "Propensity score distribution",
    result_type = "distribution_ps",
    package_name = pkg_name,
    package_version = pkg_version,
  ) |>
  select(!c("x", "y", "idx")) |>
  transformToSummarisedResult(group = c("cohort_name"),
                              estimates = c("density_x", "density_y"),
                              settings = c("result_type", "package_name", "package_version"))
