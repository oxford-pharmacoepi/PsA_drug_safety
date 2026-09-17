 # lasso to select variables

y <- long_data$y
df <- long_data |>
  select(
    -any_of(c("y", "person_id", "bmi", "year", "switch_drug")),
  ) |>
  mutate(across(
    c(sex, townsend, race, smoking_status,
      alcol_consumption_status, country, bmi_category),
    as.factor
  ))
dff <- model.matrix(~ ., data = df)[, -1]

forced_vars <- c("age_group", "sex")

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

x <- long_data |>
  select("y", "person_id", "age", "sex","year", all_of(selectedLassoFeatures_original))
x$pscore <- propensity_scores

# matching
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
  ratio       = 5,
  replace     = FALSE,
  caliper     = c(pscore = 0.2, year = 2),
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
    comparator = "methotrexate",
    reference = "sulfasalazine"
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
