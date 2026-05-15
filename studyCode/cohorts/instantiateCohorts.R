# concept cohorts -----
logMessage(message = " -- csdmards concept cohort")
codelist_drugs <- importCodelist(type="csv", path=here("codelist", "Drugs"))
cdm$csdmards <- conceptCohort(cdm=cdm,
                              conceptSet = codelist_drugs[c("hydroxychloroquine",
                                                            "leflunomide",
                                                            "methotrexate",
                                                            "sulfasalazine")],

                              name = "csdmards") |>
  collapseCohorts(
    gap = 90
  )

codelist_exposure <- importCodelist(type="csv", path=here("codelist", "Exposure"))
logMessage(message = " -- psa concept cohort")
cdm$psa <- conceptCohort(cdm=cdm,
                         conceptSet = codelist_exposure["psa_specific"],
                         name = "psa") |>
  requireIsFirstEntry(name = "psa") |>
  exitAtObservationEnd()

# csdmard specific cohorts: hydroxychloroquine -----
logMessage(message = " -- hydroxychloroquine cohort")
cdm$hydroxychloroquine <- cdm$csdmards |>
  subsetCohorts(cohortId = "hydroxychloroquine",
                name = "hydroxychloroquine") |>
  requireIsFirstEntry(name = "hydroxychloroquine") |>
  requireInDateRange(dateRange = study_period,
                     name = "hydroxychloroquine") |>
  requirePriorObservation(365,
                          name = "hydroxychloroquine") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-Inf, 0),
                         intersections = c(1, Inf),
                         name = "hydroxychloroquine") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-365, 0),
                         intersections = c(1, Inf),
                         name = "hydroxychloroquine") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, -1),
                         intersections = c(0,0),
                         targetCohortId = c("leflunomide",
                                            "methotrexate",
                                            "sulfasalazine"),
                         name = "hydroxychloroquine") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(0, 0),
                         intersections = c(0,0),
                         targetCohortId = c("leflunomide",
                                            "methotrexate",
                                            "sulfasalazine"),
                         name = "hydroxychloroquine")

# censor at other drug if started before cohort end (i.e. combinations)
cdm$hydroxychloroquine <- cdm$hydroxychloroquine |>
  addCohortIntersectDate(targetCohortTable = "csdmards",
                         targetCohortId =  c("leflunomide",
                                             "methotrexate",
                                             "sulfasalazine"),
                         nameStyle = "{cohort_name}",
                         order = "first") |>
  mutate(other_csdmard = pmin(leflunomide,
                              methotrexate,
                              sulfasalazine)) |>
  exitAtFirstDate(dateColumns = c("cohort_end_date",
                                  "other_csdmard"),
                  returnReason = TRUE,
                  name = "hydroxychloroquine")

# csdmard specific cohorts: leflunomide -----
logMessage(message = " -- leflunomide cohort")
cdm$leflunomide <- cdm$csdmards |>
  subsetCohorts(cohortId = "leflunomide",
                name = "leflunomide") |>
  requireIsFirstEntry(name = "leflunomide") |>
  requireInDateRange(dateRange = study_period,
                     name = "leflunomide") |>
  requirePriorObservation(365,
                          name = "leflunomide") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-Inf, 0),
                         intersections = c(1, Inf),
                         name = "leflunomide") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-365, 0),
                         intersections = c(1, Inf),
                         name = "leflunomide") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, -1),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "methotrexate",
                                            "sulfasalazine"),
                         name = "leflunomide") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(0, 0),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "methotrexate",
                                            "sulfasalazine"),
                         name = "leflunomide")

# censor at other drug if started before cohort end (i.e. combinations)
cdm$leflunomide <- cdm$leflunomide |>
  addCohortIntersectDate(targetCohortTable = "csdmards",
                         targetCohortId =  c("hydroxychloroquine",
                                             "methotrexate",
                                             "sulfasalazine"),
                         nameStyle = "{cohort_name}",
                         order = "first") |>
  mutate(other_csdmard = pmin(hydroxychloroquine,
                              methotrexate,
                              sulfasalazine)) |>
  exitAtFirstDate(dateColumns = c("cohort_end_date",
                                  "other_csdmard"),
                  returnReason = TRUE,
                  name = "leflunomide")

# csdmard specific cohorts: methotrexate -----
logMessage(message = " -- methotrexate cohort")
cdm$methotrexate <- cdm$csdmards |>
  subsetCohorts(cohortId = "methotrexate",
                name = "methotrexate") |>
  requireIsFirstEntry(name = "methotrexate") |>
  requireInDateRange(dateRange = study_period,
                     name = "methotrexate") |>
  requirePriorObservation(365,
                          name = "methotrexate") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-Inf, 0),
                         intersections = c(1, Inf),
                         name = "methotrexate") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-365, 0),
                         intersections = c(1, Inf),
                         name = "methotrexate") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, -1),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "leflunomide",
                                            "sulfasalazine"),
                         name = "methotrexate") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(0, 0),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "leflunomide",
                                            "sulfasalazine"),
                         name = "methotrexate")

# censor at other drug if started before cohort end (i.e. combinations)
cdm$methotrexate <- cdm$methotrexate |>
  addCohortIntersectDate(targetCohortTable = "csdmards",
                         targetCohortId =  c("hydroxychloroquine",
                                             "leflunomide",
                                             "sulfasalazine"),
                         nameStyle = "{cohort_name}",
                         order = "first") |>
  mutate(other_csdmard = pmin(hydroxychloroquine,
                              leflunomide,
                              sulfasalazine)) |>
  exitAtFirstDate(dateColumns = c("cohort_end_date",
                                  "other_csdmard"),
                  returnReason = TRUE,
                  name = "methotrexate")

# csdmard specific cohorts: sulfasalazine -----
logMessage(message = " -- sulfasalazine cohort")
cdm$sulfasalazine <- cdm$csdmards |>
  subsetCohorts(cohortId = "sulfasalazine",
                name = "sulfasalazine") |>
  requireIsFirstEntry(name = "sulfasalazine")  |>
  requireInDateRange(dateRange = study_period,
                     name = "sulfasalazine") |>
  requirePriorObservation(365,
                          name = "sulfasalazine") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-Inf, 0),
                         intersections = c(1, Inf),
                         name = "sulfasalazine") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-365, 0),
                         intersections = c(1, Inf),
                         name = "sulfasalazine") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, -1),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "leflunomide",
                                            "methotrexate"),
                         name = "sulfasalazine") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(0, 0),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "leflunomide",
                                            "methotrexate"),
                         name = "sulfasalazine")

# censor at other drug if started before cohort end (i.e. combinations)
cdm$sulfasalazine <- cdm$sulfasalazine |>
  addCohortIntersectDate(targetCohortTable = "csdmards",
                         targetCohortId =  c("hydroxychloroquine",
                                             "leflunomide",
                                             "methotrexate"),
                         nameStyle = "{cohort_name}",
                         order = "first") |>
  mutate(other_csdmard = pmin(hydroxychloroquine,
                              leflunomide,
                              methotrexate)) |>
  exitAtFirstDate(dateColumns = c("cohort_end_date",
                                  "other_csdmard"),
                  returnReason = TRUE,
                  name = "sulfasalazine")

logMessage(message = " -- bind csdmard cohorts")
cdm <- bind(cdm$hydroxychloroquine,
            cdm$leflunomide,
            cdm$methotrexate,
            cdm$sulfasalazine,
            name = "csdmard_study")

# any csdmard cohort -----
logMessage(message = " -- any csdmard cohort")
cdm$csdmard_study_cohorts <- cdm$csdmard_study |>
  unionCohorts(cohortName = "any_csdmard",
               keepOriginalCohorts = TRUE,
               name = "csdmard_study_cohorts") |>
  unionCohorts(cohortName = "ssz_lef_hcq", cohortId = c("sulfasalazine", "leflunomide", "hydroxychloroquine"),
               keepOriginalCohorts = TRUE,
               name = "csdmard_study_cohorts")

attr(cdm$csdmard_study_cohorts, "cohort_codelist") <- attr(cdm$csdmard_study_cohorts, "cohort_codelist") |>
  dplyr::filter(codelist_type == "index event")

new_treatment_cols <- c("hydroxychloroquine", "leflunomide", "methotrexate", "sulfasalazine", "other_csdmard")
cdm$csdmard_study_cohorts <- cdm$csdmard_study_cohorts |>
  addDeathDays(deathDaysName = "days_to_death",
               name = "csdmard_study_cohorts") |>
  addFutureObservation(futureObservationName = "days_to_eoo",
                       name = "csdmard_study_cohorts") |>
  mutate(days_to_other_csdmard = clock::date_count_between(start = .data$cohort_start_date, end = .data$other_csdmard, precision = "day"),
    days_to_death = coalesce(.data$days_to_death, 9999999),
    days_to_eoo = coalesce(.data$days_to_eoo, 9999999),
    days_to_other_csdmard = coalesce(.data$days_to_other_csdmard, 9999999),
    follow_up_days = case_when(
      (.data$days_to_death <= .data$days_to_eoo) & (.data$days_to_death <= .data$days_to_other_csdmard) ~ .data$days_to_death,
      (.data$days_to_eoo   <= .data$days_to_other_csdmard) ~ .data$days_to_eoo,
      TRUE ~ .data$days_to_other_csdmard
    ),
    reason_of_censor = case_when(
      (.data$days_to_death <= .data$days_to_other_csdmard) |  (.data$days_to_eoo <= .data$days_to_other_csdmard) ~ "end_of_observation",
      TRUE ~ "other_csdmard"
    )
  ) |>
  select(-"days_to_death", -"days_to_eoo", -"days_to_other_csdmard", -all_of(new_treatment_cols)) |>
  compute(name = "csdmard_study_cohorts")




#ADD CO-MORB COHORTS - INC/ PREV STUDY

# Comorbidities cohorts
como_codes <- importCodelist(here::here("codelist", "Comorbidities", "Comorbidities"), type = "csv")

cdm$com_cohort <- conceptCohort(cdm,
                                conceptSet = como_codes,
                                name = "com_cohort",
                                subsetCohort = "csdmard_study_cohorts",
                                subsetCohortId = "any_csdmard"
)

### add logic co-morbs here
# ---- CHD cohort (Coronary Heart Disease composite) ---------------------------
#' Create a CHD cohort by combining CAD NOS, myocardial infarction,
#' stable angina (broad), and unstable angina into a single union cohort.
chd_codelist <- importCodelist(path = here::here("codelist", "Comorbidities", "CHD"), type = "csv")
chd_codelist <- unionCodelists(chd_codelist)

cdm$chd <- conceptCohort(
  cdm = cdm,
  conceptSet = chd_codelist,
  name = "chd",
  exit = "event_start_date",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)


# ---- Hypercholesterolaemia cohort --------------------------------------------
#' Create a Hypercholesterolaemia cohort:
#'   Condition codes OR total cholesterol >= 240 mg/dL (>= 6.2 mmol/L) OR
#'   LDL cholesterol >= 160 mg/dL (>= 4.14 mmol/L)

hyp_codelist <- importCodelist(path = here::here("codelist", "Comorbidities", "Hypercholesterolaemia"), type = "csv")
cond_ids <- hyp_codelist["hypercholesterolemia_condition"]
tc_ids <- hyp_codelist["total cholesterol"]
ldl_ids <- hyp_codelist["ldl cholesterol"]

# Condition-based
cdm$hyperchol_cond <- conceptCohort(
  cdm = cdm,
  conceptSet = cond_ids,
  name = "hyperchol_cond",
  exit = "event_start_date",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# Total cholesterol >= 240 mg/dL (unit 8840) or >= 6.2 mmol/L (unit 8753)
cdm$hyperchol_tc <- measurementCohort(
  cdm = cdm,
  conceptSet = tc_ids,
  valueAsNumber = list("hyperchol_tc" = list("8840" = c(240, Inf), "8753" = c(6.2, Inf))),
  name = "hyperchol_tc",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# LDL cholesterol >= 160 mg/dL (unit 8840) or >= 4.14 mmol/L (unit 8753)
cdm$hyperchol_ldl <- measurementCohort(
  cdm = cdm,
  conceptSet = ldl_ids,
  valueAsNumber = list("hyperchol_ldl" = list("8840" = c(160, Inf), "8753" = c(4.14, Inf))),
  name = "hyperchol_ldl",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

cdm <- omopgenerics::bind(
  cdm$hyperchol_cond, cdm$hyperchol_tc, cdm$hyperchol_ldl,
  name = "hypercholesterolaemia_tmp"
)
cdm$hypercholesterolaemia <- cdm$hypercholesterolaemia_tmp |>
  unionCohorts(
    cohortName = "hypercholesterolaemia",
    name = "hypercholesterolaemia",
    keepOriginalCohorts = FALSE
  )

# ---- Dyslipidemia cohort -----------------------------------------------------
#' Create a Dyslipidemia cohort:
#'   Condition codes (dyslipidemia OR hypercholesterolaemia) OR
#'   total cholesterol >= 240 mg/dL (>= 6.2 mmol/L) OR
#'   LDL >= 160 mg/dL (>= 4.14 mmol/L) OR
#'   triglycerides >= 200 mg/dL (>= 2.3 mmol/L) OR
#'   HDL < 40 mg/dL (< 1.03 mmol/L)
#'

dyslip_codelist <- importCodelist(path = here::here("codelist", "Comorbidities", "Dyslipidemia"), type = "csv")

dyslip_ids <- dyslip_codelist["dyslipidemia"]
hyperchol_ids <- dyslip_codelist["hypercholesterolemia_condition"]
tc_ids <- dyslip_codelist["total cholesterol"]
ldl_ids <- dyslip_codelist["ldl cholesterol"]
trig_ids <- dyslip_codelist["triglyceride"]
hdl_ids <- dyslip_codelist["hdl cholesterol"]

cond_ids <- unionCodelists(c(dyslip_ids, hyperchol_ids))

# Condition-based
cdm$dyslip_cond <- conceptCohort(
  cdm = cdm,
  conceptSet = cond_ids,
  name = "dyslip_cond",
  exit = "event_start_date",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# Total cholesterol >= 240 mg/dL or >= 6.2 mmol/L
cdm$dyslip_tc <- measurementCohort(
  cdm = cdm,
  conceptSet = tc_ids,
  valueAsNumber = list("dyslip_tc" = list("8840" = c(240, Inf), "8753" = c(6.2, Inf))),
  name = "dyslip_tc",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# LDL >= 160 mg/dL or >= 4.14 mmol/L
cdm$dyslip_ldl <- measurementCohort(
  cdm = cdm,
  conceptSet = ldl_ids,
  valueAsNumber = list("dyslip_ldl" = list("8840" = c(160, Inf), "8753" = c(4.14, Inf))),
  name = "dyslip_ldl",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# Triglycerides >= 200 mg/dL or >= 2.3 mmol/L
cdm$dyslip_trig <- measurementCohort(
  cdm = cdm,
  conceptSet = trig_ids,
  valueAsNumber = list("dyslip_trig" = list("8840" = c(200, Inf), "8753" = c(2.3, Inf))),
  name = "dyslip_trig",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# HDL < 40 mg/dL or < 1.03 mmol/L
cdm$dyslip_hdl <- measurementCohort(
  cdm = cdm,
  conceptSet = hdl_ids,
  valueAsNumber = list("dyslip_hdl" = list("8840" = c(0, 39.99), "8753" = c(0, 1.0299))),
  name = "dyslip_hdl",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# Union all
cdm <- omopgenerics::bind(
  cdm$dyslip_cond, cdm$dyslip_tc, cdm$dyslip_ldl, cdm$dyslip_trig, cdm$dyslip_hdl,
  name = "dyslipidemia_tmp"
)
cdm$dyslipidemia <- cdm$dyslipidemia_tmp |>
  unionCohorts(
    cohortName = "dyslipidemia",
    name = "dyslipidemia",
    keepOriginalCohorts = FALSE
  )


# ---- Obesity cohort ----------------------------------------------------------
#' Generates an obesity cohort based on disease codes.
#' This cohort contains all entries of obesity disease codes (start date == end_date)
#' for a subject.
#'
obesity_codelist <- importCodelist(path = here::here("codelist", "Comorbidities", "Obesity"), type = "csv")
cond_ids <- obesity_codelist["obesity_condition"]

cdm$obesity_cond <- conceptCohort(
  cdm = cdm,
  conceptSet = cond_ids,
  name = "obesity_cond",
  exit = "event_start_date",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# create BMI cohort from measurement concept IDs
measurementConceptIds <- unname(unlist(obesity_codelist["obesity_measurement"]))

cdm$bmi_cohort <- conceptCohort(
  cdm = cdm,
  conceptSet = list(bmi = measurementConceptIds),
  name = "bmi_cohort",
  exit = "event_start_date",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)


# Subset measurements table to BMI measurements
cdm$filtered_measurement <- cdm$measurement %>%
  dplyr::filter(
    measurement_concept_id %in% measurementConceptIds,
    !is.na(value_as_number)
  ) %>%
  dplyr::compute(name = "filtered_measurement")

# inner join with BMI cohort
cdm$bmi_cohort <- cdm$bmi_cohort %>%
  dplyr::inner_join(
    cdm$filtered_measurement |>
      select("subject_id" = "person_id", "cohort_start_date" = "measurement_date", "value_as_number"),
    by = c("subject_id", "cohort_start_date")
  ) %>%
  dplyr::compute(name = "bmi_cohort")


cdm$bmi_cohort <- cdm$bmi_cohort %>%
  filter(value_as_number >= 30) |>
  select("cohort_definition_id", "subject_id", "cohort_start_date", "cohort_end_date") |>
  distinct() |>
  dplyr::compute(name = "bmi_cohort")

# keep only BMI measurements classified as obese

# Combine into single obesity cohort
cdm <- omopgenerics::bind(cdm$obesity_cond, cdm$bmi_cohort, name = "obesity_combined")
cdm$obesity <- cdm$obesity_combined |>
  unionCohorts(
    cohortName = "obesity",
    name = "obesity",
    keepOriginalCohorts = FALSE
  )

cdm <- bind(cdm$com_cohort, cdm$obesity, cdm$dyslipidemia, cdm$hypercholesterolaemia, cdm$chd, name = "com_cohort")


# individuals were required to have at least 365 days of continuous registration prior to cohort entry




codelist_by_route <- codelist_drugs |> stratifyByRouteCategory(cdm = cdm)

cdm$csdmard_by_route <- conceptCohort(cdm = cdm,
                                      conceptSet = codelist_by_route,
                                      name = "csdmard_by_route",
                                      subsetCohort = "csdmard_study_cohorts",
                                      subsetCohortId = "any_csdmard")

