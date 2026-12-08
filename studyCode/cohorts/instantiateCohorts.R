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
  requireAge(ageRange = c(18, 150)) |>
  requireInDateRange(dateRange = study_period,
                     name = "hydroxychloroquine") |>
  requirePriorObservation(365,
                          name = "hydroxychloroquine") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-730, 0),
                         targetEndDate = NULL,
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



# csdmard specific cohorts: leflunomide -----
logMessage(message = " -- leflunomide cohort")
cdm$leflunomide <- cdm$csdmards |>
  subsetCohorts(cohortId = "leflunomide",
                name = "leflunomide") |>
  requireIsFirstEntry(name = "leflunomide") |>
  requireAge(ageRange = c(18, 150)) |>
  requireInDateRange(dateRange = study_period,
                     name = "leflunomide") |>
  requirePriorObservation(365,
                          name = "leflunomide") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-730, 0),
                         targetEndDate = NULL,
                         intersections = c(1, Inf),
                         name = "leflunomide") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, -1),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "methotrexate",
                                            "sulfasalazine"),
                         name = "leflunomide")|>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(0, 0),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "methotrexate",
                                            "sulfasalazine"),
                         name = "leflunomide")




# csdmard specific cohorts: methotrexate -----
logMessage(message = " -- methotrexate cohort")
cdm$methotrexate <- cdm$csdmards |>
  subsetCohorts(cohortId = "methotrexate",
                name = "methotrexate") |>
  requireIsFirstEntry(name = "methotrexate") |>
  requireAge(ageRange = c(18, 150)) |>
  requireInDateRange(dateRange = study_period,
                     name = "methotrexate") |>
  requirePriorObservation(365,
                          name = "methotrexate") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-730, 0),
                         intersections = c(1, Inf),
                         targetEndDate = NULL,
                         name = "methotrexate") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-Inf, -1),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "leflunomide",
                                            "sulfasalazine"),
                         name = "methotrexate") |>
  requireCohortIntersect(targetCohortTable = "csdmards",
                         window = c(-0,0),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "leflunomide",
                                            "sulfasalazine"),
                         name = "methotrexate")





# csdmard specific cohorts: sulfasalazine -----
logMessage(message = " -- sulfasalazine cohort")
cdm$sulfasalazine <- cdm$csdmards |>
  subsetCohorts(cohortId = "sulfasalazine",
                name = "sulfasalazine") |>
  requireIsFirstEntry(name = "sulfasalazine")  |>
  requireAge(ageRange = c(18, 150)) |>
  requireInDateRange(dateRange = study_period,
                     name = "sulfasalazine") |>
  requirePriorObservation(365,
                          name = "sulfasalazine") |>
  requireCohortIntersect(targetCohortTable = "psa",
                         window = c(-730, 0),
                         targetEndDate = NULL,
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
                         window = c(0,0),
                         intersections = c(0,0),
                         targetCohortId = c("hydroxychloroquine",
                                            "leflunomide",
                                            "methotrexate"),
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
  requireFutureObservation(minFutureObservation = 1L)

attr(cdm$csdmard_study_cohorts, "cohort_codelist") <- attr(cdm$csdmard_study_cohorts, "cohort_codelist") |>
  dplyr::filter(codelist_type == "index event")



# Comorbidities cohorts ----

como_codes <- importCodelist(
  here::here("codelist", "Comorbidities", "Comorbidities"),
  type = "csv"
)

codelist_comorbidity_exclude <- importCodelist(
  type = "csv",
  path = here("codelist", "Comorbidities Exclude")
)

# Heart failure source-code exclusion cohort

cdm$heart_failure_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_comorbidity_exclude[
    "heart_failure_source_code_exclude"
  ],
  name = "heart_failure_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# Psoriasis source-code exclusion cohort

cdm$psoriasis_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_comorbidity_exclude[
    "psoriasis_source_code_exclude"
  ],
  name = "psoriasis_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)

# Create comorbidity cohorts and apply exclusions

cdm$com_cohort <- conceptCohort(
  cdm,
  conceptSet = como_codes,
  useSourceFields = TRUE,
  name = "com_cohort",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
) |>
  requireCohortIntersect(
    targetCohortTable = "heart_failure_exclude",
    cohortId = "heart_failure",
    window = c(0, 0),
    intersections = 0L
  ) |>
  requireCohortIntersect(
    targetCohortTable = "psoriasis_exclude",
    cohortId = "psoriasis",
    window = c(0, 0),
    intersections = 0L
  )





# ---- CHD cohort (Coronary Heart Disease composite) ---------------------------
#' Create a CHD cohort by combining CAD NOS, myocardial infarction,
#' stable angina (broad), and unstable angina into a single union cohort.
chd_codelist <- importCodelist(path = here::here("codelist", "Comorbidities", "CHD"), type = "csv")
chd_codelist <- unionCodelists(chd_codelist)
names(chd_codelist) <- "chd"
cdm$chd <- conceptCohort(
  cdm = cdm,
  conceptSet = chd_codelist,
  useSourceFields = TRUE,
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

dyslip_ids <- dyslip_codelist["dyslipidemia_condition"]
hyperchol_ids <- dyslip_codelist["hypercholesterolemia_condition"]
tc_ids <- dyslip_codelist["total cholesterol"]
ldl_ids <- dyslip_codelist["ldl cholesterol"]
trig_ids <- dyslip_codelist["trygliceride"]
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

# Generates an obesity cohort based on disease codes.
# This cohort contains all entries of obesity disease codes
# (start date == end date) for a subject.

obesity_codelist <- importCodelist(
  path = here::here("codelist", "Comorbidities", "Obesity"),
  type = "csv"
)

cond_ids <- obesity_codelist["obesity_condition"]


# Obesity source-code exclusion cohort ----

cdm$obesity_exclude <- conceptCohort(
  cdm = cdm,
  conceptSet = codelist_comorbidity_exclude[
    "obesity_source_code_exclude"
  ],
  name = "obesity_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
)


# Obesity condition cohort ----

cdm$obesity_cond <- conceptCohort(
  cdm = cdm,
  conceptSet = cond_ids,
  useSourceFields = TRUE,
  name = "obesity_cond",
  exit = "event_start_date",
  subsetCohort = "csdmard_study_cohorts",
  subsetCohortId = "any_csdmard"
) |>
  requireCohortIntersect(
    targetCohortTable = "obesity_exclude",
    window = c(0, 0),
    intersections = 0L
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


################

# ============================================================
# Blood-test monitoring cohorts
# FBC and LFT measurement concepts
# ============================================================

blood_test_codelists <- importCodelist(
  type = "csv",
  path = here::here("codelist", "Outcome", "Blood_tests")
)

fbc_names <- c(
  "Haemoglobin_v1",
  "White_blood_cell_count_v1",
  "Leucocyte_v1",
  "Platelet_v1",
  "Neutrophil_v1",
  "Lymphocyte_v1"
)

lft_names <- c(
  "ALT_v1",
  "AST_v1"
)

stopifnot(
  all(c(fbc_names, lft_names) %in% names(blood_test_codelists))
)

fbc_concepts <- unique(as.integer(
  unlist(blood_test_codelists[fbc_names], use.names = FALSE)
))

lft_concepts <- unique(as.integer(
  unlist(blood_test_codelists[lft_names], use.names = FALSE)
))

# Create three codelists
blood_test_concepts <- list(
  fbc = fbc_concepts,
  lft = lft_concepts,
  any_blood_test = unique(c(fbc_concepts, lft_concepts))
)


cdm$blood_test <- CohortConstructor::conceptCohort(
  cdm = cdm,
  conceptSet = blood_test_concepts,
  name = "blood_test",
  exit = "event_start_date",
  overlap = "merge"
)


##################
# Route ----

codelist_by_route <- codelist_drugs |> stratifyByRouteCategory(cdm = cdm)
routes <- names(codelist_by_route) |>
  str_remove("^[^_]+_") |>
  unique()
route_lists <- routes |>
  set_names() |>
  map(function(r) {
    codelist_by_route[str_detect(names(codelist_by_route), paste0("_", r, "$"))] |>
      unlist() |>
      unname() |>
      unique()
  })
cdm$csdmard_by_route <- conceptCohort(cdm = cdm,
                                      conceptSet = route_lists,
                                      name = "csdmard_by_route",
                                      subsetCohort = "csdmard_study_cohorts",
                                      subsetCohortId = "any_csdmard")



# censor for initiation of another csdmard ----

cdm$csdmard_study_cohorts_censored <- cdm$csdmard_study_cohorts |>
  addCohortIntersectDate(targetCohortTable = "csdmards",
                         targetCohortId =  c("hydroxychloroquine",
                                             "leflunomide",
                                             "methotrexate",
                                             "sulfasalazine"
                         ),
                         window = c(1, Inf),
                         nameStyle = "next_{cohort_name}",
                         order = "first",
                         name = "csdmard_study_cohorts_censored") |>
  mutate(other_csdmard = pmin(next_hydroxychloroquine,
                              next_leflunomide,
                              next_methotrexate,
                              next_sulfasalazine,
                              cohort_end_date,
                              na.rm = TRUE),
         switch_drug = case_when(
           other_csdmard == next_hydroxychloroquine ~ "hydroxychloroquine",
           other_csdmard == next_leflunomide ~ "leflunomide",
           other_csdmard == next_methotrexate ~ "methotrexate",
           other_csdmard == next_sulfasalazine ~ "sulfasalazine",
           TRUE ~ "none"
         )) |>
  select(-starts_with("next")) |>
  compute(name = "csdmard_study_cohorts_censored") |>
  exitAtFirstDate(dateColumns = c("cohort_end_date", "other_csdmard"),
                  keepDateColumns = FALSE
  )

# Add characteristics ----
country_source_values <- cdm$location |> distinct(.data$country_source_value) |> pull()
if(!all(is.na(country_source_values))) {
  wales_id <- cdm$location|> dplyr::filter(.data$country_source_value == "Wales") |> dplyr::pull(.data$location_id)
  scotland_id <- cdm$location|> dplyr::filter(.data$country_source_value == "Scotland") |> dplyr::pull(.data$location_id)
  ni_id <- cdm$location|> dplyr::filter(.data$country_source_value == "Northern Ireland") |> dplyr::pull(.data$location_id)
  england_id <- cdm$location|> dplyr::filter(!.data$country_source_value %in% c("Wales", "Scotland", "Northern Ireland")) |> dplyr::pull(.data$location_id)
} else {
  england_regions <- c(
    "East Midlands",
    "North East",
    "South East",
    "West Midlands",
    "London",
    "East of England",
    "North West",
    "South West",
    "Yorkshire and The Humber"
  )

  wales_id <- c()

  scotland_id <- c()

  ni_id <- cdm$location |>
    filter(.data$location_source_value == "Northern Ireland") |>
    pull(.data$location_id)

  england_id <- cdm$location |>
    filter(.data$location_source_value %in% england_regions) |>
    pull(.data$location_id)
}


wales_care_sites <- cdm$care_site |> dplyr::filter(location_id %in% wales_id) |> pull(care_site_id)
scotland_care_sites <- cdm$care_site |> dplyr::filter(location_id %in% scotland_id) |> pull(care_site_id)
ni_care_sites <- cdm$care_site |> dplyr::filter(location_id %in% ni_id) |> pull(care_site_id)
england_care_sites <- cdm$care_site |> dplyr::filter(location_id %in% england_id) |> pull(care_site_id)

bmi_codelist <- importCodelist(here::here("codelist", "Comorbidities", "Obesity", "obesity_measurement.csv"), type = "csv")[[1]]
cdm$individuals_char <- cdm$csdmard_study_cohorts_censored  |>
  addCohortName() |>
  addDemographics(sex = TRUE,
                  age = TRUE,
                  ageGroup = list(
                    "18-24" = c(18, 24),
                    "25-34" = c(25, 34),
                    "35-44" = c(35, 44),
                    "45-54" = c(45, 54),
                    "55-64" = c(55, 64),
                    "65-150" = c(65, 150)
                  ),
                  priorObservation = FALSE,
                  futureObservation = FALSE,
                  name = "individuals_char"
  ) |>
  addCohortIntersectDays(targetCohortTable = "psa",
                         window = c(-Inf, 0),
                         nameStyle = "days_from_first_diagnosis_of_psa",
                         name = "individuals_char" ) |>



addCohortIntersectDays(
  targetCohortTable = "com_cohort",
  targetCohortId = "psoriasis",
  window = c(-Inf, 0),
  nameStyle = "days_from_first_diagnosis_of_psoriasis",
  name = "individuals_char"
) |>

  mutate(days_from_first_diagnosis_of_psa = abs(.data$days_from_first_diagnosis_of_psa),
    days_from_first_diagnosis_of_psoriasis =
      abs(.data$days_from_first_diagnosis_of_psoriasis)
  ) |>


  addCohortIntersectFlag(targetCohortTable = "com_cohort",
                         window = list(c(-Inf, 0)),
                         targetEndDate = NULL,
                         name = "individuals_char") |>
  addConceptIntersectField(
    conceptSet    = list(townsend = 715996L),
    indexDate     = "cohort_start_date",
    field         = "value_as_number",
    window        = list(c(-Inf, 0)),
    order         = "last",
    nameStyle     = "townsend",
    inObservation = FALSE,
    name = "individuals_char"
  ) |>
  left_join(
    cdm$person |>
      dplyr::select("person_id", "race" = "race_source_value"),
    by = c("subject_id" = "person_id")
  ) |>
  compute(name = "individuals_char") |>
  left_join(cdm$observation |>
              filter(observation_concept_id == 903652L,
                     !is.na(.data$value_as_string)) |>
              select("person_id", "observation_date", "smoking_status" = "value_as_string") |>
              distinct(),
            by = join_by(subject_id == person_id, cohort_start_date >= observation_date)
  ) |>
  group_by(subject_id, cohort_definition_id) |>
  filter(is.na(.data$observation_date) | .data$observation_date == max(.data$observation_date)) |>
  mutate(n_ss = n(),
         smoking_status = if_else(n_ss >1, NA_character_, .data$smoking_status) ) |>

  ungroup() |>
  select(-"observation_date", -"n_ss") |>
  distinct() |>
  compute(name = "individuals_char") |>
  left_join(cdm$observation |>
              filter(observation_concept_id == 4042860L,
                     !is.na(.data$value_as_string)) |>
              select("person_id", "observation_date", "alcol_consumption_status" = "value_as_string") |>
              distinct(),
            by = join_by(subject_id == person_id, cohort_start_date >= observation_date)
  ) |>
  group_by(subject_id, cohort_definition_id) |>
  filter(is.na(.data$observation_date) | .data$observation_date == max(.data$observation_date)) |>
  mutate(n_acs = n(),
         alcol_consumption_status = if_else(n_acs >1, NA_character_, .data$alcol_consumption_status) ) |>

  ungroup() |>
  select(-"observation_date", -"n_acs") |>
  distinct() |>
  compute(name = "individuals_char") |>
  left_join(cdm$person |>
              dplyr::select("person_id", "care_site_id"),
            by = c("subject_id" = "person_id")) |>
  mutate(country = dplyr::case_when(
    care_site_id %in% wales_care_sites ~ "Wales",
    care_site_id %in% scotland_care_sites ~ "Scotland",
    care_site_id %in% ni_care_sites ~ "Northern Ireland",
    care_site_id %in% england_care_sites ~ "England",
    TRUE ~ "Missing"
  )) |>
  select(-care_site_id) |>
  compute(name = "individuals_char") |>
  left_join(cdm$measurement |>
              filter(measurement_concept_id %in% bmi_codelist) |>
              select("person_id","measurement_date",  "bmi" = "value_as_number") |>
              distinct(),
            by = join_by(subject_id == person_id, cohort_start_date >= measurement_date)) |>
  group_by(subject_id, cohort_definition_id) |>
  filter(measurement_date == max(measurement_date, na.rm = TRUE) | is.na(measurement_date)) |>
  mutate(n_bmi = n(),
         bmi = if_else(n_bmi >1, NA_real_, .data$bmi) ) |>

  ungroup() |>
  select(-"measurement_date", -"n_bmi") |>
  distinct() |>
  compute(name = "individuals_char") |>
  ungroup() |>
  addCategories(variable = "bmi",
                missingCategoryValue = "Missing",
                categories = list("bmi_category" = list(
                  "BMI <25" = c(0, 25),
                  "Overweight" = c(25, 30),
                  "Obesity class 1" = c(30, 35),
                  "Obesity calss 2" = c(35, 40),
                  "Obesity calss 3" = c(40, Inf)

                )),
                includeUpperBound = FALSE,
                name = "individuals_char"
  ) |>
  mutate(townsend = as.character(.data$townsend),
         townsend = coalesce(.data$townsend, "Missing"),
         race = coalesce(.data$race, "Missing"),
         smoking_status = coalesce(.data$smoking_status, "Missing"),
         alcol_consumption_status = coalesce(.data$alcol_consumption_status, "Missing"),
         country = coalesce(.data$country, "Missing"),
         bmi_category = coalesce(.data$bmi_category, "Missing"),
         year = clock::get_year(.data$cohort_start_date)
  ) |>
  compute(name = "individuals_char") |>
  addCategories(variable = "year",
                missingCategoryValue = "Missing",
                categories = list("year_group" = list(
                  "<2000" = c(0, 1999),
                  "2000-2009" = c(2000, 2009),
                  "2010-2019" = c(2010, 2019),
                  "2020-2022" = c(2020, 2022),
                  ">2022" = c(2023, Inf)
                )),

                name = "individuals_char"
  ) |>
  select(-"cohort_start_date", -"cohort_end_date", -"cohort_definition_id", -"year") |>
  compute(name = "individuals_char")

