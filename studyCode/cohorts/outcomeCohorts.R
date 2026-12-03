codelist_outcome <- importCodelist(type="csv", path=here("codelist", "Outcome", "Blood_tests"))
names(codelist_outcome) <- str_to_snake(gsub("_v[0-9]+$", "", names(codelist_outcome)))

codelist_exclude <- importCodelist(type="csv", path=here("codelist", "Outcome-Exclude"))


### Elevated liver transaminases ----

# Abnormal liver function source-code exclusion cohort

cdm$abnormal_liver_function_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "abnormal_liver_function_source_code_exclude"
  ],
  name = "abnormal_liver_function_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# Condition code for abnormal liver function

cdm$abnormal_liver_function <- conceptCohort(
  cdm,
  conceptSet = codelist_outcome["abnormal_liver_function"],
  subsetCohort = "tte_study_matched",
  name = "abnormal_liver_function"
) |>
  requireCohortIntersect(
    targetCohortTable = "abnormal_liver_function_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


# ALT source-code exclusion cohort

cdm$alt_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude["alt_source_code_exclude"],
  name = "alt_exclude",
  useSourceFields = TRUE,
  table = "measurement", #NEW LINE ADDED - LET CECI KNOW
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# ALT >100 IU/L

cdm$alt <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["alt"],
  name = "alt",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "alt_100" = list(
      "8923" = c(100 + 1e-10, Inf),
      "8645" = c(100 + 1e-10, Inf)
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "alt_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


# AST source-code exclusion cohort

cdm$ast_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude["ast_source_code_exclude"],
  name = "ast_exclude",
  useSourceFields = TRUE,
  table = "measurement", #NEW LINE ADDED - LET CECI KNOW
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# AST >100 IU/L

cdm$ast <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["ast"],
  name = "ast",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "ast_100" = list(
      "8923" = c(100 + 1e-10, Inf),
      "8645" = c(100 + 1e-10, Inf)
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "ast_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


# Combine liver toxicity outcomes

cdm <- bind(
  cdm$abnormal_liver_function,
  cdm$alt,
  cdm$ast,
  name = "liver_toxicity"
)

cdm$liver_toxicity <- cdm$liver_toxicity |>
  unionCohorts(cohortName = "liver_toxicity")



### Low leucocytes or white blood cells ----

# Total leucocyte count <3.5 x 10^9/L

cdm$leucocyte_count <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["leucocyte"],
  name = "leucocyte_count",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "leucocyte<3.5" = list(
      "9444" = c(0, 3.5 - 1e-10),
      "44777588" = c(0, 3.5 - 1e-10), # NEW AURUM
      "8816" = c(0, 3.5 - 1e-10),
      "8785" = c(0, 3500 - 1e-10)
    )
  )
)


# White blood cell count source-code exclusion cohort

cdm$white_blood_cell_count_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "whitebloodcellcount_source_code_exclude"
  ],
  name = "white_blood_cell_count_exclude",
  useSourceFields = TRUE,
  table = "measurement", #NEW LINE ADDED - LET CECI KNOW
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# White blood cell count <3.5 x 10^9/L

cdm$white_blood_cell_count <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["white_blood_cell_count"],
  name = "white_blood_cell_count",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "white_blood_cell<3.5" = list(
      "9444" = c(0, 3.5 - 1e-10),
      "44777588" = c(0, 3.5 - 1e-10), # NEW AURUM
      "8816" = c(0, 3.5 - 1e-10),
      "8848" = c(0, 3.5 - 1e-10)      # NEW AURUM
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "white_blood_cell_count_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


# Leukopenia source-code exclusion cohort

cdm$leukopenia_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "leukopenia_source_code_exclude"
  ],
  name = "leukopenia_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# Leukopenia diagnostic codes

cdm$leukopenia_cond <- conceptCohort(
  cdm,
  conceptSet = codelist_outcome["leukopenia"],
  subsetCohort = "tte_study_matched",
  name = "leukopenia_cond"
) |>
  requireCohortIntersect(
    targetCohortTable = "leukopenia_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


# Combine measurement and diagnostic cohorts

cdm <- bind(
  cdm$white_blood_cell_count,
  cdm$leucocyte_count,
  cdm$leukopenia_cond,
  name = "leukopenia"
)

cdm$leukopenia <- cdm$leukopenia |>
  unionCohorts(cohortName = "leukopenia")



### Low neutrophils ----

# Neutrophil source-code exclusion cohort

cdm$neutrophil_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "neutrophil_source_code_exclude"
  ],
  name = "neutrophil_exclude",
  useSourceFields = TRUE,
  table = "measurement", #NEW LINE ADDED - LET CECI KNOW
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


cdm$neutrophil_count <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["neutrophil"],
  name = "neutrophil_count",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "neutrophil<1.6" = list(
      "9444" = c(0, 1.6 - 1e-10),
      "44777588" = c(0, 1.6 - 1e-10), # AURUM
      "8848" = c(0, 1.6 - 1e-10)      # AURUM
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "neutrophil_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


# Neutropenia source-code exclusion cohort

cdm$neutropenia_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "neutropenia_source_code_exclude"
  ],
  name = "neutropenia_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# Neutropenia diagnostic codes

cdm$neutropenia <- conceptCohort(
  cdm,
  conceptSet = codelist_outcome["neutropenia"],
  subsetCohort = "tte_study_matched",
  name = "neutropenia"
) |>
  requireCohortIntersect(
    targetCohortTable = "neutropenia_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


# Combine laboratory and diagnostic outcomes

cdm <- bind(
  cdm$neutrophil_count,
  cdm$neutropenia,
  name = "low_neutrophils"
)

cdm$low_neutrophils <- cdm$low_neutrophils |>
  unionCohorts(cohortName = "low_neutrophils")


### Low platelets ----

# Platelet source-code exclusion cohort

cdm$platelets_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "platelets_source_code_exclude"
  ],
  name = "platelets_exclude",
  useSourceFields = TRUE,
  table = "measurement", #NEW LINE ADDED - LET CECI KNOW
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


cdm$platelet_count <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["platelet"],
  name = "platelet_count",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "platelet<140" = list(
      "9444" = c(0, 140 - 1e-10),
      "44777588" = c(0, 140 - 1e-10), # NEW AURUM
      "8848" = c(0, 140 - 1e-10),     # NEW AURUM
      "8816" = c(0, 140 - 1e-10)
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "platelets_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


# Thrombocytopenia source-code exclusion cohort

cdm$thrombocytopenia_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "thrombocytopeniacausedbydrugs_source_code_exclude"
  ],
  name = "thrombocytopenia_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# Condition code for thrombocytopenia caused by drugs

cdm$thrombocytopenia_caused_by_drugs <- conceptCohort(
  cdm,
  conceptSet = codelist_outcome[
    "thrombocytopenia_caused_by_drugs"
  ],
  name = "thrombocytopenia_caused_by_drugs",
  subsetCohort = "tte_study_matched"
) |>
  requireCohortIntersect(
    targetCohortTable = "thrombocytopenia_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


cdm <- bind(
  cdm$platelet_count,
  cdm$thrombocytopenia_caused_by_drugs,
  name = "low_platelets"
)

cdm$low_platelets <- cdm$low_platelets |>
  unionCohorts(cohortName = "low_platelets")



### Low lymphocytes ----

# Lymphocyte source-code exclusion cohort

cdm$lymphocyte_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "lymphocyte_source_code_exclude"
  ],
  name = "lymphocyte_exclude",
  useSourceFields = TRUE,
  table = "measurement", #NEW LINE ADDED - LET CECI KNOW
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


cdm$lymphocyte_count <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["lymphocyte"],
  name = "lymphocyte_count",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "lymphocyte_0_5" = list(
      "9444" = c(0, 0.5 - 1e-10),
      "44777588" = c(0, 0.5 - 1e-10),
      "8848" = c(0, 0.5 - 1e-10)
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "lymphocyte_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


cdm$lymphocytopenia <- conceptCohort(
  cdm,
  conceptSet = codelist_outcome["lymphocytopenia"],
  subsetCohort = "tte_study_matched",
  name = "lymphocytopenia"
)


cdm <- bind(
  cdm$lymphocyte_count,
  cdm$lymphocytopenia,
  name = "low_lymphocytes"
)

cdm$low_lymphocytes <- cdm$low_lymphocytes |>
  unionCohorts(cohortName = "low_lymphocytes")



### Low haemoglobin ----

# Haemoglobin source-code exclusion cohort

cdm$haemoglobin_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "haemoglobin_source_code_exclude"
  ],
  name = "haemoglobin_exclude",
  useSourceFields = TRUE,
  table = "measurement", #NEW LINE ADDED - LET CECI KNOW
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


cdm$haemoglobin_count <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["haemoglobin"],
  name = "haemoglobin_count",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "haemoglobin<10" = list(
      "8636" = c(0, 100 - 1e-10),
      "8713" = c(0, 10 - 1e-10)
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "haemoglobin_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


cdm$anaemia <- conceptCohort(
  cdm,
  conceptSet = codelist_outcome["anemia_broad"],
  subsetCohort = "tte_study_matched",
  name = "anaemia"
)


cdm <- bind(
  cdm$haemoglobin_count,
  cdm$anaemia,
  name = "low_haemoglobin"
)

cdm$low_haemoglobin <- cdm$low_haemoglobin |>
  unionCohorts(cohortName = "low_haemoglobin")




### Pancytopenia ----

cdm$platelet_count_100 <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["platelet"],
  name = "platelet_count_100",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "platelet<100" = list(
      "9444" = c(0, 100 - 1e-10),
      "44777588" = c(0, 100 - 1e-10),
      "8848" = c(0, 100 - 1e-10),
      "8816" = c(0, 100 - 1e-10)
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "platelets_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )




cdm$white_blood_cell_count_4 <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["white_blood_cell_count"],
  name = "white_blood_cell_count_4",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "white_blood_cell_4" = list(
      "9444" = c(0, 4 - 1e-10),
      "44777588" = c(0, 4 - 1e-10),
      "8848" = c(0, 4 - 1e-10),
      "8816" = c(0, 4 - 1e-10)
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "white_blood_cell_count_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )




cdm$neutrophil_count_1_5 <- measurementCohort(
  cdm,
  conceptSet = codelist_outcome["neutrophil"],
  name = "neutrophil_count_1_5",
  subsetCohort = "tte_study_matched",
  valueAsNumber = list(
    "neutrophil_1_5" = list(
      "9444" = c(0, 1.5 - 1e-10),
      "44777588" = c(0, 1.5 - 1e-10),
      "8848" = c(0, 1.5 - 1e-10)
    )
  )
) |>
  requireCohortIntersect(
    targetCohortTable = "neutrophil_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


cdm <- bind(
  cdm$neutrophil_count_1_5,
  cdm$white_blood_cell_count_4,
  name = "neutrophil_count_or_white_blood_cell_count"
)




cdm$pancytopenia_lab <- cdm$haemoglobin_count |>

  requireCohortIntersect(
    targetCohortTable =
      "neutrophil_count_or_white_blood_cell_count",
    intersections = c(1, Inf),
    window = c(0, 0),
    cohortCombinationCriteria = "any",
    name = "pancytopenia_lab",
    targetEndDate = NULL
  ) |>

  requireCohortIntersect(
    targetCohortTable = "platelet_count_100",
    intersections = c(1, Inf),
    window = c(0, 0),
    cohortCombinationCriteria = "any",
    name = "pancytopenia_lab",
    targetEndDate = NULL
  ) |>
  renameCohort(newCohortName = "pancytopenia_lab")



# Pancytopenia source-code exclusion cohort

cdm$pancytopenia_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "pancytopenia_source_code_exclude"
  ],
  name = "pancytopenia_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# Pancytopenia diagnostic codes

cdm$pancytopenia_cond <- conceptCohort(
  cdm,
  conceptSet = codelist_outcome["pancytopenia"],
  name = "pancytopenia_cond",
  subsetCohort = "tte_study_matched"
) |>
  requireCohortIntersect(
    targetCohortTable = "pancytopenia_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )



# Combine laboratory and diagnostic pancytopenia

cdm <- bind(
  cdm$pancytopenia_lab,
  cdm$pancytopenia_cond,
  name = "pancytopenia"
)

cdm$pancytopenia <- cdm$pancytopenia |>
  unionCohorts(cohortName = "pancytopenia")



cdm <- bind(
  cdm$liver_toxicity,
  cdm$leukopenia,
  cdm$low_neutrophils,
  cdm$low_platelets,
  cdm$low_lymphocytes,
  cdm$low_haemoglobin,
  cdm$pancytopenia,
  name = "abnormal_blood_test"
)

cdm$abnormal_blood_test <- cdm$abnormal_blood_test |>
  unionCohorts(
    cohortId = c(
      "leukopenia",
      "low_neutrophils",
      "low_platelets",
      "low_lymphocytes",
      "low_haemoglobin",
      "pancytopenia"
    ),
    cohortName = "any_abnormal_haem_blood_test",
    keepOriginalCohorts = TRUE
  )


# Infections cohorts ----

codelist_infections <- importCodelist(
  path = here("codelist", "Outcome", "Infections")
)


# GI infection source-code exclusion cohort

cdm$gi_infection_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "gi_infection_source_code_exclude"
  ],
  name = "gi_infection_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# Create the four infection cohorts

cdm$infections <- conceptCohort(
  cdm,
  conceptSet = codelist_infections,
  name = "infections",
  subsetCohort = "tte_study_matched"
)


# Apply GI infection source-code exclusion
# Only to gastrointestinal_infection

cdm$infections <- cdm$infections |>
  requireCohortIntersect(
    targetCohortTable = "gi_infection_exclude",
    cohortId = "gastrointestinal_infection",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


# Combine all four infection outcomes

cdm$infections <- cdm$infections |>
  unionCohorts(
    cohortName = "any_infection",
    keepOriginalCohorts = TRUE
  )


# Bind all together ----

cdm <- bind(
  cdm$abnormal_blood_test,
  cdm$infections,
  name = "short_term_outcomes"
)



# Long term outcomes ----

codelist_cld <- importCodelist(
  type = "csv",
  path = here(
    "codelist",
    "Outcome",
    "CLD"
  )
)


cdm$cld <- conceptCohort(
  cdm = cdm,
  conceptSet = codelist_cld,
  subsetCohort = "tte_study_matched",
  name = "cld",
  useSourceFields = TRUE
)






codelist_ild <- importCodelist(
  type = "csv",
  path = here(
    "codelist",
    "Outcome",
    "ILD"
  )
)


# ILD source-code exclusion cohort

cdm$ild_exclude <- conceptCohort(
  cdm,
  conceptSet = codelist_exclude[
    "ild_source_code_exclude"
  ],
  name = "ild_exclude",
  useSourceFields = TRUE,
  exit = "event_start_date",
  subsetCohort = "tte_study_matched"
)


# Interstitial lung disease cohort

cdm$ild <- conceptCohort(
  cdm = cdm,
  conceptSet = codelist_ild,
  subsetCohort = "tte_study_matched",
  name = "ild"
) |>
  requireCohortIntersect(
    targetCohortTable = "ild_exclude",
    # targetEndDate = NULL, # Check with Ceci
    window = c(0, 0),
    intersections = 0L
  )


cdm <- bind(
  cdm$cld,
  cdm$ild,
  name = "long_term_outcomes"
)

