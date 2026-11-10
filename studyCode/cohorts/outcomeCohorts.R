codelist_outcome <- importCodelist(type="csv", path=here("codelist", "Outcome", "Blood_tests"))
names(codelist_outcome) <- str_to_snake(gsub("_v[0-9]+$", "", names(codelist_outcome)))

codelist_exclude <- importCodelist(type="csv", path=here("codelist", "Outcome-Exclude"))
### Liver toxicity ----
cdm$abnormal_liver_function <- conceptCohort(cdm,
                                    conceptSet = codelist_outcome["abnormal_liver_function"],
                                    subsetCohort = "tte_study_matched",
                                    name = "abnormal_liver_function"
                                    )

cdm$alt <- measurementCohort(cdm,
                             conceptSet = codelist_outcome["alt"],
                             name = "alt",
                             subsetCohort = "tte_study_matched",
                             valueAsNumber = list("alt>100" = list("8923" = c(100, Inf),
                                                                "8645" = c(100000, Inf),
                                                                "8923" = c(100000, Inf)))


                                             ) |>
  requireConceptIntersect(conceptSet = codelist_exclude["alt_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)

cdm$ast <- measurementCohort(cdm,
                             conceptSet = codelist_outcome["ast"],
                             name = "ast",
                             subsetCohort = "tte_study_matched",
                             valueAsNumber = list("ast>100" = list("8923" = c(100, Inf),
                                                                "8645" = c(100000, Inf),
                                                                "8923" = c(100000, Inf)))


) |>
  requireConceptIntersect(conceptSet = codelist_exclude["ast_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)

cdm <- bind(cdm$abnormal_liver_function, cdm$alt, cdm$ast, name = "liver_toxicity")

cdm$liver_toxicity <- cdm$liver_toxicity |> unionCohorts(cohortName = "liver_toxicity")
### Low leucocytes or white blood cells ----
cdm$leucocyte_count <-  measurementCohort(cdm,
                                          conceptSet = codelist_outcome["leucocyte"],
                                          name = "leucocyte_count",
                                          subsetCohort = "tte_study_matched",
                                          valueAsNumber = list("leucocyte<3.5" = list("9444" = c(0, 3.5),
                                                                            "9445" = c(0, 0.0035),
                                                                            "8734" = c(0, 0.0035),
                                                                            "8816" = c(0, 3.5),
                                                                            "9436" = c(0, 3500))))
cdm$white_blood_cell_count <-  measurementCohort(cdm,
                                             conceptSet = codelist_outcome["white_blood_cell_count"],
                                             name = "white_blood_cell_count",
                                             subsetCohort = "tte_study_matched",
                                             valueAsNumber = list("white_blood_cell<3.5" = list("9444" = c(0,3.5 ),
                                                                               "9445" = c(0,0.0035 ),
                                                                               "9435" = c(0,3500000 ),
                                                                               "8816" = c(0, 3.5),
                                                                               "9442" = c(0,3500 ),
                                                                               "8734" = c(0, 0.0035),
                                                                               "9436" = c(0, 3500)
                                                                          ))) |>
  requireConceptIntersect(conceptSet = codelist_exclude["whitebloodcellcount_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)


cdm$leukopenia_cond <- conceptCohort(cdm,
                                conceptSet = codelist_outcome["leukopenia"],
                                subsetCohort = "tte_study_matched",
                                             name = "leukopenia_cond"
)

cdm <- bind(cdm$white_blood_cell_count, cdm$leucocyte_count, cdm$leukopenia_cond, name = "leukopenia")
cdm$leukopenia <- cdm$leukopenia |> unionCohorts(cohortName = "leukopenia")

### Low neutrophils ----
cdm$neutrophil_count <- measurementCohort(cdm,
                                       conceptSet = codelist_outcome["neutrophil"],
                                       name = "neutrophil_count",
                                       subsetCohort = "tte_study_matched",
                                       valueAsNumber = list("neutrophil<1.6" = list("9444" = c(0, 1.6),
                                                                         "9445" = c(0, 0.0016 ),
                                                                         "8816" = c(0, 1.6),
                                                                         "8734" = c(0, 0.0016),
                                                                         "9436" = c(0, 1600)
                                       ))) |>
  requireConceptIntersect(conceptSet = codelist_exclude["neutrophil_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)

cdm$neutropenia <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["neutropenia"],
                                 subsetCohort = "tte_study_matched",
                                 name = "neutropenia"
) |>
  requireConceptIntersect(conceptSet = codelist_exclude["neutropenia_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)

cdm <- bind(cdm$neutrophil_count, cdm$neutropenia, name = "low_neutrophils")
cdm$low_neutrophils <- cdm$low_neutrophils |> unionCohorts(cohortName = "low_neutrophils")

### Low platelets ----
cdm$platelet_count <- measurementCohort(cdm,
                                          conceptSet = codelist_outcome["platelet"],
                                          name = "platelet_count",
                                          subsetCohort = "tte_study_matched",
                                          valueAsNumber = list("platelet<140" = list("9444" = c(0, 140),
                                                                            "9445" = c(0, 0.14),
                                                                            "8816" = c(0, 140),
                                                                            "8734" = c(0, 0.14),
                                                                            "9435" = c(0, 140000000),
                                                                            "9436" = c(0, 140000)
                                          ))) |>
  requireConceptIntersect(conceptSet = codelist_exclude["platelets_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)


cdm$thrombocytopenia_caused_by_drugs <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["thrombocytopenia_caused_by_drugs"],
                                 subsetCohort = "tte_study_matched",
                                 name = "thrombocytopenia_caused_by_drugs"
)  |>
  requireConceptIntersect(conceptSet = codelist_exclude["thrombocytopeniacausedbydrugs_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)


cdm <- bind(cdm$platelet_count, cdm$thrombocytopenia_caused_by_drugs, name = "low_platelets")
cdm$low_platelets <- cdm$low_platelets |> unionCohorts(cohortName = "low_platelets")

### Low lymphocytes ----

cdm$lymphocyte_count <- measurementCohort(cdm,
                                        conceptSet = codelist_outcome["lymphocyte"],
                                        name = "lymphocyte_count",
                                        subsetCohort = "tte_study_matched",
                                        valueAsNumber = list("lymphocyte<0.5" = list("9444" = c(0, 0.5),
                                                                          "9445" = c(0, 0.0005),
                                                                          "8816" = c(0, 0.5),
                                                                          "8734" = c(0, 0.0005),
                                                                          "9436" = c(0, 500)
                                        ))) |>
  requireConceptIntersect(conceptSet = codelist_exclude["lymphocyte_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)

cdm$lymphocytopenia <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["lymphocytopenia"],
                                                      subsetCohort = "tte_study_matched",
                                                      name = "lymphocytopenia"
)


cdm <- bind(cdm$lymphocyte_count, cdm$lymphocytopenia, name = "low_lymphocytes")
cdm$low_lymphocytes <- cdm$low_lymphocytes |> unionCohorts(cohortName = "low_lymphocytes")

### Low haemoglobin ----

cdm$haemoglobin_count <- measurementCohort(cdm,
                                          conceptSet = codelist_outcome["haemoglobin"],
                                          name = "haemoglobin_count",
                                          subsetCohort = "tte_study_matched",
                                          valueAsNumber = list("haemoglobin<10" = list( "8636" = c(0, 100),
                                                                             "8713" = c(0, 10),
                                                                             "8845" = c(0, 1),
                                                                             "8842" = c(0, 1),
                                                                             "8748" = c(0, 1)

                                          )))
cdm$anaemia <- conceptCohort(cdm,
                             conceptSet = codelist_outcome["anemia_broad"],
                             subsetCohort = "tte_study_matched",
                             name = "anaemia"
)


cdm <- bind(cdm$haemoglobin_count, cdm$anaemia, name = "low_haemoglobin")
cdm$low_haemoglobin <- cdm$low_haemoglobin |> unionCohorts(cohortName = "low_haemoglobin")



### Pancytopenia ----
cdm$platelet_count_100 <- measurementCohort(cdm,
                                        conceptSet = codelist_outcome["platelet"],
                                        name = "platelet_count_100",
                                        subsetCohort = "tte_study_matched",
                                        valueAsNumber = list("platelet<100" = list("9444" = c(0, 100),
                                                                          "9445" = c(0, 0.10),
                                                                          "8816" = c(0, 100),
                                                                          "8734" = c(0, 0.10),
                                                                          "9435" = c(0, 100000000),
                                                                          "9436" = c(0, 100000)
                                        ))) |>
  requireConceptIntersect(conceptSet = codelist_exclude["platelets_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)

cdm$white_blood_cell_count_4 <-  measurementCohort(cdm,
                                                 conceptSet = codelist_outcome["white_blood_cell_count"],
                                                 name = "white_blood_cell_count_4",
                                                 subsetCohort = "tte_study_matched",
                                                 valueAsNumber = list("white_blood_cell<4" = list("9444" = c(0,4 ),
                                                                                    "9445" = c(0,0.0040 ),
                                                                                    "9435" = c(0,4000000 ),
                                                                                    "8816" = c(0, 4),
                                                                                    "9442" = c(0,4000 ),
                                                                                    "8734" = c(0, 0.0040),
                                                                                    "9436" = c(0, 4000)
                                                 ))) |>
  requireConceptIntersect(conceptSet = codelist_exclude["whitebloodcellcount_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)


cdm$neutrophil_count_1_5 <- measurementCohort(cdm,
                                          conceptSet = codelist_outcome["neutrophil"],
                                          name = "neutrophil_count_1_5",
                                          subsetCohort = "tte_study_matched",
                                          valueAsNumber = list("neutrophil<1.5" = list("9444" = c(0, 1.5),
                                                                             "9445" = c(0, 0.0015 ),
                                                                             "8816" = c(0, 1.5),
                                                                             "8734" = c(0, 0.0015),
                                                                             "9436" = c(0, 1500)
                                          ))) |>
  requireConceptIntersect(conceptSet = codelist_exclude["neutrophil_source_code_exclude"],
                          window = c(0,0),
                          intersections = 0L)

cdm <- bind(cdm$neutrophil_count_1_5, cdm$white_blood_cell_count_4, name = "neutrophil_count_or_white_blood_cell_count" )





cdm$pancytopenia <- cdm$haemoglobin_count |>

  requireCohortIntersect(
    targetCohortTable =
      "neutrophil_count_or_white_blood_cell_count",
    intersections = c(1, Inf),
    window = c(0, 0),
    cohortCombinationCriteria = "any",
    name = "pancytopenia",
    targetEndDate = NULL
  ) |>

  requireCohortIntersect(
    targetCohortTable = "platelet_count_100",
    intersections = c(1, Inf),
    window = c(0, 0),
    cohortCombinationCriteria = "any",
    name = "pancytopenia",
    targetEndDate = NULL
  ) |>
  renameCohort(newCohortName = "pancytopenia")


cdm <- bind(cdm$liver_toxicity, cdm$leukopenia, cdm$low_neutrophils, cdm$low_platelets, cdm$low_lymphocytes, cdm$low_haemoglobin, cdm$pancytopenia, name = "abnormal_blood_test")

cdm$abnormal_blood_test <- cdm$abnormal_blood_test |>
  unionCohorts(cohortId = c("leukopenia", "low_neutrophils", "low_platelets", "low_lymphocytes", "low_haemoglobin", "pancytopenia"),
               cohortName = "any_abnormal_haem_blood_test",
               keepOriginalCohorts = TRUE)

# Infections cohorts ----

codelist_infections <- importCodelist(path = here("codelist", "Outcome", "Infections"))

cdm$infections <- conceptCohort(cdm,
                                conceptSet = codelist_infections,
                                name = "infections",
                                subsetCohort = "tte_study_matched") |>
  unionCohorts(cohortName = "any_infection", keepOriginalCohorts = TRUE)



# Bind all together ----

cdm <- bind( cdm$abnormal_blood_test, cdm$infections, name = "short_term_outcomes")

# long term outcomes ----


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
  name = "cld"
)




codelist_ild <- importCodelist(
  type = "csv",
  path = here(
    "codelist",
    "Outcome",
    "ILD"
  )
)


cdm$ild <- conceptCohort(
  cdm = cdm,
  conceptSet = codelist_ild,
  subsetCohort = "tte_study_matched",
  name = "ild"
)



cdm <- bind(
  cdm$cld,
  cdm$ild,
  name = "long_term_outcomes"
)


# ============================================================
# Blood-test monitoring analysis
# CPRD GOLD: MTX versus SSZ
#
# Follow-up: 2 years
# Periods: Overall, days 1-365, day 366 onwards
#
# Monitoring categories:
#   FBC-related measurement dates
#   LFT-related measurement dates
#
# Includes participants with zero recorded tests
# ============================================================

omopgenerics::logMessage("Blood-test monitoring analysis")

#Import blood-test codelists-------------


blood_test_codelists <- importCodelist(
  type = "csv",
  path = here::here(
    "codelist", "Outcome", "Blood_tests"
  )
)

fbc_names <- c(
  "Haemoglobin_v1",
  "White_blood_cell_count_v1",
  "Leucocyte_v1",
  "Platelet_v1",
  "Neutrophil_v1",
  "Lymphocyte_v1",
  "Eosinophil_v1"
)

lft_names <- c(
  "ALT_v1",
  "AST_v1"
)


fbc_concepts <- unique(as.integer(
  unlist(blood_test_codelists[fbc_names],
         use.names = FALSE)
))

lft_concepts <- unique(as.integer(
  unlist(blood_test_codelists[lft_names],
         use.names = FALSE)
))


######Creating blood test monitoring cohort-------------

cdm$blood_test_monitoring <- conceptCohort(cdm, conceptSet = list(fbc=fbc_concepts, lft=lft_concepts), name="blood_test_monitoring", subsetCohort = "tte_study_matched") |>
  unionCohorts(keepOriginalCohorts = TRUE, cohortName = "any_blood_test")
