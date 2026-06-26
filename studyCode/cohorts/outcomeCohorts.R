codelist_outcome <- importCodelist(type="csv", path=here("codelist", "Outcome"))


### Liver toxicity ----
cdm$abnormal_liver_function <- conceptCohort(cdm,
                                    conceptSet = codelist_outcome["abnormal_liver_function"],
                                    subsetCohort = "csdmard_study_cohorts",
                                    name = "abnormal_liver_function"
                                    )

cdm$alt <- measurementCohort(cdm,
                             conceptSet = codelist_outcome["ALT"],
                             name = "alt",
                             subsetCohort = "csdmard_study_cohorts",
                             valueAsNumber = list("alt>100" = list("8923" = c(100, Inf),
                                                                "8645" = c(100000, Inf),
                                                                "8923" = c(100000, Inf)))


                                             )

cdm$ast <- measurementCohort(cdm,
                             conceptSet = codelist_outcome["AST"],
                             name = "ast",
                             subsetCohort = "csdmard_study_cohorts",
                             valueAsNumber = list("ast>100" = list("8923" = c(100, Inf),
                                                                "8645" = c(100000, Inf),
                                                                "8923" = c(100000, Inf)))


)
cdm <- bind(cdm$abnormal_liver_function, cdm$alt, cdm$ast, name = "liver_toxicity")

### Low leucocytes or white blood cells ----
cdm$leucocyte_count <-  measurementCohort(cdm,
                                          conceptSet = codelist_outcome["Leucocyte"],
                                          name = "leucocyte_count",
                                          subsetCohort = "csdmard_study_cohorts",
                                          valueAsNumber = list("leucocyte<3.5" = list("9444" = c(0, 3.5),
                                                                            "9445" = c(0, 0.0035),
                                                                            "8734" = c(0, 0.0035),
                                                                            "8816" = c(0, 3.5),
                                                                            "9436" = c(0, 3500))))
cdm$white_blood_cell_count <-  measurementCohort(cdm,
                                             conceptSet = codelist_outcome["White_blood_cell_count"],
                                             name = "white_blood_cell_count",
                                             subsetCohort = "csdmard_study_cohorts",
                                             valueAsNumber = list("white_blood_cell<3.5" = list("9444" = c(0,3.5 ),
                                                                               "9445" = c(0,0.0035 ),
                                                                               "9435" = c(0,3500000 ),
                                                                               "8816" = c(0, 3.5),
                                                                               "9442" = c(0,3500 ),
                                                                               "8734" = c(0, 0.0035),
                                                                               "9436" = c(0, 3500)
                                                                          )))
cdm$leukopenia_cond <- conceptCohort(cdm,
                                conceptSet = codelist_outcome["Leukopenia"],
                                subsetCohort = "csdmard_study_cohorts",
                                             name = "leukopenia_cond"
)

cdm <- bind(cdm$white_blood_cell_count, cdm$leucocyte_count, cdm$leukopenia_cond, name = "leukopenia")

### Low neutrophils ----
cdm$neutrophil_count <- measurementCohort(cdm,
                                       conceptSet = codelist_outcome["Neutrophil"],
                                       name = "neutrophil_count",
                                       subsetCohort = "csdmard_study_cohorts",
                                       valueAsNumber = list("neutrophil<1.6" = list("9444" = c(0, 1.6),
                                                                         "9445" = c(0, 0.0016 ),
                                                                         "8816" = c(0, 1.6),
                                                                         "8734" = c(0, 0.0016),
                                                                         "9436" = c(0, 1600)
                                       )))
cdm$neutropenia <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["Neutropenia"],
                                 subsetCohort = "csdmard_study_cohorts",
                                 name = "neutropenia"
)

cdm <- bind(cdm$neutrophil_count, cdm$neutropenia, name = "low_neutrophils")

### Low platelets ----
cdm$platelet_count <- measurementCohort(cdm,
                                          conceptSet = codelist_outcome["Platelet"],
                                          name = "platelet_count",
                                          subsetCohort = "csdmard_study_cohorts",
                                          valueAsNumber = list("platelet<140" = list("9444" = c(0, 140),
                                                                            "9445" = c(0, 0.14),
                                                                            "8816" = c(0, 140),
                                                                            "8734" = c(0, 0.14),
                                                                            "9435" = c(0, 140000000),
                                                                            "9436" = c(0, 140000)
                                          )))
cdm$thrombocytopenia_caused_by_drugs <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["Thrombocytopenia_caused_by_drugs"],
                                 subsetCohort = "csdmard_study_cohorts",
                                 name = "thrombocytopenia_caused_by_drugs"
)


cdm <- bind(cdm$platelet_count, cdm$thrombocytopenia_caused_by_drugs, name = "low_platelets")

### Low lymphocytes ----

cdm$lymphocyte_count <- measurementCohort(cdm,
                                        conceptSet = codelist_outcome["Lymphocyte"],
                                        name = "lymphocyte_count",
                                        subsetCohort = "csdmard_study_cohorts",
                                        valueAsNumber = list("lymphocyte<0.5" = list("9444" = c(0, 0.5),
                                                                          "9445" = c(0, 0.0005),
                                                                          "8816" = c(0, 0.5),
                                                                          "8734" = c(0, 0.0005),
                                                                          "9436" = c(0, 500)
                                        )))
cdm$lymphocytopenia <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["lymphocytopenia"],
                                                      subsetCohort = "csdmard_study_cohorts",
                                                      name = "lymphocytopenia"
)


cdm <- bind(cdm$lymphocyte_count, cdm$lymphocytopenia, name = "low_lymphocytes")

### Low haemoglobin ----

cdm$haemoglobin_count <- measurementCohort(cdm,
                                          conceptSet = codelist_outcome["Haemoglobin"],
                                          name = "haemoglobin_count",
                                          subsetCohort = "csdmard_study_cohorts",
                                          valueAsNumber = list("haemoglobin<10" = list( "8636" = c(0, 100),
                                                                             "8713" = c(0, 10),
                                                                             "8845" = c(0, 1),
                                                                             "8842" = c(0, 1),
                                                                             "8748" = c(0, 1)

                                          )))
cdm$anaemia <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["anemia_broad"],
                                 subsetCohort = "csdmard_study_cohorts",
                                 name = "anaemia"
)


cdm <- bind(cdm$haemoglobin_count, cdm$anaemia, name = "low_haemoglobin")

### Pancytopenia ----
cdm$platelet_count_100 <- measurementCohort(cdm,
                                        conceptSet = codelist_outcome["Platelet"],
                                        name = "platelet_count_100",
                                        subsetCohort = "csdmard_study_cohorts",
                                        valueAsNumber = list("platelet<100" = list("9444" = c(0, 100),
                                                                          "9445" = c(0, 0.10),
                                                                          "8816" = c(0, 100),
                                                                          "8734" = c(0, 0.10),
                                                                          "9435" = c(0, 100000000),
                                                                          "9436" = c(0, 100000)
                                        )))

cdm$white_blood_cell_count_4 <-  measurementCohort(cdm,
                                                 conceptSet = codelist_outcome["White_blood_cell_count"],
                                                 name = "white_blood_cell_count_4",
                                                 subsetCohort = "csdmard_study_cohorts",
                                                 valueAsNumber = list("white_blood_cell<4" = list("9444" = c(0,4 ),
                                                                                    "9445" = c(0,0.0040 ),
                                                                                    "9435" = c(0,4000000 ),
                                                                                    "8816" = c(0, 4),
                                                                                    "9442" = c(0,4000 ),
                                                                                    "8734" = c(0, 0.0040),
                                                                                    "9436" = c(0, 4000)
                                                 )))
cdm$neutrophil_count_1_5 <- measurementCohort(cdm,
                                          conceptSet = codelist_outcome["Neutrophil"],
                                          name = "neutrophil_count_1_5",
                                          subsetCohort = "csdmard_study_cohorts",
                                          valueAsNumber = list("neutrophil<1.5" = list("9444" = c(0, 1.5),
                                                                             "9445" = c(0, 0.0015 ),
                                                                             "8816" = c(0, 1.5),
                                                                             "8734" = c(0, 0.0015),
                                                                             "9436" = c(0, 1500)
                                          )))

cdm <- bind(cdm$neutrophil_count_1_5, cdm$white_blood_cell_count_4, name = "neutrophil_count_or_white_blood_cell_count" )

cdm$pancytopenia <- cdm$haemoglobin_count |>
  requireCohortIntersect(targetCohortTable = "neutrophil_count_or_white_blood_cell_count",
                         intersections = c(1,Inf),
                         window = c(0,0),
                         cohortCombinationCriteria = "any",
                         name = "pancytopenia",
                         targetEndDate = NULL
                         ) |>
  requireCohortIntersect(targetCohortTable = "platelet_count_100",
                         intersections = c(1,Inf),
                         window = c(0,0),
                         cohortCombinationCriteria = "any",
                         name = "pancytopenia",
                         targetEndDate = NULL
  )


