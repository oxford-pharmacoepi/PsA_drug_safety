codelist_outcome <- importCodelist(type="csv", path=here("codelist", "Outcome"))

cdm$abnormal_liver_function <- conceptCohort(cdm,
                                    conceptSet = codelist_outcome["abnormal_liver_function"],
                                    subsetCohort = "csdmard_study_cohorts",
                                    name = "abnormal_liver_function"
                                    )

cdm$alt <- measurementCohort(cdm,
                             conceptSet = codelist_outcome["ALT"],
                             name = "alt",
                             subsetCohort = "csdmard_study_cohorts",
                             valueAsNumber = list("high" = list("8923" = c(100, Inf),
                                                                "8645" = c(100000, Inf),
                                                                "8923" = c(100000, Inf)))


                                             )

cdm$ast <- measurementCohort(cdm,
                             conceptSet = codelist_outcome["AST"],
                             name = "ast",
                             subsetCohort = "csdmard_study_cohorts",
                             valueAsNumber = list("high" = list("8923" = c(100, Inf),
                                                                "8645" = c(100000, Inf),
                                                                "8923" = c(100000, Inf)))


)
cdm <- bind(cdm$abnormal_liver_function, cdm$alt, cdm$ast, name = "liver_toxicity")


cdm$leucocyte_count <-  measurementCohort(cdm,
                                          conceptSet = codelist_outcome["Leucocyte"],
                                          name = "leucocyte_count",
                                          subsetCohort = "csdmard_study_cohorts",
                                          valueAsNumber = list("low" = list("9444" = c(0, 3.5),
                                                                            "9445" = c(0, 0.0035),
                                                                            "8734" = c(0, 0.0035),
                                                                            "8816" = c(0, 3.5),
                                                                            "9436" = c(0, 3500))))
cdm$white_blood_cell_count <-  measurementCohort(cdm,
                                             conceptSet = codelist_outcome["White_blood_cell_count"],
                                             name = "white_blood_cell_count",
                                             subsetCohort = "csdmard_study_cohorts",
                                             valueAsNumber = list("low" = list("9444" = c(0,3.5 ),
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

cdm$neutrophil_count <- measurementCohort(cdm,
                                       conceptSet = codelist_outcome["Neutrophil"],
                                       name = "neutrophil_count",
                                       subsetCohort = "csdmard_study_cohorts",
                                       valueAsNumber = list("low" = list("9444" = c(0, 1.6),
                                                                         "9445" = c(0, 0.0016 ),
                                                                         "8816" = c(0, 1.6),
                                                                         "8734" = c(0, 0.0016),
                                                                         "9436" = c(0, 1,600)
                                       )))
cdm$neutropenia <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["Neutropenia"],
                                 subsetCohort = "csdmard_study_cohorts",
                                 name = "neutropenia"
)

cdm <- bind(cdm$neutrophil_count, cdm$neutropenia, name = "low_neutrophils")

cdm$platelet_count <- measurementCohort(cdm,
                                          conceptSet = codelist_outcome["Platelet"],
                                          name = "platelet_count",
                                          subsetCohort = "csdmard_study_cohorts",
                                          valueAsNumber = list("low" = list("9444" = c(0, 140),
                                                                            "9445" = c(0, 0.14),
                                                                            "8816" = c(0, 140),
                                                                            "8734" = c(0, 0.14),
                                                                            "9435" = c(0, 140000000),
                                                                            "9436" = c(0, 140000)
                                          )))
cdm$thrombocytopenia_caused_by_drugs <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["Thrombocytopenia_caused_by_drugs"],
                                 subsetCohort = "csdmard_study_cohorts",
                                 name = "neutropenia"
)


cdm <- bind(cdm$platelet_count, cdm$thrombocytopenia_caused_by_drugs, name = "low_platelets")

cdm$platelet_count <- measurementCohort(cdm,
                                        conceptSet = codelist_outcome["Platelet"],
                                        name = "platelet_count",
                                        subsetCohort = "csdmard_study_cohorts",
                                        valueAsNumber = list("low" = list("9444" = c(0, 140),
                                                                          "9445" = c(0, 0.14),
                                                                          "8816" = c(0, 140),
                                                                          "8734" = c(0, 0.14),
                                                                          "9435" = c(0, 140000000),
                                                                          "9436" = c(0, 140000)
                                        )))
cdm$thrombocytopenia_caused_by_drugs <- conceptCohort(cdm,
                                                      conceptSet = codelist_outcome["Thrombocytopenia_caused_by_drugs"],
                                                      subsetCohort = "csdmard_study_cohorts",
                                                      name = "neutropenia"
)


cdm <- bind(cdm$platelet_count, cdm$thrombocytopenia_caused_by_drugs, name = "pancytopenia")


cdm$lymphocyte_count <- measurementCohort(cdm,
                                        conceptSet = codelist_outcome["Lymphocyte"],
                                        name = "lymphocyte_count",
                                        subsetCohort = "csdmard_study_cohorts",
                                        valueAsNumber = list("low" = list("9444" = c(0, 0.5),
                                                                          "9445" = c(0, 0.0005),
                                                                          "8816" = c(0, 0.5),
                                                                          "8734" = c(0, 0.0005),
                                                                          "9436" = c(0, 500)
                                        )))
cdm$lymphopenia <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["Lymphopenia"],
                                                      subsetCohort = "csdmard_study_cohorts",
                                                      name = "lymphopenia"
)


cdm <- bind(cdm$lymphocyte_count, cdm$lymphopenia, name = "low_lymphocytes")


cdm$haemoglobin_count <- measurementCohort(cdm,
                                          conceptSet = codelist_outcome["Haemoglobin"],
                                          name = "haemoglobin_count",
                                          subsetCohort = "csdmard_study_cohorts",
                                          valueAsNumber = list("low" = list( "8636" = c(0, 100),
                                                                             "8713" = c(0, 10),
                                                                             "8845" = c(0, 1),
                                                                             "8842" = c(0, 1),
                                                                             "8748" = c(0, 1)

                                          )))
cdm$anaemia <- conceptCohort(cdm,
                                 conceptSet = codelist_outcome["Anaemia"],
                                 subsetCohort = "csdmard_study_cohorts",
                                 name = "anaemia"
)


cdm <- bind(cdm$haemoglobin_count, cdm$anaemia, name = "low_haemoglobin")


