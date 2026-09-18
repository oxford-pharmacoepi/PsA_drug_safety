codelist_outcome <- importCodelist(type="csv", path=here("codelist", "Outcome", "Blood_tests"))
names(codelist_outcome) <- str_to_snake(gsub("_v[0-9]+$", "", names(codelist_outcome)))

codelist_exclude <- importCodelist(type="csv", path=here("codelist", "Outcome-Exclude"))
### Liver toxicity ----
cdm$abnormal_liver_function <- conceptCohort(cdm,
                                    conceptSet = codelist_outcome["abnormal_liver_function"],
                                    subsetCohort = "tte_study",
                                    name = "abnormal_liver_function"
                                    )

cdm$alt <- measurementCohort(cdm,
                             conceptSet = codelist_outcome["alt"],
                             name = "alt",
                             subsetCohort = "tte_study",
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
                             subsetCohort = "tte_study",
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
                                          subsetCohort = "tte_study",
                                          valueAsNumber = list("leucocyte<3.5" = list("9444" = c(0, 3.5),
                                                                            "9445" = c(0, 0.0035),
                                                                            "8734" = c(0, 0.0035),
                                                                            "8816" = c(0, 3.5),
                                                                            "9436" = c(0, 3500))))
cdm$white_blood_cell_count <-  measurementCohort(cdm,
                                             conceptSet = codelist_outcome["white_blood_cell_count"],
                                             name = "white_blood_cell_count",
                                             subsetCohort = "tte_study",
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
                                subsetCohort = "tte_study",
                                             name = "leukopenia_cond"
)

cdm <- bind(cdm$white_blood_cell_count, cdm$leucocyte_count, cdm$leukopenia_cond, name = "leukopenia")
cdm$leukopenia <- cdm$leukopenia |> unionCohorts(cohortName = "leukopenia")

### Low neutrophils ----
cdm$neutrophil_count <- measurementCohort(cdm,
                                       conceptSet = codelist_outcome["neutrophil"],
                                       name = "neutrophil_count",
                                       subsetCohort = "tte_study",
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
                                 subsetCohort = "tte_study",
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
                                          subsetCohort = "tte_study",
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
                                 subsetCohort = "tte_study",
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
                                        subsetCohort = "tte_study",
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
                                                      subsetCohort = "tte_study",
                                                      name = "lymphocytopenia"
)


cdm <- bind(cdm$lymphocyte_count, cdm$lymphocytopenia, name = "low_lymphocytes")
cdm$low_lymphocytes <- cdm$low_lymphocytes |> unionCohorts(cohortName = "low_lymphocytes")

### Low haemoglobin ----

cdm$haemoglobin_count <- measurementCohort(cdm,
                                          conceptSet = codelist_outcome["haemoglobin"],
                                          name = "haemoglobin_count",
                                          subsetCohort = "tte_study",
                                          valueAsNumber = list("haemoglobin<10" = list( "8636" = c(0, 100),
                                                                             "8713" = c(0, 10),
                                                                             "8845" = c(0, 1),
                                                                             "8842" = c(0, 1),
                                                                             "8748" = c(0, 1)

                                          )))
cdm$anaemia <- conceptCohort(cdm,
                             conceptSet = codelist_outcome["anemia_broad"],
                             subsetCohort = "tte_study",
                             name = "anaemia"
)


cdm <- bind(cdm$haemoglobin_count, cdm$anaemia, name = "low_haemoglobin")
cdm$low_haemoglobin <- cdm$low_haemoglobin |> unionCohorts(cohortName = "low_haemoglobin")



### Pancytopenia ----
cdm$platelet_count_100 <- measurementCohort(cdm,
                                        conceptSet = codelist_outcome["platelet"],
                                        name = "platelet_count_100",
                                        subsetCohort = "tte_study",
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
                                                 subsetCohort = "tte_study",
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
                                          subsetCohort = "tte_study",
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


# ============================================================
# Pancytopenia
# ============================================================
#
# Definition:
#   haemoglobin <10
#       AND
#   platelets <100
#       AND
#   (WBC <4 OR neutrophils <1.5)
#
# All component abnormalities must occur on the SAME DATE
# (window = 0 to 0 days).

cdm$pancytopenia <- cdm$haemoglobin_count |>

  # Require either low WBC or low neutrophils on the same date
  # as the low haemoglobin measurement.
  requireCohortIntersect(
    targetCohortTable =
      "neutrophil_count_or_white_blood_cell_count",
    intersections = c(1, Inf),
    window = c(0, 0),
    cohortCombinationCriteria = "any",
    name = "pancytopenia",
    targetEndDate = NULL
  ) |>

  # Also require low platelets on that same date.
  requireCohortIntersect(
    targetCohortTable = "platelet_count_100",
    intersections = c(1, Inf),
    window = c(0, 0),
    cohortCombinationCriteria = "any",
    name = "pancytopenia",
    targetEndDate = NULL
  ) |>

  # Explicitly rename the resulting derived cohort.
  #
  # The intersect operations correctly restrict the records but
  # otherwise retain the name/settings of the starting
  # haemoglobin<10 cohort.
  unionCohorts(
    cohortName = "pancytopenia"
  )





cdm <- bind(cdm$liver_toxicity, cdm$leukopenia, cdm$low_neutrophils, cdm$low_platelets, cdm$low_lymphocytes, cdm$low_haemoglobin, cdm$pancytopenia, name = "abnormal_blood_test")

cdm$abnormal_blood_test <- cdm$abnormal_blood_test |>
  unionCohorts(cohortName = "any_abnormal_blood_test", keepOriginalCohorts = TRUE)

# Infections cohorts ----

codelist_infections <- importCodelist(path = here("codelist", "Outcome", "Infections"))

cdm$infections <- conceptCohort(cdm,
                                conceptSet = codelist_infections,
                                name = "infections",
                                subsetCohort = "tte_study") |>
  unionCohorts(cohortName = "any_infection", keepOriginalCohorts = TRUE)



# Bind all together ----

cdm <- bind( cdm$abnormal_blood_test, cdm$infections, name = "short_term_outcomes")

