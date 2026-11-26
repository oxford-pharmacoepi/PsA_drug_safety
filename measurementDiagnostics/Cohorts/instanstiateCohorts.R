
# Attach existing blood-test monitoring cohort ----

con <- CDMConnector::cdmCon(cdm)

monitoring_table <- dplyr::tbl(
  con,
  dbplyr::in_schema(
    "results",
    "av_av_blood_test_monitoring"
  )
)

monitoring_cdm_table <- omopgenerics::newCdmTable(
  table = monitoring_table,
  src = omopgenerics::cdmSource(cdm),
  name = "blood_test_monitoring"
)

cdm[["blood_test_monitoring"]] <- monitoring_cdm_table

# Retrieve existing blood-test cohort definitions ----

blood_test_cohort_set <- dplyr::tbl(
  con,
  dbplyr::in_schema(
    "results",
    "av_blood_test_monitoring_set"
  )
) |>
  dplyr::collect()


# Retrieve blood-test cohort metadata ----

blood_test_attrition <- dplyr::tbl(
  con,
  dbplyr::in_schema(
    "results",
    "av_blood_test_monitoring_attrition"
  )
) |>
  dplyr::collect()

blood_test_codelist <- dplyr::tbl(
  con,
  dbplyr::in_schema(
    "results",
    "av_blood_test_monitoring_codelist"
  )
) |>
  dplyr::collect()


cdm$blood_test_monitoring <- omopgenerics::newCohortTable(
  table = cdm$blood_test_monitoring,
  cohortSetRef = blood_test_cohort_set,
  cohortAttritionRef = blood_test_attrition,
  cohortCodelistRef = blood_test_codelist
)
