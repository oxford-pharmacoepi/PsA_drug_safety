# ============================================================
# Import codelists for PhenotypeR
# ============================================================

phenotype_dir <- file.path(
  dirname(here::here()),
  "measurementDiagnostics",
  "codelistsPhenotypeR"
)

stopifnot(dir.exists(phenotype_dir))


# ============================================================
# 1. Outcome codelists
# ============================================================

codelist_infections <- importCodelist(
  type = "csv",
  path = file.path(
    phenotype_dir,
    "outcomes",
    "infections"
  )
)

codelist_blood_tests <- importCodelist(
  type = "csv",
  path = file.path(
    phenotype_dir,
    "outcomes",
    "blood_test_abnormalities"
  )
)

codelist_outcomes <- omopgenerics::newCodelist(
  c(
    unclass(codelist_infections),
    unclass(codelist_blood_tests)
  )
)


# ============================================================
# 2. Comorbidity codelists
# ============================================================

codelist_chd <- importCodelist(
  type = "csv",
  path = file.path(
    phenotype_dir,
    "comorbidities",
    "CHD"
  )
)

codelist_general_comorbidities <- importCodelist(
  type = "csv",
  path = file.path(
    phenotype_dir,
    "comorbidities",
    "Comorbidities"
  )
)

codelist_dyslipidemia <- importCodelist(
  type = "csv",
  path = file.path(
    phenotype_dir,
    "comorbidities",
    "Dyslipidemia"
  )
)

codelist_obesity <- importCodelist(
  type = "csv",
  path = file.path(
    phenotype_dir,
    "comorbidities",
    "Obesity"
  )
)

# The three Hypercholesterolaemia codelists
# were confirmed identical to those in Dyslipidemia.
# Therefore, they are not imported twice.

codelist_comorbidities <- omopgenerics::newCodelist(
  c(
    unclass(codelist_chd),
    unclass(codelist_general_comorbidities),
    unclass(codelist_dyslipidemia),
    unclass(codelist_obesity)
  )
)


# ============================================================
# 3. Measurement codelists
# ============================================================

#codelist_measurements <- importCodelist(
#  type = "csv",
#  path = file.path(
#    phenotype_dir,
#    "measurements"
#  )
#)


# ============================================================
# 4. Validate imported codelists
# ============================================================

stopifnot(
  length(codelist_outcomes) == 23,
  length(codelist_comorbidities) == 27,
  length(codelist_measurements) == 9
)

stopifnot(
  anyDuplicated(names(codelist_outcomes)) == 0,
  anyDuplicated(names(codelist_comorbidities)) == 0,
  anyDuplicated(names(codelist_measurements)) == 0
)

message("All PhenotypeR codelists imported successfully.")


# ============================================================
# 5. Create outcome cohorts
# ============================================================

cdm$phenotype_outcomes <- conceptCohort(
  cdm = cdm,
  conceptSet = codelist_outcomes,
  name = "phenotype_outcomes"
) |>
  requireInDateRange(
    dateRange = study_period
  )


# ============================================================
# 6. Create comorbidity cohorts
# ============================================================

cdm$phenotype_comorbidities <- conceptCohort(
  cdm = cdm,
  conceptSet = codelist_comorbidities,
  name = "phenotype_comorbidities"
) |>
  requireInDateRange(
    dateRange = study_period
  )


# ============================================================
# 7. Create measurement cohorts
# ============================================================

#cdm$phenotype_measurements <- conceptCohort(
#  cdm = cdm,
#  conceptSet = codelist_measurements,
#  name = "phenotype_measurements"
#) |>
#  requireInDateRange(
#    dateRange = study_period
#  )

message("PhenotypeR cohorts created successfully.")
