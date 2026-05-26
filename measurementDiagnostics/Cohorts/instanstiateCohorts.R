
codelist <- importCodelist(type="csv", path=here("Codelist"))

# concept cohorts -----
cdm$measurement_cohort <- conceptCohort(cdm, 
                                        conceptSet = codelist, 
                                        name = "measurement_cohort") |>
  requireInDateRange(dateRange = study_period)
  
