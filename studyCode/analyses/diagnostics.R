

results[["outcome_orphan_codes"]] <- summariseOrphanCodes(codelist_infections, cdm)

results[["outcome_code_use"]] <- summariseCohortCodeUse(cdm, cohortTable = "outcome_cohorts", x = c(codelist_infections, codelist_outcome))


results[["cohort_counts"]] <- summariseCohortCount(cdm$outcome_cohorts)
