

results[["outcome_orphan_codes"]] <- summariseOrphanCodes(codelist_infections, cdm)

results[["outcome_code_use"]] <- summariseCohortCodeUse(cdm, cohortTable = "short_term_outcomes", x = c(codelist_infections, codelist_outcome))

results[["cohort_counts"]] <- summariseCohortCount(cdm$short_term_outcomes)

results[["longoutcome_orphan_codes"]] <- summariseOrphanCodes(
  c(codelist_cld, codelist_ild_candidate),
  cdm = cdm
)

results[["longoutcome_code_use"]] <- summariseCohortCodeUse(cdm, cohortTable = "long_term_outcomes", x = c(codelist_cld, codelist_ild_candidate))

results[["longcohort_counts"]] <- summariseCohortCount(cdm$long_term_outcomes)
