
# ============================================================
# Outcome-specific populations
# ============================================================
#
# PURPOSE:
# Create separate analysis populations for each safety outcome
# after applying the prespecified pre-index washout period.
#
# Washout periods:
#   Blood-test outcomes: 365 days before/on index (-365 to 0)
#   Infection outcomes:   90 days before/on index (-90 to 0)
#   CLD / ILD:            any previous history through day 0
#
# Post-index outcome ascertainment begins on day +1.
#
# MATCHED-SET RULE:
# Matching was performed as 1 SSZ : up to 5 MTX.
#
# After applying an outcome-specific washout:
#   - If the SSZ focal participant fails the washout:
#       exclude the entire matched cluster.
#
#   - If an MTX comparator fails the washout:
#       exclude only that MTX participant.
#
#   - For the remaining eligible MTX comparators:
#       outcome-specific weight =
#         1 / number of remaining MTX.
#
#   - The SSZ focal participant's outcome-specific weight = 1.
#
# NOTE:
# This script creates outcome-specific populations only.
# Cox proportional hazards models will be fitted separately.
# ============================================================

# ============================================================
# 1. Create working matched population
# ============================================================
#
# PURPOSE:
# Combine the matched study cohort, which contains the index and
# follow-up dates, with the matching information produced by MatchIt.
#
# This gives each participant:
#   - treatment group (MTX or SSZ)
#   - matched-set ID (cluster_id)
#   - original MatchIt weight
#   - index date and cohort end date
#
# subject_id is converted to integer64 so that it has the expected
# OMOP cohort-table datatype when inserted back into the CDM.

# ============================================================
# 1. Create working matched population
# ============================================================
#
# PURPOSE:
# Combine the matched study cohort, which contains the index and
# follow-up dates, with the final MatchIt information.
#
# cdm$tte_study_matched is a standard cohort table and therefore
# contains the cohort dates but does not retain the additional
# matching variables.
#
# Join these variables back from matched_data:
#
#   - treatment group
#   - matched-set ID
#   - original MatchIt weight
#
# Final matching structure:
#   1 SSZ : up to 5 MTX
# ============================================================

matched_population <- cdm$tte_study_matched |>
  dplyr::collect() |>
  dplyr::mutate(
    subject_id = bit64::as.integer64(subject_id),
    cohort_start_date = as.Date(cohort_start_date),
    cohort_end_date = as.Date(cohort_end_date)
  ) |>
  dplyr::left_join(
    matched_data |>
      dplyr::transmute(
        subject_id = bit64::as.integer64(person_id),
        cohort_name,
        cluster_id,
        weights
      ),
    by = "subject_id"
  )


# ============================================================
# Require at least 1 day of post-index follow-up
# ============================================================
#
# Outcome ascertainment begins on day +1 after csDMARD
# initiation. Participants must therefore have at least
# one day of follow-up after index.
#
# Validation showed that all 5,899 matched participants meet
# this requirement, so no participants are excluded here.

matched_population <- matched_population |>
  dplyr::filter(
    cohort_end_date >= cohort_start_date + 1
  )


# ============================================================
# 2. Add the matched working population to the CDM
# ============================================================

cdm <- omopgenerics::insertTable(
  cdm = cdm,
  name = "matched_population",
  table = matched_population
)

cdm$matched_population <- omopgenerics::newCohortTable(
  cdm$matched_population
)



# ============================================================
# 3. Respiratory infection: 90-day pre-index washout
# ============================================================
#
# PURPOSE:
# Identify participants who had a respiratory infection during
# the 90 days immediately before starting MTX or SSZ.
#
# WHY:
# The respiratory infection analysis is intended to identify new
# infections after treatment initiation. Participants with a
# respiratory infection during the preceding 90 days therefore
# fail the outcome-specific washout.
#
# OUTCOME COHORT:
# cdm$infections contains the infection phenotypes created in
# outcomeCohorts.R.
#
# cohort_definition_id 3 = respiratory_infection.
#
# WINDOW:
#   -90 = 90 days before csDMARD initiation
#    0  = csDMARD initiation date
#
# Day 0 IS included in the washout.
#
# IMPORTANT:
# This step only FLAGS participants who fail the washout.
# Nobody is excluded yet.

cdm$matched_population <-
  cdm$matched_population |>
  PatientProfiles::addCohortIntersectFlag(
    targetCohortTable = "infections",
    targetCohortId = 3,
    indexDate = "cohort_start_date",
    targetStartDate = "cohort_start_date",
    targetEndDate = "cohort_end_date",
    window = list(c(-90, 0)),
    nameStyle = "respiratory_infection_washout",
    type = "numeric"
  )

# ------------------------------------------------------------
# Validation: number failing the respiratory infection washout
# ------------------------------------------------------------
#
# This checks how many MTX and SSZ participants have a respiratory
# infection recorded during the 90-day pre-index washout.
#
# At this stage these are FLAGS only; the matched-set exclusion
# rule has not yet been applied.

respiratory_washout_counts <-
  cdm$matched_population |>
  dplyr::count(
    cohort_name,
    respiratory_infection_washout
  ) |>
  dplyr::collect()

respiratory_washout_counts


# ============================================================
# 4. Apply matched-set washout rule: respiratory infection
# ============================================================
#

# MATCHED-SET RULE:
#
# Matching was performed as:
#   1 SSZ : up to 5 MTX
#
# If the SSZ focal participant fails the washout:
#   -> exclude the ENTIRE matched cluster.
#
# If an MTX comparator fails the washout:
#   -> exclude only that MTX participant.
#
# After exclusions:
#   -> SSZ weight = 1
#   -> each remaining MTX weight =
#        1 / number of eligible MTX comparators in that cluster



#
# This creates the final outcome-specific matched population for
# respiratory infection.


# ------------------------------------------------------------
# 4a. Collect the washout information
# ------------------------------------------------------------
#
# Bring the PatientProfiles washout flag into memory so that the
# matched-set exclusions and reweighting can be performed.

respiratory_data <- cdm$matched_population |>
  dplyr::collect()

# ------------------------------------------------------------
# 4b. Identify matched clusters where SSZ fails the washout
# ------------------------------------------------------------
#
# SSZ is the focal participant in each matched set.
#
# If the SSZ participant had a respiratory infection during the
# previous 90 days, the whole matched set must be excluded.
#
# We therefore identify the cluster_id for every SSZ participant
# with respiratory_infection_washout == 1.

ssz_clusters_to_exclude <- respiratory_data |>
  dplyr::filter(
    cohort_name == "sulfasalazine",
    respiratory_infection_washout == 1
  ) |>
  dplyr::distinct(cluster_id) |>
  dplyr::pull(cluster_id)



# ------------------------------------------------------------
# 5. Apply the outcome-specific exclusions
# ------------------------------------------------------------
#
# Exclude:
#
# 1. EVERY participant belonging to a cluster where the SSZ
#    focal participant failed the respiratory infection washout.
#
# 2. Individual MTX comparators who themselves failed the
#    respiratory infection washout.
#
# An MTX washout failure does NOT cause the entire matched set
# to be removed.


respiratory_infection_population <- respiratory_data |>
  dplyr::filter(
    !(cluster_id %in% ssz_clusters_to_exclude)
  ) |>
  dplyr::filter(
    !(
      cohort_name == "methotrexate" &
        respiratory_infection_washout == 1
    )
  )


# ------------------------------------------------------------
# 5a. Remove clusters with no eligible MTX comparator remaining
# ------------------------------------------------------------
#
# After removing MTX comparators who fail the washout, it is
# theoretically possible for a cluster to contain the SSZ focal
# participant but no remaining MTX comparator.
#
# Such a cluster can no longer contribute to the matched
# comparison and is therefore removed.

respiratory_infection_population <-
  respiratory_infection_population |>
  dplyr::group_by(cluster_id) |>
  dplyr::filter(
    any(cohort_name == "sulfasalazine"),
    any(cohort_name == "methotrexate")
  ) |>
  dplyr::ungroup()

# ============================================================
# 6. Recalculate matching weights after the washout
# ============================================================
#
# The weights now need to reflect the number of eligible MTX
# comparators remaining in each matched cluster.
#
# For every retained cluster:
#
#   SSZ weight = 1
#
#   MTX weight =
#       1 / number of remaining eligible MTX comparators
#
# Examples:
#
#   1 SSZ + 1 MTX -> MTX weight = 1
#   1 SSZ + 2 MTX -> MTX weight = 0.5 each
#   1 SSZ + 3 MTX -> MTX weight = 1/3 each
#   1 SSZ + 5 MTX -> MTX weight = 0.2 each
#
# These are outcome-specific weights and are separate from the
# original MatchIt weights.

respiratory_infection_population <-
  respiratory_infection_population |>
  dplyr::group_by(cluster_id) |>
  dplyr::mutate(
    n_mtx_remaining = sum(cohort_name == "methotrexate"),

    outcome_weight = dplyr::if_else(
      cohort_name == "sulfasalazine",
      1,
      1 / n_mtx_remaining
    )
  ) |>
  dplyr::ungroup()

# ============================================================
# 7. Validation of respiratory infection outcome population
# ============================================================

# Number of participants retained by treatment group
respiratory_infection_population |>
  dplyr::count(cohort_name)

# Check the matched-set structure after exclusions
respiratory_infection_population |>
  dplyr::group_by(cluster_id) |>
  dplyr::summarise(
    n_mtx = sum(cohort_name == "methotrexate"),
    n_ssz = sum(cohort_name == "sulfasalazine"),
    .groups = "drop"
  ) |>
  dplyr::count(n_mtx, n_ssz)

# ------------------------------------------------------------
# Validate outcome-specific weights
# ------------------------------------------------------------
#
# Final matching structure:
#   1 SSZ : up to 5 MTX
#
# Therefore:
#   - SSZ focal participant has weight = 1
#   - MTX comparator weights sum to 1 within each cluster


# Check that MTX comparator weights sum to 1
# within every retained cluster

respiratory_infection_population |>
  dplyr::filter(
    cohort_name == "methotrexate"
  ) |>
  dplyr::group_by(cluster_id) |>
  dplyr::summarise(
    sum_mtx_weights = sum(outcome_weight),
    .groups = "drop"
  ) |>
  dplyr::summarise(
    minimum = min(sum_mtx_weights),
    maximum = max(sum_mtx_weights)
  )


# Check that all SSZ focal weights are exactly 1

respiratory_infection_population |>
  dplyr::filter(
    cohort_name == "sulfasalazine"
  ) |>
  dplyr::count(outcome_weight)



# ------------------------------------------------------------
# Additional validation: reasons matched clusters were lost
# ------------------------------------------------------------
#
# This distinguishes:
#
# 1. Clusters excluded because the SSZ focal participant
#    failed the respiratory-infection washout.
#
# 2. Clusters in which SSZ passed the washout but all matched
#    MTX comparators failed, leaving no eligible comparator.


n_ssz_fail_clusters <-
  length(ssz_clusters_to_exclude)


n_original_clusters <-
  dplyr::n_distinct(
    respiratory_data$cluster_id
  )


n_final_clusters <-
  dplyr::n_distinct(
    respiratory_infection_population$cluster_id
  )


n_clusters_no_mtx_remaining <-
  n_original_clusters -
  n_ssz_fail_clusters -
  n_final_clusters


respiratory_cluster_loss_summary <-
  tibble::tibble(
    original_matched_clusters =
      n_original_clusters,

    excluded_ssz_failed_washout =
      n_ssz_fail_clusters,

    excluded_no_mtx_remaining =
      n_clusters_no_mtx_remaining,

    final_matched_clusters =
      n_final_clusters
  )


respiratory_cluster_loss_summary


# ============================================================
# 8. Reusable function for creating outcome-specific populations
# ============================================================
#
# PURPOSE:
# Apply the same washout and matched-set rules to different
# outcomes without repeating the code for every outcome.
#
# INPUTS:
#
# cohort
#   The matched cohort table containing:
#     - subject_id
#     - cohort_name (methotrexate / sulfasalazine)
#     - cluster_id
#     - cohort_start_date
#
# target_cohort_table
#   Name of the CDM cohort table containing the outcome.
#   Example: "infections"
#
# target_cohort_id
#   cohort_definition_id for the specific outcome.
#   Example: 3 = respiratory infection.
#
# outcome_name
#   A readable name used to name the washout flag.
#   Example: "respiratory_infection"
#
# washout_window
#   Number of days before treatment initiation to search for
#   the outcome.
#   Example:
#     c(-90, 0)  for infections
#     c(-365, 0) for abnormal blood-test outcomes
#
#



# ============================================================
# Reusable function for creating outcome-specific populations
# ============================================================
#
# FINAL MATCHING STRUCTURE:
#
#   1 SSZ : up to 5 MTX
#
# Outcome-specific washout rule:
#
#   - If the SSZ focal participant fails the washout:
#       remove the entire matched cluster.
#
#   - If an MTX comparator fails the washout:
#       remove only that MTX participant.
#
#   - If no eligible MTX comparator remains:
#       remove the matched cluster.
#
# Outcome-specific weights after exclusions:
#
#   - SSZ weight = 1
#
#   - MTX weight =
#       1 / number of eligible MTX participants remaining
#       in that matched cluster.
#
# The original MatchIt weight is retained separately in
# the variable 'weights'.
# ============================================================

createOutcomePopulation <- function(
    cohort,
    target_cohort_table,
    target_cohort_id,
    outcome_name,
    washout_window
) {

  # ----------------------------------------------------------
  # A. Create washout variable name
  # ----------------------------------------------------------

  washout_name <- paste0(
    outcome_name,
    "_washout"
  )


  # ----------------------------------------------------------
  # B. Identify outcome during the pre-index washout
  # ----------------------------------------------------------

  cohort_with_washout <- cohort |>
    PatientProfiles::addCohortIntersectFlag(
      targetCohortTable = target_cohort_table,
      targetCohortId = target_cohort_id,
      indexDate = "cohort_start_date",
      targetStartDate = "cohort_start_date",
      targetEndDate = "cohort_end_date",
      window = list(washout_window),
      nameStyle = washout_name,
      type = "numeric"
    ) |>
    dplyr::collect()


  # ----------------------------------------------------------
  # C. Identify clusters where the SSZ focal participant
  #    fails the washout
  # ----------------------------------------------------------
  #
  # There is exactly one SSZ focal participant per matched set.
  #
  # If that SSZ participant fails the outcome-specific washout,
  # the whole matched set is removed.

  ssz_clusters_to_exclude <- cohort_with_washout |>
    dplyr::filter(
      cohort_name == "sulfasalazine",
      .data[[washout_name]] == 1
    ) |>
    dplyr::distinct(cluster_id) |>
    dplyr::pull(cluster_id)


  # ----------------------------------------------------------
  # D. Apply outcome-specific washout exclusions
  # ----------------------------------------------------------
  #
  # Remove:
  #
  # 1. Everyone in a cluster where the SSZ focal participant
  #    failed the washout.
  #
  # 2. Individual MTX comparators who failed the washout.
  #
  # An MTX washout failure does NOT remove the entire cluster.

  outcome_population <- cohort_with_washout |>
    dplyr::filter(
      !(cluster_id %in% ssz_clusters_to_exclude)
    ) |>
    dplyr::filter(
      !(
        cohort_name == "methotrexate" &
          .data[[washout_name]] == 1
      )
    )


  # ----------------------------------------------------------
  # E. Remove clusters with no eligible MTX comparator
  # ----------------------------------------------------------
  #
  # After removing MTX participants who fail the washout,
  # some SSZ participants may have no eligible MTX comparator.
  #
  # Retain only clusters containing:
  #   - the SSZ focal participant
  #   - at least one MTX comparator

  outcome_population <- outcome_population |>
    dplyr::group_by(cluster_id) |>
    dplyr::filter(
      any(cohort_name == "sulfasalazine"),
      any(cohort_name == "methotrexate")
    ) |>
    dplyr::ungroup()


  # ----------------------------------------------------------
  # F. Recalculate outcome-specific matching weights
  # ----------------------------------------------------------
  #
  # Final matching direction:
  #
  #   1 SSZ : up to 5 MTX
  #
  # Therefore:
  #
  #   SSZ weight = 1
  #
  #   MTX weight =
  #     1 / number of eligible MTX comparators remaining
  #
  # Examples:
  #
  #   1 SSZ + 1 MTX -> MTX weight = 1
  #   1 SSZ + 2 MTX -> MTX weight = 0.5 each
  #   1 SSZ + 3 MTX -> MTX weight = 1/3 each
  #   1 SSZ + 5 MTX -> MTX weight = 0.2 each
  #
  # 'weights' retains the original MatchIt weight.
  # 'outcome_weight' is the recalculated outcome-specific weight.

  outcome_population <- outcome_population |>
    dplyr::group_by(cluster_id) |>
    dplyr::mutate(
      n_mtx_remaining =
        sum(cohort_name == "methotrexate"),

      outcome_weight =
        dplyr::if_else(
          cohort_name == "sulfasalazine",
          1,
          1 / n_mtx_remaining
        )
    ) |>
    dplyr::ungroup()


  # ----------------------------------------------------------
  # G. Return final eligible outcome-specific population
  # ----------------------------------------------------------

  return(outcome_population)
}

# ============================================================
# Validate reusable function against manual respiratory analysis
# ============================================================

respiratory_infection_population_function <-
  createOutcomePopulation(
    cohort = cdm$matched_population,
    target_cohort_table = "infections",
    target_cohort_id = 3,
    outcome_name = "respiratory_infection",
    washout_window = c(-90, 0)
  )

# ============================================================
# 9. Add post-index outcome events to an eligible population
# ============================================================
#
# PURPOSE:
# Extend the validated outcome-population process by identifying
# whether each eligible participant experiences the same outcome
# during follow-up.
#
# The existing createOutcomePopulation() function first:
#   1. Applies the pre-index washout.
#   2. Applies the matched-set exclusion rules.
#   3. Recalculates outcome-specific weights.
#
# This second function then:
#   4. Identifies whether the same outcome occurs during
#      post-index follow-up.
#
# FOLLOW-UP:
#   Day 0 = csDMARD initiation.
#   Outcome ascertainment starts on DAY +1.
#   Follow-up ends at the participant's cohort_end_date.
#
# For the short-term outcomes, cohort_end_date has already been
# restricted according to the study follow-up/censoring rules
# and capped at a maximum of 2 years in followUp.R.
#
# IMPORTANT:
# This function identifies outcome events only.
# It does NOT perform the Cox proportional hazards analysis.
# ============================================================


createOutcomePopulationWithEvent <- function(
    cdm,
    cohort,
    target_cohort_table,
    target_cohort_id,
    outcome_name,
    washout_window
) {

  # ----------------------------------------------------------
  # A. Create the eligible outcome-specific population
  # ----------------------------------------------------------
  #
  # Use the existing validated createOutcomePopulation()
  # function.
  #
  # This applies:
  #   - the outcome-specific washout
  #   - the matched-set exclusions
  #   - the outcome-specific reweighting

  outcome_population <- createOutcomePopulation(
    cohort = cohort,
    target_cohort_table = target_cohort_table,
    target_cohort_id = target_cohort_id,
    outcome_name = outcome_name,
    washout_window = washout_window
  )


  # ----------------------------------------------------------
  # B. Create the post-index event variable name
  # ----------------------------------------------------------
  #
  # Example:
  #
  # respiratory_infection
  #
  # becomes:
  #
  # respiratory_infection_event

  event_name <- paste0(
    outcome_name,
    "_event"
  )


  # ----------------------------------------------------------
  # C. Create a temporary table name
  # ----------------------------------------------------------
  #
  # PatientProfiles operates on cohort tables contained within
  # the CDM.
  #
  # The eligible outcome population produced above is currently
  # an in-memory R object.
  #
  # We therefore temporarily insert it into the CDM so that
  # PatientProfiles can identify post-index outcome events.

  temp_name <- paste0(
    outcome_name,
    "_eligible_temp"
  )


  # ----------------------------------------------------------
  # D. Insert the eligible population into the CDM
  # ----------------------------------------------------------

  cdm <- omopgenerics::insertTable(
    cdm = cdm,
    name = temp_name,
    table = outcome_population
  )

  cdm[[temp_name]] <- omopgenerics::newCohortTable(
    cdm[[temp_name]]
  )


  # ----------------------------------------------------------
  # E. Identify outcome events during post-index follow-up
  # ----------------------------------------------------------
  #
  # For each eligible participant, determine whether the same
  # outcome occurs after treatment initiation.
  #
  # window = c(1, Inf)
  #
  # means that outcome ascertainment begins on DAY +1.
  #
  # Day 0 is deliberately excluded because an outcome recorded
  # on the treatment-initiation date may have occurred before
  # the patient actually started treatment.
  #
  # censorDate = "cohort_end_date"
  #
  # means that outcome ascertainment stops at each participant's
  # individual follow-up/censoring date.
  #
  # Result:
  #
  #   event = 0
  #       no outcome recorded during eligible follow-up
  #
  #   event = 1
  #       outcome occurred during eligible follow-up

  outcome_population <- cdm[[temp_name]] |>
    PatientProfiles::addCohortIntersectFlag(

      # Cohort table containing the outcome phenotype
      targetCohortTable = target_cohort_table,

      # Specific outcome within that cohort table
      targetCohortId = target_cohort_id,

      # Treatment initiation is day 0
      indexDate = "cohort_start_date",

      # Stop at the participant's individual follow-up end date
      censorDate = "cohort_end_date",

      # Dates defining the outcome cohort records
      targetStartDate = "cohort_start_date",
      targetEndDate = "cohort_end_date",

      # Start outcome ascertainment on day +1
      window = list(c(1, Inf)),

      # Give the new event variable an outcome-specific name
      nameStyle = event_name,

      type = "numeric"
    ) |>
    dplyr::collect()


  # ----------------------------------------------------------
  # F. Return the completed outcome-specific population
  # ----------------------------------------------------------
  #
  # The returned dataset now contains:
  #
  #   - washout flag
  #   - treatment group
  #   - cluster_id
  #   - original MatchIt weight
  #   - recalculated outcome_weight
  #   - post-index outcome event flag
  #
  # Example for respiratory infection:
  #
  # respiratory_infection_washout = 0
  # respiratory_infection_event   = 1
  #
  # means that the participant:
  #
  #   - had no respiratory infection during the 90-day washout
  #   - remained eligible for the outcome analysis
  #   - subsequently developed a respiratory infection during
  #     eligible follow-up.
  #
  # This output can be used for descriptive event counts now
  # and later for the time-to-event analysis.

  return(outcome_population)
}


# ============================================================
# Final validation of reusable function
# ============================================================
#
# PURPOSE:
# Confirm that the reusable function produces exactly the same
# outcome-specific weights as the manually validated respiratory
# infection analysis.
#
# We have already confirmed that participant membership is
# identical. This now checks the reweighting itself.

manual_weights <- respiratory_infection_population |>
  dplyr::arrange(subject_id) |>
  dplyr::pull(outcome_weight)

function_weights <- respiratory_infection_population_function |>
  dplyr::arrange(subject_id) |>
  dplyr::pull(outcome_weight)

identical(manual_weights, function_weights)


# ============================================================
# 10. Add post-index events to all infection populations
# ============================================================
#
# PURPOSE:
# Apply the validated washout + matched-set + event-identification
# process to each infection outcome.
#
# For all infection outcomes:
#
#   Pre-index washout = -90 to 0 days
#   Day 0             = csDMARD initiation
#   Outcome follow-up = day +1 to cohort_end_date
#
# The returned objects contain:
#   - eligible participants after washout
#   - cluster_id
#   - outcome-specific weights
#   - post-index event flag
# ============================================================


# ------------------------------------------------------------
# Gastrointestinal infection
# cohort_definition_id = 1
# ------------------------------------------------------------

gastrointestinal_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "infections",
    target_cohort_id = 1,
    outcome_name = "gastrointestinal_infection",
    washout_window = c(-90, 0)
  )


# ------------------------------------------------------------
# Genitourinary infection
# cohort_definition_id = 2
# ------------------------------------------------------------

genitourinary_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "infections",
    target_cohort_id = 2,
    outcome_name = "genitourinary_infection",
    washout_window = c(-90, 0)
  )


# ------------------------------------------------------------
# Respiratory infection
# cohort_definition_id = 3
# ------------------------------------------------------------

respiratory_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "infections",
    target_cohort_id = 3,
    outcome_name = "respiratory_infection",
    washout_window = c(-90, 0)
  )

# respiratory_with_event already exists


# ------------------------------------------------------------
# Septicaemia
# cohort_definition_id = 4
# ------------------------------------------------------------

septicaemia_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "infections",
    target_cohort_id = 4,
    outcome_name = "septicaemia",
    washout_window = c(-90, 0)
  )


# ------------------------------------------------------------
# Any infection
# cohort_definition_id = 5
# ------------------------------------------------------------
#
# Includes any of the infection outcomes combined in the
# infections cohort.
#
# Washout includes day 0:
#   -90 to 0
#
# Post-index events are identified from day +1 onwards.

any_infection_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "infections",
    target_cohort_id = 5,
    outcome_name = "any_infection",
    washout_window = c(-90, 0)
  )


# ============================================================
# 11. Infection outcome population and event summary
# ============================================================
#
# PURPOSE:
# Summarise, for each infection and treatment group:
#
#   eligible_n
#     number remaining after the outcome-specific washout and
#     matched-set exclusions
#
#   event_n
#     number experiencing the outcome during follow-up
#
#   no_event_n
#     number without the outcome during follow-up
#
#   crude_event_percent
#     descriptive percentage with an event
#
# IMPORTANT:
# The percentage is descriptive only.
# It is NOT the final comparative treatment-effect estimate.


summariseOutcomeEvents <- function(
    population,
    event_variable,
    outcome_name
) {

  population |>
    dplyr::group_by(cohort_name) |>
    dplyr::summarise(
      eligible_n = dplyr::n(),

      event_n =
        sum(.data[[event_variable]] == 1),

      no_event_n =
        sum(.data[[event_variable]] == 0),

      crude_event_percent =
        100 * event_n / eligible_n,

      .groups = "drop"
    ) |>
    dplyr::mutate(
      outcome = outcome_name
    ) |>
    dplyr::select(
      outcome,
      cohort_name,
      eligible_n,
      event_n,
      no_event_n,
      crude_event_percent
    )
}

infection_event_summary <- dplyr::bind_rows(

  summariseOutcomeEvents(
    gastrointestinal_with_event,
    "gastrointestinal_infection_event",
    "gastrointestinal_infection"
  ),

  summariseOutcomeEvents(
    genitourinary_with_event,
    "genitourinary_infection_event",
    "genitourinary_infection"
  ),

  summariseOutcomeEvents(
    respiratory_with_event,
    "respiratory_infection_event",
    "respiratory_infection"
  ),

  summariseOutcomeEvents(
    septicaemia_with_event,
    "septicaemia_event",
    "septicaemia"
  ),

  # Combined any-infection outcome
  summariseOutcomeEvents(
    any_infection_with_event,
    "any_infection_event",
    "any_infection"
  )
)

infection_event_summary

# ============================================================
# Validate outcome-specific matching weights
# ============================================================
#
# Final matching structure:
#   1 SSZ : up to 5 MTX
#
# Therefore:
#   - SSZ focal participant weight = 1
#   - MTX comparator weights sum to 1 within each cluster

checkOutcomeWeights <- function(
    population,
    outcome_name
) {

  # Check SSZ focal weights are exactly 1

  ssz_check <- population |>
    dplyr::filter(
      cohort_name == "sulfasalazine"
    ) |>
    dplyr::summarise(
      all_ssz_weights_one =
        all(outcome_weight == 1)
    ) |>
    dplyr::pull(
      all_ssz_weights_one
    )


  # Check MTX comparator weights sum to 1
  # within every retained matched cluster

  mtx_check <- population |>
    dplyr::filter(
      cohort_name == "methotrexate"
    ) |>
    dplyr::group_by(cluster_id) |>
    dplyr::summarise(
      sum_mtx_weights =
        sum(outcome_weight),
      .groups = "drop"
    ) |>
    dplyr::summarise(
      all_mtx_weights_sum_to_one =
        all(
          abs(sum_mtx_weights - 1) < 1e-10
        )
    ) |>
    dplyr::pull(
      all_mtx_weights_sum_to_one
    )


  tibble::tibble(
    outcome = outcome_name,
    ssz_weights_correct = ssz_check,
    mtx_weights_correct = mtx_check
  )
}


infection_weight_checks <- dplyr::bind_rows(

  checkOutcomeWeights(
    gastrointestinal_with_event,
    "gastrointestinal_infection"
  ),

  checkOutcomeWeights(
    genitourinary_with_event,
    "genitourinary_infection"
  ),

  checkOutcomeWeights(
    respiratory_with_event,
    "respiratory_infection"
  ),


  checkOutcomeWeights(
    septicaemia_with_event,
    "septicaemia"
  ),

  # Any infection
  checkOutcomeWeights(
    any_infection_with_event,
    "any_infection"
  )
)

infection_weight_checks

# ============================================================
# 13. Create blood-test outcome populations with post-index events
# ============================================================
#
# PURPOSE:
# Apply the validated outcome-population process to each
# abnormal blood-test outcome.
#
# For all blood-test outcomes:
#
#   Pre-index washout = -365 to 0 days
#   Day 0             = csDMARD initiation
#   Outcome follow-up = day +1 to cohort_end_date
#

# The same matched-set rules are applied:
#
#   - If SSZ fails washout -> remove the whole matched cluster
#   - If MTX fails washout -> remove that MTX participant only
#   - If no eligible MTX remains -> remove the cluster
#   - SSZ outcome weight = 1
#   - MTX outcome weight = 1 / number of remaining MTX

# NOTE ABOUT PANCYTOPENIA:
# In the current development database, the pancytopenia records
# have been independently validated as correct, but the cohort
# metadata inherited the haemoglobin_10 label.
#
# Therefore, for this development run, pancytopenia is taken
# directly from cdm$pancytopenia (cohort ID 1).
#
# The source code in outcomeCohorts.R has now been corrected so
# that future definitive runs explicitly name this derived cohort
# "pancytopenia".
# ============================================================


# ------------------------------------------------------------
# 13a. Liver toxicity
#
# abnormal_blood_test cohort ID 1
# ------------------------------------------------------------

liver_toxicity_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "abnormal_blood_test",
    target_cohort_id = 1,
    outcome_name = "liver_toxicity",
    washout_window = c(-365, 0)
  )


# ------------------------------------------------------------
# 13b. Leukopenia
#
# abnormal_blood_test cohort ID 2
# ------------------------------------------------------------

leukopenia_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "abnormal_blood_test",
    target_cohort_id = 2,
    outcome_name = "leukopenia",
    washout_window = c(-365, 0)
  )


# ------------------------------------------------------------
# 13c. Low neutrophils
#
# abnormal_blood_test cohort ID 3
# ------------------------------------------------------------

low_neutrophils_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "abnormal_blood_test",
    target_cohort_id = 3,
    outcome_name = "low_neutrophils",
    washout_window = c(-365, 0)
  )


# ------------------------------------------------------------
# 13d. Low platelets
#
# abnormal_blood_test cohort ID 4
# ------------------------------------------------------------

low_platelets_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "abnormal_blood_test",
    target_cohort_id = 4,
    outcome_name = "low_platelets",
    washout_window = c(-365, 0)
  )


# ------------------------------------------------------------
# 13e. Low lymphocytes
#
# abnormal_blood_test cohort ID 5
# ------------------------------------------------------------

low_lymphocytes_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "abnormal_blood_test",
    target_cohort_id = 5,
    outcome_name = "low_lymphocytes",
    washout_window = c(-365, 0)
  )


# ------------------------------------------------------------
# 13f. Low haemoglobin
#
# abnormal_blood_test cohort ID 6
# ------------------------------------------------------------

low_haemoglobin_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "abnormal_blood_test",
    target_cohort_id = 6,
    outcome_name = "low_haemoglobin",
    washout_window = c(-365, 0)
  )


# ------------------------------------------------------------
# 13g. Pancytopenia
#
# IMPORTANT:
# Use the dedicated pancytopenia table for the current
# development run.
#
# Its patient/date records have been independently validated
# against:
#
#   haemoglobin <10
#       AND
#   platelets <100
#       AND
#   (WBC <4 OR neutrophils <1.5)
#
# on the same date.
#
# cdm$pancytopenia contains one cohort, therefore ID = 1.
# ------------------------------------------------------------

pancytopenia_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "pancytopenia",
    target_cohort_id = 1,
    outcome_name = "pancytopenia",
    washout_window = c(-365, 0)
  )


# ------------------------------------------------------------
# 13h. Any abnormal blood test
#
# abnormal_blood_test cohort ID 8
# ------------------------------------------------------------

any_abnormal_blood_test_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "abnormal_blood_test",
    target_cohort_id = 8,
    outcome_name = "any_abnormal_blood_test",
    washout_window = c(-365, 0)
  )


# ============================================================
# 14. Blood-test outcome population and event summary
# ============================================================
#
# PURPOSE:
# Summarise, for each blood-test outcome and treatment group:
#
#   eligible_n
#     Number remaining after the 365-day washout and
#     matched-set exclusions.
#
#   event_n
#     Number experiencing the outcome during follow-up.
#
#   no_event_n
#     Number without the outcome during follow-up.
#
#   crude_event_percent
#     Descriptive percentage experiencing the outcome.
#
# IMPORTANT:
# These are descriptive counts only.
# They are NOT the final comparative treatment-effect estimates.
# ============================================================


blood_test_event_summary <- dplyr::bind_rows(

  summariseOutcomeEvents(
    liver_toxicity_with_event,
    "liver_toxicity_event",
    "liver_toxicity"
  ),

  summariseOutcomeEvents(
    leukopenia_with_event,
    "leukopenia_event",
    "leukopenia"
  ),

  summariseOutcomeEvents(
    low_neutrophils_with_event,
    "low_neutrophils_event",
    "low_neutrophils"
  ),

  summariseOutcomeEvents(
    low_platelets_with_event,
    "low_platelets_event",
    "low_platelets"
  ),

  summariseOutcomeEvents(
    low_lymphocytes_with_event,
    "low_lymphocytes_event",
    "low_lymphocytes"
  ),

  summariseOutcomeEvents(
    low_haemoglobin_with_event,
    "low_haemoglobin_event",
    "low_haemoglobin"
  ),

  summariseOutcomeEvents(
    pancytopenia_with_event,
    "pancytopenia_event",
    "pancytopenia"
  ),

  summariseOutcomeEvents(
    any_abnormal_blood_test_with_event,
    "any_abnormal_blood_test_event",
    "any_abnormal_blood_test"
  )
)

blood_test_event_summary

# ============================================================
# 15. Validate blood-test outcome-specific weights
# ============================================================
#
# PURPOSE:
# Confirm that the outcome-specific reweighting remains correct
# for every blood-test outcome.
#
# For every retained matched set:
#   - SSZ weight should equal 1
#   - MTX weights should sum to 1
# ============================================================


blood_test_weight_checks <- dplyr::bind_rows(

  checkOutcomeWeights(
    liver_toxicity_with_event,
    "liver_toxicity"
  ),

  checkOutcomeWeights(
    leukopenia_with_event,
    "leukopenia"
  ),

  checkOutcomeWeights(
    low_neutrophils_with_event,
    "low_neutrophils"
  ),

  checkOutcomeWeights(
    low_platelets_with_event,
    "low_platelets"
  ),

  checkOutcomeWeights(
    low_lymphocytes_with_event,
    "low_lymphocytes"
  ),

  checkOutcomeWeights(
    low_haemoglobin_with_event,
    "low_haemoglobin"
  ),

  checkOutcomeWeights(
    pancytopenia_with_event,
    "pancytopenia"
  ),

  checkOutcomeWeights(
    any_abnormal_blood_test_with_event,
    "any_abnormal_blood_test"
  )
)

blood_test_weight_checks

# ============================================================
# 16. Diagnose blood-test washout exclusions
# ============================================================
#
# PURPOSE:
# Understand why some blood-test outcome populations become
# much smaller after applying the 365-day pre-index washout.
#
# For each outcome and treatment group, this reports:
#
#   starting_n
#     Number in the original matched population.
#
#   failed_washout_n
#     Number who individually had that outcome during the
#     365 days before treatment initiation.
#
#   passed_washout_n
#     Number who individually passed the washout.
#
#   final_eligible_n
#     Number remaining after BOTH the individual washout and
#     the matched-set rules have been applied.
#
# IMPORTANT:
# final_eligible_n can be smaller than passed_washout_n because:
#
#   - an SSZ washout failure removes the entire matched cluster;
#   - an SSZ patient is also removed if all of their eligible
#     MTX comparators are removed.
# ============================================================


summariseBloodWashout <- function(
    population,
    washout_variable,
    outcome_name
) {

  # Starting numbers in the original matched population
  starting <- matched_population |>
    dplyr::count(cohort_name, name = "starting_n")


  # The final outcome population still contains only people who
  # passed the washout, so to obtain the original individual
  # washout failures we need to apply the washout flag to the
  # full matched cohort again.

  washout_data <- cdm$matched_population |>
    PatientProfiles::addCohortIntersectFlag(
      targetCohortTable =
        dplyr::case_when(
          outcome_name == "pancytopenia" ~ "pancytopenia",
          TRUE ~ "abnormal_blood_test"
        ),

      targetCohortId =
        dplyr::case_when(
          outcome_name == "liver_toxicity" ~ 1,
          outcome_name == "leukopenia" ~ 2,
          outcome_name == "low_neutrophils" ~ 3,
          outcome_name == "low_platelets" ~ 4,
          outcome_name == "low_lymphocytes" ~ 5,
          outcome_name == "low_haemoglobin" ~ 6,
          outcome_name == "pancytopenia" ~ 1,
          outcome_name == "any_abnormal_blood_test" ~ 8
        ),

      indexDate = "cohort_start_date",
      targetStartDate = "cohort_start_date",
      targetEndDate = "cohort_end_date",
      window = list(c(-365, 0)),
      nameStyle = washout_variable,
      type = "numeric"
    ) |>
    dplyr::collect()


  # Count individual pass/fail status before applying the
  # matched-set exclusion rules.
  washout_counts <- washout_data |>
    dplyr::group_by(cohort_name) |>
    dplyr::summarise(
      failed_washout_n =
        sum(.data[[washout_variable]] == 1),

      passed_washout_n =
        sum(.data[[washout_variable]] == 0),

      .groups = "drop"
    )


  # Count the final eligible population after the matched-set
  # exclusion/reweighting process.
  final_counts <- population |>
    dplyr::count(
      cohort_name,
      name = "final_eligible_n"
    )


  starting |>
    dplyr::left_join(
      washout_counts,
      by = "cohort_name"
    ) |>
    dplyr::left_join(
      final_counts,
      by = "cohort_name"
    ) |>
    dplyr::mutate(
      outcome = outcome_name
    ) |>
    dplyr::select(
      outcome,
      cohort_name,
      starting_n,
      failed_washout_n,
      passed_washout_n,
      final_eligible_n
    )
}

blood_test_washout_summary <- dplyr::bind_rows(

  summariseBloodWashout(
    liver_toxicity_with_event,
    "liver_toxicity_washout",
    "liver_toxicity"
  ),

  summariseBloodWashout(
    leukopenia_with_event,
    "leukopenia_washout",
    "leukopenia"
  ),

  summariseBloodWashout(
    low_neutrophils_with_event,
    "low_neutrophils_washout",
    "low_neutrophils"
  ),

  summariseBloodWashout(
    low_platelets_with_event,
    "low_platelets_washout",
    "low_platelets"
  ),

  summariseBloodWashout(
    low_lymphocytes_with_event,
    "low_lymphocytes_washout",
    "low_lymphocytes"
  ),

  summariseBloodWashout(
    low_haemoglobin_with_event,
    "low_haemoglobin_washout",
    "low_haemoglobin"
  ),

  summariseBloodWashout(
    pancytopenia_with_event,
    "pancytopenia_washout",
    "pancytopenia"
  ),

  summariseBloodWashout(
    any_abnormal_blood_test_with_event,
    "any_abnormal_blood_test_washout",
    "any_abnormal_blood_test"
  )
)

blood_test_washout_summary

# ============================================================
# 17. Long-term outcome populations
# ============================================================


# ============================================================
# 17a. Chronic liver disease (CLD)
# ============================================================
#
# PURPOSE:
# Create the outcome-specific population for incident chronic
# liver disease.
#
# Unlike infections and blood-test abnormalities, CLD does not
# use a fixed 90-day or 365-day washout.
#
# Instead, participants are excluded if they have ANY recorded
# history of CLD before csDMARD initiation.
#
# PRIOR-HISTORY WINDOW:
#
#   -Inf to 0
#
# This means:
#   - search all available history before treatment initiation
#   - do not include day 0
#
# MATCHED-SET RULE:
#
# If SSZ has prior CLD:
#   -> remove the entire matched cluster
#
# If MTX has prior CLD:
#   -> remove only that MTX participant
#
# If no eligible MTX remains:
#   -> remove the matched cluster
#
# Remaining matched sets are then reweighted.
#
# POST-INDEX OUTCOME:
#
# Incident CLD is identified from day +1 through the
# participant's cohort_end_date.
# ============================================================


cld_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "cld",
    target_cohort_id = 1,
    outcome_name = "cld",
    washout_window = c(-Inf, 0)
  )

# ============================================================
# CLD population counts after prior-history exclusions
# ============================================================

cld_with_event |>
  dplyr::count(cohort_name)

# ============================================================
# Check retained CLD matched sets
# ============================================================

# Every retained cluster should contain:
#   - exactly one SSZ participant
#   - at least one MTX comparator

cld_with_event |>
  dplyr::group_by(cluster_id) |>
  dplyr::summarise(
    n_mtx = sum(cohort_name == "methotrexate"),
    n_ssz = sum(cohort_name == "sulfasalazine"),
    .groups = "drop"
  ) |>
  dplyr::count(n_mtx, n_ssz)


checkOutcomeWeights(
  cld_with_event,
  "cld"
)


# ============================================================
# CLD post-index event summary
# ============================================================
#
# This reports the eligible population and number developing
# CLD during follow-up.
#
# The percentage is descriptive only and is not the final
# comparative treatment-effect estimate.

cld_event_summary <-
  summariseOutcomeEvents(
    cld_with_event,
    "cld_event",
    "cld"
  )

cld_event_summary


# ============================================================
# Validate CLD outcome population
# ============================================================
#
# PURPOSE:
# Confirm that the any-prior-history exclusion has preserved
# valid matched sets and that the outcome-specific weights have
# been recalculated correctly.
#
# Every retained cluster should contain:
#   - exactly one SSZ participant
#   - at least one MTX comparator
#
# The outcome-specific weights should satisfy:
#   - SSZ weight = 1
#   - MTX weights sum to 1 within each matched cluster.


# ------------------------------------------------------------
# Check retained matched-set structure
# ------------------------------------------------------------

cld_with_event |>
  dplyr::group_by(cluster_id) |>
  dplyr::summarise(
    n_mtx = sum(cohort_name == "methotrexate"),
    n_ssz = sum(cohort_name == "sulfasalazine"),
    .groups = "drop"
  ) |>
  dplyr::count(
    n_mtx,
    n_ssz
  )


# ------------------------------------------------------------
# Check outcome-specific matching weights
# ------------------------------------------------------------

cld_weight_check <- checkOutcomeWeights(
  cld_with_event,
  "cld"
)

cld_weight_check



# ============================================================
# 17b. Interstitial lung disease (ILD)
# ============================================================
#
# PURPOSE:
# Create the outcome-specific population for incident
# interstitial lung disease.
#
# Participants are excluded if they have ANY recorded history
# of ILD before or on csDMARD initiation.
#
# PRIOR-HISTORY WINDOW:
#   -Inf to 0
#
# POST-INDEX OUTCOME:
#   Day +1 to cohort_end_date.
#
# MATCHED-SET RULE:
#   - If SSZ has prior ILD -> remove whole matched set
#   - If MTX has prior ILD -> remove that MTX only
#   - If no MTX remains -> remove matched set
# ============================================================

ild_with_event <-
  createOutcomePopulationWithEvent(
    cdm = cdm,
    cohort = cdm$matched_population,
    target_cohort_table = "ild",
    target_cohort_id = 1,
    outcome_name = "ild",
    washout_window = c(-Inf, 0)
  )


# Number retained by treatment
ild_with_event |>
  dplyr::count(cohort_name)


# Check retained matched-set structure
ild_with_event |>
  dplyr::group_by(cluster_id) |>
  dplyr::summarise(
    n_mtx = sum(cohort_name == "methotrexate"),
    n_ssz = sum(cohort_name == "sulfasalazine"),
    .groups = "drop"
  ) |>
  dplyr::count(n_mtx, n_ssz)


# Check outcome-specific weights
ild_weight_check <- checkOutcomeWeights(
  ild_with_event,
  "ild"
)

ild_weight_check


# Summarise post-index ILD events
ild_event_summary <-
  summariseOutcomeEvents(
    ild_with_event,
    "ild_event",
    "ild"
  )

ild_event_summary



