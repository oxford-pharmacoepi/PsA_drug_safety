
# ============================================================
# Outcome-specific populations
# ============================================================
#
# PURPOSE:
# Create separate analysis populations for each safety outcome
# after applying the prespecified pre-index washout period.
#
# Washout periods:
#   Blood-test outcomes: 365 days before index (-365 to -1)
#   Infection outcomes:   90 days before index (-90 to -1)
#   CLD / ILD:            any previous history
#
# MATCHED-SET RULE:
# Matching was performed as 1 MTX : up to 5 SSZ.
#
# After applying an outcome-specific washout:
#   - If the MTX patient fails the washout:
#       exclude the entire matched cluster.
#
#   - If an SSZ patient fails the washout:
#       exclude only that SSZ patient.
#
#   - For the remaining eligible SSZ patients in each cluster:
#       outcome-specific weight = 1 / number of remaining SSZ.
#
#   - The MTX patient's outcome-specific weight remains 1.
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

matched_population <- cdm$tte_study_matched |>
  dplyr::collect() |>
  dplyr::left_join(
    matched_data |>
      dplyr::select(
        person_id,
        cohort_name,
        cluster_id,
        weights
      ),
    by = c("subject_id" = "person_id")
  ) |>
  dplyr::mutate(
    subject_id = bit64::as.integer64(subject_id)
  )

# ============================================================
# 2. Add the matched working population to the CDM
# ============================================================
#
# PatientProfiles operates on CDM cohort tables.
# Therefore, insert the working matched population into the CDM
# before applying the outcome washout.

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
#   -1  = day immediately before csDMARD initiation
#
# Day 0 (treatment initiation) is NOT included in the washout.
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
    window = list(c(-90, -1)),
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
#   1 MTX : up to 5 SSZ
#
# If the MTX participant fails the washout:
#   -> exclude the ENTIRE matched cluster.
#
# If an SSZ participant fails the washout:
#   -> exclude only that SSZ participant.
#
# After exclusions:
#   -> MTX weight = 1
#   -> each remaining SSZ weight =
#        1 / number of eligible SSZ participants in that cluster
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
# 4b. Identify matched clusters where MTX fails the washout
# ------------------------------------------------------------
#
# If the MTX participant had a respiratory infection during the
# previous 90 days, the whole matched set must be excluded.
#
# We therefore identify the cluster_id for every MTX participant
# with respiratory_infection_washout == 1.

mtx_clusters_to_exclude <- respiratory_data |>
  dplyr::filter(
    cohort_name == "methotrexate",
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
# 1. EVERY participant belonging to a cluster where the MTX
#    participant failed the respiratory infection washout.
#
# 2. Individual SSZ participants who themselves failed the
#    respiratory infection washout.
#
# An SSZ washout failure does NOT cause the entire matched set
# to be removed.

respiratory_infection_population <- respiratory_data |>
  dplyr::filter(
    !(cluster_id %in% mtx_clusters_to_exclude)
  ) |>
  dplyr::filter(
    !(
      cohort_name == "sulfasalazine" &
        respiratory_infection_washout == 1
    )
  )


# ------------------------------------------------------------
# 5a. Remove clusters with no eligible SSZ comparator remaining
# ------------------------------------------------------------
#
# After removing SSZ participants who fail the washout, it is
# theoretically possible for a cluster to contain the MTX
# participant but no remaining SSZ comparator.
#
# Such a cluster can no longer contribute to the matched
# comparison and is therefore removed.

respiratory_infection_population <-
  respiratory_infection_population |>
  dplyr::group_by(cluster_id) |>
  dplyr::filter(
    any(cohort_name == "methotrexate"),
    any(cohort_name == "sulfasalazine")
  ) |>
  dplyr::ungroup()


# ============================================================
# 6. Recalculate matching weights after the washout
# ============================================================
#
# The weights now need to reflect the number of eligible SSZ
# comparators remaining in each matched cluster.
#
# For every retained cluster:
#
#   MTX weight = 1
#
#   SSZ weight =
#       1 / number of remaining eligible SSZ participants
#
# Examples:
#
#   1 MTX + 1 SSZ -> SSZ weight = 1
#   1 MTX + 2 SSZ -> SSZ weight = 0.5 each
#   1 MTX + 3 SSZ -> SSZ weight = 1/3 each
#
# These are outcome-specific weights and are separate from the
# original MatchIt weights.

respiratory_infection_population <-
  respiratory_infection_population |>
  dplyr::group_by(cluster_id) |>
  dplyr::mutate(
    n_ssz_remaining = sum(cohort_name == "sulfasalazine"),

    outcome_weight = dplyr::if_else(
      cohort_name == "methotrexate",
      1,
      1 / n_ssz_remaining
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

# Check that the SSZ weights sum to 1 within every retained cluster

respiratory_infection_population |>
  dplyr::filter(cohort_name == "sulfasalazine") |>
  dplyr::group_by(cluster_id) |>
  dplyr::summarise(
    sum_ssz_weights = sum(outcome_weight),
    .groups = "drop"
  ) |>
  dplyr::summarise(
    minimum = min(sum_ssz_weights),
    maximum = max(sum_ssz_weights)
  )

# Check that all MTX weights are exactly 1

respiratory_infection_population |>
  dplyr::filter(cohort_name == "methotrexate") |>
  dplyr::count(outcome_weight)



# ------------------------------------------------------------
# Additional validation: reasons matched clusters were lost
# ------------------------------------------------------------
#
# This distinguishes:
#
# 1. Clusters excluded because the MTX participant failed the
#    respiratory infection washout.
#
# 2. Clusters in which MTX passed the washout but all matched
#    SSZ comparators failed, leaving no eligible comparator.
#
# This is useful for documenting how the final outcome-specific
# population was derived.

n_mtx_fail_clusters <- length(mtx_clusters_to_exclude)

n_original_clusters <- dplyr::n_distinct(
  respiratory_data$cluster_id
)

n_final_clusters <- dplyr::n_distinct(
  respiratory_infection_population$cluster_id
)

n_clusters_no_ssz_remaining <-
  n_original_clusters -
  n_mtx_fail_clusters -
  n_final_clusters

tibble::tibble(
  original_matched_clusters = n_original_clusters,
  excluded_mtx_failed_washout = n_mtx_fail_clusters,
  excluded_no_ssz_remaining = n_clusters_no_ssz_remaining,
  final_matched_clusters = n_final_clusters
)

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
#     c(-90, -1)  for infections
#     c(-365, -1) for abnormal blood-test outcomes
#
#
# MATCHED-SET RULE:
#
# Matching is 1 MTX : up to 5 SSZ.
#
# If MTX fails the outcome-specific washout:
#   -> remove the entire matched cluster.
#
# If SSZ fails:
#   -> remove only that SSZ participant.
#
# If no eligible SSZ comparator remains:
#   -> remove the matched cluster.
#
# Recalculate outcome-specific weights:
#   MTX = 1
#   SSZ = 1 / number of remaining SSZ in that cluster.
#
# NOTE:
# This function creates the eligible outcome population only.
# It does NOT perform the Cox analysis.
# ============================================================



createOutcomePopulation <- function(
    cohort,
    target_cohort_table,
    target_cohort_id,
    outcome_name,
    washout_window
) {

  # ----------------------------------------------------------
  # A. Create the washout variable name
  # ----------------------------------------------------------
  #
  # Example:
  # respiratory_infection
  # becomes:
  # respiratory_infection_washout

  washout_name <- paste0(
    outcome_name,
    "_washout"
  )


  # ----------------------------------------------------------
  # B. Identify the outcome during the pre-index washout
  # ----------------------------------------------------------
  #
  # PatientProfiles checks whether each participant had the
  # specified outcome during the prespecified washout period.
  #
  # Examples:
  #   infections:  -90 to -1 days
  #   blood tests: -365 to -1 days
  #
  # Result:
  #   0 = no outcome during washout -> passes washout
  #   1 = outcome during washout    -> fails washout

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
  # C. Identify matched clusters where MTX fails washout
  # ----------------------------------------------------------
  #
  # Matching is 1 MTX : up to 5 SSZ.
  #
  # Therefore, if the MTX participant fails the washout,
  # the entire matched cluster is excluded.

  mtx_clusters_to_exclude <- cohort_with_washout |>
    dplyr::filter(
      cohort_name == "methotrexate",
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
  # 1. ALL participants in a cluster where MTX failed washout.
  #
  # 2. Individual SSZ participants who themselves failed
  #    washout.
  #
  # An SSZ washout failure does NOT remove the whole cluster.

  outcome_population <- cohort_with_washout |>
    dplyr::filter(
      !(cluster_id %in% mtx_clusters_to_exclude)
    ) |>
    dplyr::filter(
      !(
        cohort_name == "sulfasalazine" &
          .data[[washout_name]] == 1
      )
    )


  # ----------------------------------------------------------
  # E. Remove clusters with no eligible SSZ remaining
  # ----------------------------------------------------------
  #
  # It is possible that MTX passes washout but every SSZ
  # comparator in that matched cluster fails.
  #
  # The MTX participant would then have no eligible comparator,
  # so that matched cluster cannot contribute to the comparison.
  #
  # Retain only clusters containing:
  #   - one MTX participant
  #   - at least one SSZ participant

  outcome_population <- outcome_population |>
    dplyr::group_by(cluster_id) |>
    dplyr::filter(
      any(cohort_name == "methotrexate"),
      any(cohort_name == "sulfasalazine")
    ) |>
    dplyr::ungroup()


  # ----------------------------------------------------------
  # F. Recalculate outcome-specific matching weights
  # ----------------------------------------------------------
  #
  # After the washout exclusions, the number of SSZ comparators
  # in a cluster may have changed.
  #
  # Apply the agreed reweighting:
  #
  #   MTX weight = 1
  #
  #   SSZ weight =
  #     1 / number of eligible SSZ participants remaining
  #
  # Examples:
  #
  #   1 MTX + 1 SSZ -> SSZ weight = 1
  #   1 MTX + 2 SSZ -> SSZ weight = 0.5 each
  #   1 MTX + 3 SSZ -> SSZ weight = 1/3 each
  #
  # IMPORTANT:
  # The original MatchIt variable `weights` is retained.
  #
  # `outcome_weight` is a NEW variable containing the
  # outcome-specific weight after washout.

  outcome_population <- outcome_population |>
    dplyr::group_by(cluster_id) |>
    dplyr::mutate(

      n_ssz_remaining =
        sum(cohort_name == "sulfasalazine"),

      outcome_weight =
        dplyr::if_else(
          cohort_name == "methotrexate",
          1,
          1 / n_ssz_remaining
        )

    ) |>
    dplyr::ungroup()


  # ----------------------------------------------------------
  # G. Return the final eligible outcome-specific population
  # ----------------------------------------------------------
  #
  # This population now contains:
  #
  #   - participants who passed the outcome-specific washout
  #   - intact eligible matched sets
  #   - cluster_id
  #   - original MatchIt weights
  #   - recalculated outcome_weight
  #
  # Post-index events are added separately in Section 9.

  return(outcome_population)
}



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
#   Pre-index washout = -90 to -1 days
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
    washout_window = c(-90, -1)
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
    washout_window = c(-90, -1)
  )


# ------------------------------------------------------------
# Respiratory infection
# cohort_definition_id = 3
#
# Already validated above, so use the existing object.
# ------------------------------------------------------------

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
    washout_window = c(-90, -1)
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
  )
)

infection_event_summary


# ============================================================
# 12. Validate infection outcome-specific weights
# ============================================================

# PURPOSE:
# Confirm that adding post-index event ascertainment has not
# affected the outcome-specific matching weights.
#
# For every retained matched set:
#   - MTX weight should equal 1
#   - SSZ weights should sum to 1


checkOutcomeWeights <- function(population, outcome_name) {

  mtx_check <- population |>
    dplyr::filter(cohort_name == "methotrexate") |>
    dplyr::summarise(
      all_mtx_weights_one = all(outcome_weight == 1)
    ) |>
    dplyr::pull(all_mtx_weights_one)

  ssz_check <- population |>
    dplyr::filter(cohort_name == "sulfasalazine") |>
    dplyr::group_by(cluster_id) |>
    dplyr::summarise(
      sum_ssz_weights = sum(outcome_weight),
      .groups = "drop"
    ) |>
    dplyr::summarise(
      all_ssz_weights_sum_to_one =
        all(abs(sum_ssz_weights - 1) < 1e-10)
    ) |>
    dplyr::pull(all_ssz_weights_sum_to_one)

  tibble::tibble(
    outcome = outcome_name,
    mtx_weights_correct = mtx_check,
    ssz_weights_correct = ssz_check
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
#   Pre-index washout = -365 to -1 days
#   Day 0             = csDMARD initiation
#   Outcome follow-up = day +1 to cohort_end_date
#
# The same matched-set rules are applied:
#
#   - If MTX fails washout -> remove the whole matched cluster
#   - If SSZ fails washout -> remove that SSZ participant only
#   - If no eligible SSZ remains -> remove the cluster
#   - MTX outcome weight = 1
#   - SSZ outcome weight = 1 / number of remaining SSZ
#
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
    washout_window = c(-365, -1)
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
    washout_window = c(-365, -1)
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
    washout_window = c(-365, -1)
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
    washout_window = c(-365, -1)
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
    washout_window = c(-365, -1)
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
    washout_window = c(-365, -1)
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
    washout_window = c(-365, -1)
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
    washout_window = c(-365, -1)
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
#   - MTX weight should equal 1
#   - SSZ weights should sum to 1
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
#   - an MTX washout failure removes the entire matched cluster;
#   - an MTX patient is also removed if all of their eligible
#     SSZ comparators are removed.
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
      window = list(c(-365, -1)),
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
#   -Inf to -1
#
# This means:
#   - search all available history before treatment initiation
#   - do not include day 0
#
# MATCHED-SET RULE:
#
# If MTX has prior CLD:
#   -> remove the entire matched cluster
#
# If SSZ has prior CLD:
#   -> remove only that SSZ participant
#
# If no eligible SSZ remains:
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
    washout_window = c(-Inf, -1)
  )

# ============================================================
# CLD population counts after prior-history exclusions
# ============================================================

cld_with_event |>
  dplyr::count(cohort_name)

# ============================================================
# Check retained CLD matched sets
# ============================================================
#
# Every retained cluster should contain:
#   - one MTX participant
#   - at least one SSZ comparator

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
#   - exactly one MTX participant
#   - at least one SSZ comparator
#
# The outcome-specific weights should satisfy:
#   - MTX weight = 1
#   - SSZ weights sum to 1 within each matched cluster.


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

