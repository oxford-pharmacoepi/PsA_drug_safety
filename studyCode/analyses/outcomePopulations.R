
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
