# ============================================================
# Create candidate codelist for incident ILD / pulmonary fibrosis
# ============================================================

library(CodelistGenerator)
library(dplyr)
library(readr)

# 1. Standard OMOP concepts identified in Athena
ild_seed_ids <- c(
  4119786,   # Interstitial lung disease
  762964,    # Chronic interstitial lung disease
  4120272,   # Localized pulmonary fibrosis
  45763750,  # Idiopathic pulmonary fibrosis
  40769279,  # Pulmonary fibrosis [Reported]
  37017059,  # Drug induced pulmonary fibrosis
  35811537,  # Doctor diagnosed idiopathic pulmonary fibrosis
  4025168    # Diffuse interstitial pulmonary fibrosis
)


# 2. Find descendants of the seed concepts
ild_descendants <- getDescendants(
  cdm = cdm,
  conceptId = ild_seed_ids,
  withAncestor = TRUE
)


# 3. Look at the results
View(ild_descendants)

# Number of concepts found
nrow(ild_descendants)

# See the available columns
names(ild_descendants)

# First 20 rows
head(ild_descendants, 20)


# 4. Remove duplicate concepts, if present
# Check the actual column name returned by getDescendants().
# If it is "concept_id", use:
ild_descendants <- ild_descendants %>%
  distinct(concept_id, .keep_all = TRUE)


# 5. Export for clinical review
write_csv(
  ild_descendants,
  "ILD_descendant_candidates.csv"
)
########################################################

library(CodelistGenerator)
library(dplyr)
library(readr)

# ------------------------------------------------------------
# ILD keyword search
# Outcome: incident adult ILD, including pulmonary fibrosis
# ------------------------------------------------------------

ild_keyword_candidates <- getCandidateCodes(
  cdm = cdm,
  keywords = c(
    "interstitial lung disease",
    "interstitial lung disorder",
    "interstitial pulmonary disease",
    "interstitial pulmonary fibrosis",
    "pulmonary fibrosis",
    "idiopathic pulmonary fibrosis"
  ),
  domains = "Condition",
  standardConcept = "Standard",
  searchInSynonyms = TRUE,
  searchNonStandard = FALSE,
  includeDescendants = TRUE,
  includeAncestor = FALSE
)

# Inspect results
View(ild_keyword_candidates)

# Number of candidate concepts
nrow(ild_keyword_candidates)

# Column names
names(ild_keyword_candidates)

# First 20 rows
head(ild_keyword_candidates, 20)

# Export for review
write_csv(
  ild_keyword_candidates,
  "ILD_keyword_candidates.csv"
)

############################################

library(CodelistGenerator)
library(dplyr)
library(readr)

# Keyword search for adult ILD / pulmonary fibrosis
ild_keyword_candidates <- getCandidateCodes(
  cdm = cdm,
  keywords = c(
    "interstitial lung disease",
    "interstitial lung disorder",
    "interstitial pulmonary disease",
    "interstitial pulmonary fibrosis",
    "pulmonary fibrosis",
    "idiopathic pulmonary fibrosis"
  ),
  domains = "Condition",
  standardConcept = "Standard",
  searchInSynonyms = TRUE,
  searchNonStandard = FALSE,
  includeDescendants = TRUE,
  includeAncestor = FALSE
)

# Check what was found
View(ild_keyword_candidates)

nrow(ild_keyword_candidates)

names(ild_keyword_candidates)

# Export this NEW object
write_csv(
  ild_keyword_candidates,
  "ILD_keyword_candidates.csv"
)



#########################################


library(dplyr)
library(readr)

# ============================================================
# 1. Import the two clinically reviewed candidate lists
# ============================================================

descendant_review <- read_csv(
  "ILD_descendant_candidates_reviewed.csv"
)

keyword_review <- read_csv(
  "ILD_keyword_candidates_additional_reviewed.csv"
)

# Check column names first
names(descendant_review)
names(keyword_review)


################################
