# =============================================================================
# Project : Latent Class Analysis of Behavioural and Quit Intentions
#           Among Smokers in Semi-Urban India
# Author  : Jeswin Biju
#           M.Sc. Biostatistics, St. Thomas College Autonomous, Palai
# Dataset : Survey data with Motivation scale items
# Purpose : Assess internal consistency (Cronbach's alpha) and factor
#           structure (EFA) of the Motivation scale for smoking cessation
# Date    : 2026
# =============================================================================


# -----------------------------------------------------------------------------
# SECTION 1: Load Required Libraries
# -----------------------------------------------------------------------------

library(readxl)   # For reading Excel (.xlsx) files
library(psych)    # For Cronbach's alpha and Exploratory Factor Analysis (EFA)


# -----------------------------------------------------------------------------
# SECTION 2: Import Data
# Opens a file chooser dialog — select your Excel dataset
# -----------------------------------------------------------------------------

df <- read_excel(file.choose())

# Preview the first few rows to confirm the data loaded correctly
head(df)


# -----------------------------------------------------------------------------
# SECTION 3: Select Motivation Scale Items
# These 6 items form the Motivation subscale used for reliability analysis
# All items must be numeric for alpha and EFA
# -----------------------------------------------------------------------------

att_num <- df[, c(
  "Importance",        # Perceived importance of quitting
  "confidence",        # Self-efficacy / confidence to quit
  "planning to quit",  # Behavioural intention — quit planning
  "hike in cost",      # Economic motivator — cost of tobacco
  "public opinion",    # Social norm influence on quit motivation
  "Objection"          # Resistance or barriers to quitting
)]


# -----------------------------------------------------------------------------
# SECTION 4: Cronbach's Alpha — Internal Consistency Reliability
# check.keys = TRUE automatically reverses negatively correlated items
# Acceptable threshold: alpha >= 0.70 (Nunnally, 1978)
# -----------------------------------------------------------------------------

alpha_res <- psych::alpha(att_num, check.keys = TRUE)

# Item-level statistics (corrected item-total correlations, alpha-if-deleted)
print(alpha_res$item.stats)

# Overall scale reliability coefficient
cat("\nCronbach's Alpha (overall):", round(alpha_res$total$raw_alpha, 3), "\n")


# -----------------------------------------------------------------------------
# SECTION 5: Exploratory Factor Analysis (EFA)
# nfactors = 2   : Extract 2 factors (based on theory / scree plot)
# rotate = "oblimin" : Oblique rotation — allows factors to correlate
#                      (appropriate for psychological/behavioural constructs)
# fm = "ml"      : Maximum likelihood estimation
# -----------------------------------------------------------------------------

efa_result <- fa(
  att_num,
  nfactors = 2,
  rotate   = "oblimin",
  fm       = "ml"
)

# Print factor loadings and model fit
print(efa_result)

# Factor loadings only (for cleaner reporting)
print(efa_result$loadings, cutoff = 0.30)


# =============================================================================
# END OF SCRIPT
# =============================================================================
