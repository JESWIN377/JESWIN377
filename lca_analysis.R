# =============================================================================
# Project : Latent Class Analysis of Behavioural and Quit Intentions
#           Among Smokers in Semi-Urban India
# Author  : Jeswin Biju
#           M.Sc. Biostatistics, St. Thomas College Autonomous, Palai
# Dataset : Community-based survey, Vedapatti, Tamil Nadu (N ≈ 600)
# Purpose : Identify latent subgroups of smokers based on nicotine dependence,
#           motivational readiness (MQ1), and quit intention (MQ2)
# Date    : 2026
# =============================================================================


# -----------------------------------------------------------------------------
# SECTION 1: Load Required Libraries
# -----------------------------------------------------------------------------

library(haven)    # For reading SPSS (.sav) files
library(poLCA)    # For Latent Class Analysis (LCA)


# -----------------------------------------------------------------------------
# SECTION 2: Import Data
# -----------------------------------------------------------------------------

# Opens a file chooser dialog — select your .sav dataset
data <- read_sav(file.choose())


# -----------------------------------------------------------------------------
# SECTION 3: Extract Indicator Variables
# -----------------------------------------------------------------------------

# FTNDCAT : Fagerström Test for Nicotine Dependence (categorical)
#           Measures physical nicotine dependence level
# MQ1CAT  : Motivational variable 1 (categorical) — e.g. readiness to quit
# MQ2CAT  : Motivational variable 2 (categorical) — e.g. quit intention stage

ftndcat <- data$FTNDCAT
mq1     <- data$MQ1CAT
mq2     <- data$MQ2CAT


# -----------------------------------------------------------------------------
# SECTION 4: Prepare Data Frame for LCA
# Note: poLCA requires all indicator variables to be factors
# -----------------------------------------------------------------------------

lca_data <- data.frame(ftndcat, mq1, mq2)
lca_data <- data.frame(lapply(lca_data, as.factor))


# -----------------------------------------------------------------------------
# SECTION 5: Define LCA Formula
# The formula specifies indicator variables on the left; ~ 1 means
# no covariates — a standard unconditional LCA
# -----------------------------------------------------------------------------

f <- cbind(ftndcat, mq1, mq2) ~ 1


# -----------------------------------------------------------------------------
# SECTION 6: Fit LCA Models for 2 to 5 Classes
# maxiter = 5000 ensures convergence for complex solutions
# -----------------------------------------------------------------------------

set.seed(123)   # For reproducibility of random starting values

lca2 <- poLCA(f, lca_data, nclass = 2, maxiter = 5000)
lca3 <- poLCA(f, lca_data, nclass = 3, maxiter = 5000)
lca4 <- poLCA(f, lca_data, nclass = 4, maxiter = 5000)
lca5 <- poLCA(f, lca_data, nclass = 5, maxiter = 5000)


# -----------------------------------------------------------------------------
# SECTION 7: Model Fit Comparison
# AIC (Akaike Information Criterion)  — lower = better fit, penalises complexity
# BIC (Bayesian Information Criterion) — lower = better fit, stronger penalty
# Select the model with the lowest BIC that is still interpretable
# -----------------------------------------------------------------------------

fit_comparison <- data.frame(
  Classes = 2:5,
  AIC     = c(lca2$aic, lca3$aic, lca4$aic, lca5$aic),
  BIC     = c(lca2$bic, lca3$bic, lca4$bic, lca5$bic)
)

print(fit_comparison)


# -----------------------------------------------------------------------------
# SECTION 8: Examine the Optimal Model (3-Class Solution)
# Change lca3 to whichever model was selected based on fit indices above
# -----------------------------------------------------------------------------

# Class membership counts
class_counts <- table(lca3$predclass)
print(class_counts)

# Class membership proportions (%)
class_proportions <- prop.table(table(lca3$predclass)) * 100
print(round(class_proportions, 2))

# Conditional item-response probabilities per class
# These describe the "profile" of each latent class
print(lca3$probs)


# =============================================================================
# END OF SCRIPT
# =============================================================================
