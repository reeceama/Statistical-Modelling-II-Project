# ============================================================
# WEEK 06 — Poisson regression
# Rough exploratory work: Saema
# Keep everything; move good work into week06_final.R.
# Save outputs to outputs/week06/ with your name in the file name.
# ============================================================


# 1. LOAD SETUP

source("code/setup.R")


# 2. LOAD REQUIRED LIBRARIES

library(ggplot2)
library(dplyr)
library(tidyr)


# 3. CREATE OUTPUT FOLDER

dir.create(
  "outputs/week06",
  recursive = TRUE,
  showWarnings = FALSE
)


# 4. POISSON MODEL SELECTION FOR GOALS SCORED

# Aim: test the home_away x opponent_rank interaction
# and each main term.


# Full model including interaction.

poisson_full <- glm(
  goals_scored ~ home_away * opponent_rank,
  family = poisson(link = "log"),
  data = match_data
)

summary(poisson_full)


# 5. ADDITIVE MODEL WITHOUT INTERACTION

poisson_additive <- glm(
  goals_scored ~ home_away + opponent_rank,
  family = poisson(link = "log"),
  data = match_data
)

summary(poisson_additive)


# 6. LIKELIHOOD-RATIO TEST FOR INTERACTION

# Does the interaction improve the model?

interaction_test <- anova(
  poisson_additive,
  poisson_full,
  test = "Chisq"
)

print(interaction_test)


# 7. TEST MAIN EFFECTS

# Test each term in the additive model by deleting
# one term at a time.

main_effect_tests <- drop1(
  poisson_additive,
  test = "Chisq"
)

print(main_effect_tests)


# 8. AIC COMPARISON

# Lower AIC indicates a better trade-off between fit
# and complexity among the models being compared.

aic_additive_full <- AIC(
  poisson_additive,
  poisson_full
)

print(aic_additive_full)


# 9. COMPARE NULL MODEL WITH ADDITIVE MODEL

poisson_null <- glm(
  goals_scored ~ 1,
  family = poisson(link = "log"),
  data = match_data
)


null_additive_test <- anova(
  poisson_null,
  poisson_additive,
  test = "Chisq"
)

print(null_additive_test)


# Compare all three models using AIC.

aic_all_models <- AIC(
  poisson_null,
  poisson_additive,
  poisson_full
)

print(aic_all_models)


# 10. SAVE MODEL COMPARISON RESULTS


# Save interaction likelihood-ratio test.

write.csv(
  as.data.frame(interaction_test),
  "outputs/week06/saema_poisson_interaction_likelihood_ratio_test.csv",
  row.names = TRUE
)


# Save main effect tests.

write.csv(
  as.data.frame(main_effect_tests),
  "outputs/week06/saema_poisson_additive_main_effect_tests.csv",
  row.names = TRUE
)


# Save AIC comparison.

write.csv(
  as.data.frame(aic_all_models),
  "outputs/week06/saema_poisson_model_aic_comparison.csv",
  row.names = FALSE
)


# Save null versus additive test.

write.csv(
  as.data.frame(null_additive_test),
  "outputs/week06/saema_poisson_null_vs_additive_test.csv",
  row.names = TRUE
)


# 11. SAVE MODEL SUMMARIES AS A TEXT FILE

sink(
  "outputs/week06/saema_poisson_model_summaries.txt"
)

cat("FULL POISSON MODEL\n")
print(summary(poisson_full))

cat("\nADDITIVE POISSON MODEL\n")
print(summary(poisson_additive))

cat("\nNULL POISSON MODEL\n")
print(summary(poisson_null))

sink()


# 12. REPORT POINT

# State whether the interaction is supported by the
# likelihood-ratio test and AIC.
#
# Then report which main effects are retained.
#
# Use the test results, AIC, model hierarchy and subject
# context together; do not select terms from p-values alone.


