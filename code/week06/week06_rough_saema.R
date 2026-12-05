# Week 06 — Poisson regression
# Rough exploratory work: Saema
# Keep everything; move good work into week06_final.R.
# Save outputs to outputs/week06/ with your name in the file name.

library(ggplot2)
library(dplyr)
library(tidyr)

# Run this script with the project root as the working directory.
# The project root should contain the data/, code/, and outputs/ folders.

# Create the Week 06 output folder if it does not already exist.
dir.create("outputs/week06", recursive = TRUE, showWarnings = FALSE)

players <- read.csv("data/league_players.csv")
matches <- read.csv("data/ashford_matches.csv")

players <- players %>%
  mutate(
    team = factor(team),
    position = factor(position),
    training_load = ordered(training_load, levels = 1:5),
    injured = as.integer(injured)
  )

matches <- matches %>%
  mutate(home_away = factor(home_away, levels = c("Away", "Home")))

# WEEK 06 — Section 2: Poisson model selection for goals_scored
# Aim: test the home_away x opponent_rank interaction and each main term.

# Full model including interaction.
poisson_full <- glm(
  goals_scored ~ home_away * opponent_rank,
  family = poisson(link = "log"),
  data = matches
)

summary(poisson_full)

# Additive model without interaction.
poisson_additive <- glm(
  goals_scored ~ home_away + opponent_rank,
  family = poisson(link = "log"),
  data = matches
)

summary(poisson_additive)

# Likelihood-ratio test: does the interaction improve the model?
interaction_test <- anova(
  poisson_additive,
  poisson_full,
  test = "Chisq"
)

print(interaction_test)

# Test each term in the additive model by deleting one term at a time.
main_effect_tests <- drop1(poisson_additive, test = "Chisq")
print(main_effect_tests)

# AIC comparison: lower AIC indicates a better trade-off between fit and
# complexity among the models being compared.
aic_additive_full <- AIC(poisson_additive, poisson_full)
print(aic_additive_full)

# Also compare the null model with the additive model.
poisson_null <- glm(
  goals_scored ~ 1,
  family = poisson(link = "log"),
  data = matches
)

null_additive_test <- anova(
  poisson_null,
  poisson_additive,
  test = "Chisq"
)

print(null_additive_test)

aic_all_models <- AIC(poisson_null, poisson_additive, poisson_full)
print(aic_all_models)

# Save model comparison results for the group to review.
write.csv(
  as.data.frame(interaction_test),
  "outputs/week06/saema_poisson_interaction_likelihood_ratio_test.csv",
  row.names = TRUE
)

write.csv(
  as.data.frame(main_effect_tests),
  "outputs/week06/saema_poisson_additive_main_effect_tests.csv",
  row.names = TRUE
)

write.csv(
  as.data.frame(aic_all_models),
  "outputs/week06/saema_poisson_model_aic_comparison.csv",
  row.names = FALSE
)

write.csv(
  as.data.frame(null_additive_test),
  "outputs/week06/saema_poisson_null_vs_additive_test.csv",
  row.names = TRUE
)

# Save model summaries as a text file.
sink("outputs/week06/saema_poisson_model_summaries.txt")
cat("FULL POISSON MODEL\n")
print(summary(poisson_full))
cat("\nADDITIVE POISSON MODEL\n")
print(summary(poisson_additive))
cat("\nNULL POISSON MODEL\n")
print(summary(poisson_null))
sink()

# Report point:
# State whether the interaction is supported by the likelihood-ratio test
# and AIC. Then report which main effects are retained. Use the test results,
# AIC, model hierarchy and subject context together; do not select terms from
# p-values alone.

# Source the shared project setup script.
source("code/setup.R")

