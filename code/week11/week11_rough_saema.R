# Week 11 — Generalised linear mixed models
# Rough exploratory work: Saema
# Keep everything; move good work into week11_final.R.
# Save outputs to outputs/week11/ with your name in the file name.

source("code/setup.R")

library(ggplot2)
library(dplyr)
library(tidyr)

# Run this script with the project root as the working directory.
# The project root should contain the data/, code/, and outputs/ folders.

# Create the Week 11 output folder if it does not already exist.
dir.create("outputs/week11", recursive = TRUE, showWarnings = FALSE)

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

# WEEK 11 — Section 1: Random team intercept in logistic injury model
# Aim: fit a GLMM with team as a random intercept using lme4::glmer.

if (!requireNamespace("lme4", quietly = TRUE)) install.packages("lme4")
library(lme4)

# Fixed-effects logistic model for comparison.
# Use the same fixed-effect terms as the group's selected Week 4 model.
injury_glm <- glm(
  injured ~ age + training_load + prev_injuries + bmi + position,
  family = binomial(link = "logit"),
  data = players
)

# Logistic mixed model: players are nested within teams.
injury_glmm <- glmer(
  injured ~ age + training_load + prev_injuries + bmi + position +
    (1 | team),
  family = binomial(link = "logit"),
  data = players,
  control = glmerControl(optimizer = "bobyqa")
)

print(summary(injury_glmm))

# Estimated between-team random-intercept variance and standard deviation.
variance_table <- as.data.frame(VarCorr(injury_glmm))
print(variance_table)
team_variance <- variance_table$vcov[1]
team_sd <- sqrt(team_variance)
print(team_variance)
print(team_sd)

# Compare AIC values. These models have the same fixed effects, but note that
# likelihood comparisons between GLM and GLMM should be interpreted carefully.
aic_comparison <- AIC(injury_glm, injury_glmm)
print(aic_comparison)

# Compare fixed-effect estimates.
comparison <- data.frame(
  term = names(coef(injury_glm)),
  logistic_GLM = unname(coef(injury_glm)),
  logistic_GLMM = unname(fixef(injury_glmm))
)
print(comparison)

# Save variance components, AIC comparison, and fixed-effect comparison for review.
write.csv(
  variance_table,
  "outputs/week11/saema_glmm_random_intercept_variance.csv",
  row.names = FALSE
)

write.csv(
  aic_comparison,
  "outputs/week11/saema_glm_vs_glmm_aic_comparison.csv",
  row.names = TRUE
)

write.csv(
  comparison,
  "outputs/week11/saema_glm_vs_glmm_fixed_effects.csv",
  row.names = FALSE
)

# Save model summaries and random-effect variance details as a text file.
sink("outputs/week11/saema_glmm_injury_model_summaries.txt")
cat("ORDINARY LOGISTIC MODEL (GLM)\n")
print(summary(injury_glm))
cat("\nGENERALISED LINEAR MIXED MODEL (GLMM WITH RANDOM TEAM INTERCEPT)\n")
print(summary(injury_glmm))
cat("\nBETWEEN-TEAM RANDOM-INTERCEPT VARIANCE & SD\n")
print(variance_table)
cat("\nTeam variance:", team_variance, "\n")
cat("Team SD:", team_sd, "\n")
cat("\nAIC COMPARISON\n")
print(aic_comparison)
cat("\nFIXED-EFFECTS COMPARISON\n")
print(comparison)
sink()

# Report point:
# Explain that the random intercept allows baseline injury risk to vary by team.
# Report the estimated team-level variance. Compare the fixed-effect estimates
# with the ordinary logistic model and discuss whether conclusions change.




