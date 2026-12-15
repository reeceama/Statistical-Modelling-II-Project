# Week 11 — Generalised linear mixed models
# Shared final code. Add good work from your rough work file at the bottom under:
# # ---- Name (15 Oct): what it does ----
# Save outputs to outputs/week11/

source("code/setup.R")
library(lme4)
library(ggplot2)

# Every output from this file is saved in outputs/week11/final, separate from the rough work outputs.
dir.create("outputs/week11/final", showWarnings = FALSE, recursive = TRUE)


# ---- Saema: 1. random team intercept in the injury model ----

# ----- 1.1 The mixed model -----

# The week 4 injury model with a random intercept for team, since players are grouped within teams.
# The random intercept lets each team's baseline injury risk differ.
glmm_model <- glmer(
  injured ~ age + training_load + prev_injuries + (1 | team),
  family = binomial(link = "logit"), data = player_data,
  control = glmerControl(optimizer = "bobyqa")
)
summary(glmm_model)

# ----- 1.2 Between-team variance -----

# The between-team variance and SD are both estimated as 0, so baseline injury risk doesn't differ between teams
# once age, training load and previous injuries are allowed for.
variance_table <- as.data.frame(VarCorr(glmm_model))
variance_table
team_variance_injury <- variance_table$vcov[1]
c(team_variance = team_variance_injury, team_sd = sqrt(team_variance_injury))
write.csv(variance_table, "outputs/week11/final/saema_glmm_random_intercept_variance.csv", row.names = FALSE)
