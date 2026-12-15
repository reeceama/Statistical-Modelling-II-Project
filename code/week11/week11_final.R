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


# ---- Sufia: 2. the injury mixed model against fixed effects ----

# ----- 2.1 Singular fit and intraclass correlation -----

# The ordinary week 4 logistic model, to compare with the mixed model in section 1.
glm_model <- glm(injured ~ age + training_load + prev_injuries, family = binomial, data = player_data)

# The fit is singular because the team variance is 0, and so is the intraclass correlation on the latent scale.
isSingular(glmm_model)
team_variance_injury / (team_variance_injury + pi^2 / 3)

# ----- 2.2 Team as a fixed effect -----

# Team as 23 fixed effects doesn't help either (deviance 20.9 on 23 df, p = 0.588).
fixed_team <- glm(injured ~ age + training_load + prev_injuries + team, family = binomial, data = player_data)
anova(glm_model, fixed_team, test = "Chisq")

# ----- 2.3 Odds ratios and CIs -----

or_table <- data.frame(
  glm = exp(coef(glm_model)),
  glmm = exp(fixef(glmm_model)),
  fixed_team = exp(coef(fixed_team))[1:4]
)
# The mixed model gives the same odds ratios as the ordinary logistic model: age 1.11, training load 1.38 and previous injuries 1.67.
# With team as a fixed effect they move only slightly (1.11, 1.32 and 1.71).
round(or_table, 3)
write.csv(round(or_table, 3), "outputs/week11/final/sufia_odds_ratios_glm_vs_glmm.csv")

glm_ci <- exp(suppressMessages(confint(glm_model)))
glmm_ci <- exp(suppressMessages(confint(glmm_model, parm = "beta_", method = "profile")))
ci_compare <- data.frame(
  glm_lower = glm_ci[, 1],
  glm_upper = glm_ci[, 2],
  glmm_lower = glmm_ci[, 1],
  glmm_upper = glmm_ci[, 2]
)
# The 95% profile CIs are identical too: age 1.05 to 1.18, training load 1.11 to 1.71, previous injuries 1.40 to 2.00.
round(ci_compare, 3)

# ----- 2.4 Comparing the models -----

aic_table <- data.frame(
  model = c("GLM (no team)", "GLMM (random team intercept)", "GLM (team as fixed effect)"),
  AIC = round(c(AIC(glm_model), AIC(glmm_model), AIC(fixed_team)), 2)
)
# AIC: ordinary logistic 547.3, random team intercept 549.3 (the extra variance parameter adds 2), team as fixed effect 572.4.
# The ordinary logistic model is best, so conclusions don't change: injury risk doesn't vary between teams, as in weeks 3 and 8.
aic_table
write.csv(aic_table, "outputs/week11/final/sufia_aic_comparison.csv", row.names = FALSE)

# The team variance is tested on the edge of its range (0), so the p-value is halved. The statistic is 0 (p = 0.5).
lrt_stat <- as.numeric(2 * (logLik(glmm_model) - logLik(glm_model)))
lrt_stat
0.5 * pchisq(lrt_stat, df = 1, lower.tail = FALSE)
