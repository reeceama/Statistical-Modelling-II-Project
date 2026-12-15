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


# ---- Summer: 3. random team intercept for minutes played ----

# ----- 3.1 The data -----

# Does playing time vary between teams after allowing for training load and position?
# The 620 players come from 24 teams. Minutes played range from 105 to 3960 (median 2544).
nlevels(player_data$team)
table(player_data$team)
summary(player_data$minutes_played)

# ----- 3.2 The week 2 model and the mixed model -----

# Both are fitted by maximum likelihood so their AICs can be compared.
linear_model_w11 <- lm(minutes_played ~ training_load + position, data = player_data)
mixed_model_w11 <- lmer(minutes_played ~ training_load + position + (1 | team), data = player_data, REML = FALSE)
summary(mixed_model_w11)
isSingular(mixed_model_w11)

# ----- 3.3 Team variance and intraclass correlation -----

team_variance <- as.numeric(VarCorr(mixed_model_w11)$team[1, 1])
residual_variance <- sigma(mixed_model_w11)^2
icc <- team_variance / (team_variance + residual_variance)
# The team variance is 6370 (SD 79.8 minutes) and the residual variance 356000 (SD 597 minutes).
# The intraclass correlation is 0.0176, so only 1.76% of the remaining variation in minutes played is between teams.
team_variance
residual_variance
icc

# The AICs are almost the same (9708 for both), so the random team intercept doesn't improve the fit.
# The mixed model isn't singular, but that doesn't mean the team effect is needed.

model_comparison_w11 <- data.frame(
  Model = c("Ordinary linear regression", "Random intercept mixed model"),
  AIC = c(AIC(linear_model_w11), AIC(mixed_model_w11))
)
model_comparison_w11
write.csv(model_comparison_w11, "outputs/week11/final/summer_model_comparison.csv", row.names = FALSE)

variance_results_w11 <- data.frame(
  Team_Variance = team_variance,
  Residual_Variance = residual_variance,
  Team_SD = sqrt(team_variance),
  Residual_SD = sqrt(residual_variance),
  ICC = icc,
  ICC_Percent = icc * 100
)
variance_results_w11
write.csv(variance_results_w11, "outputs/week11/final/summer_variance_icc.csv", row.names = FALSE)


# ---- Reece: 4. team effects ----

# ----- 4.1 Team effects on minutes played -----

# Each team's predicted effect from the mixed model in section 3 (how many minutes above or below average its players get), with a 95% interval.
team_effects <- as.data.frame(ranef(mixed_model_w11, condVar = TRUE))
team_effects <- data.frame(
  team = team_effects$grp,
  effect = team_effects$condval,
  lower_95 = team_effects$condval - 1.96 * team_effects$condsd,
  upper_95 = team_effects$condval + 1.96 * team_effects$condsd
)
team_effects <- team_effects[order(team_effects$effect), ]
# Effects range from 112 minutes below average (Stanwick City) to 88.5 above (Jarrow Athletic).
# Every interval includes 0, so no single team stands out from the rest.
team_effects
write.csv(team_effects, "outputs/week11/final/reece_minutes_team_effects.csv", row.names = FALSE)

png("outputs/week11/final/reece_minutes_team_effects.png", width = 800, height = 700, res = 120)
par(mar = c(5, 9, 4, 2))
plot(team_effects$effect, 1:nrow(team_effects), xlim = range(team_effects[, 3:4]), yaxt = "n", pch = 19,
     main = "Predicted team effects on minutes played", xlab = "Minutes above or below average", ylab = "")
segments(team_effects$lower_95, 1:nrow(team_effects), team_effects$upper_95, 1:nrow(team_effects))
abline(v = 0, lty = 2)
axis(2, at = 1:nrow(team_effects), labels = team_effects$team, las = 1, cex.axis = 0.7)
dev.off()

# ----- 4.2 Team effects on injury, with the week 10 interaction -----

# The injury model with a random team intercept, using the week 10 model with the age x training load interaction.
injury_mixed <- glmer(injured ~ age * training_load + prev_injuries + (1 | team), data = player_data, family = binomial)
# The team variance is 0 here too, so every team's predicted effect is exactly 0 and there's nothing to plot.
VarCorr(injury_mixed)
range(ranef(injury_mixed)$team)

# Team makes little or no difference. No team's effect on minutes played is clearly different from 0,
# and for injury there are no team differences at all, even with the age x training load interaction from week 10.
