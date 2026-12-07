# Week 11 - Mixed-effects models
# Rough exploratory work: Sabrina
# Section 5: Random slopes for training load

source("code/setup.R")

library(lme4)
library(ggplot2)
library(dplyr)

dir.create(
  "outputs/week11",
  recursive = TRUE,
  showWarnings = FALSE
)


# ----- 1. Prepare the data -----

# Players are grouped within teams, so observations
# from the same team may not be independent.

week11_data <- player_data

week11_data$team <- factor(week11_data$team)

week11_data$position <- relevel(
  factor(week11_data$position),
  ref = "GK"
)

# Centre training load to make the random intercept
# easier to interpret and improve numerical stability.

mean_training <- mean(week11_data$training_load)

week11_data$training_centred <-
  week11_data$training_load - mean_training

# Check the number of players and teams.

nrow(week11_data)
length(unique(week11_data$team))

# Check variation in training load within teams.

table(
  week11_data$team,
  week11_data$training_load
)

colSums(is.na(week11_data[, c(
  "team",
  "training_load",
  "position",
  "minutes_played"
)]))


# ----- 2. Random intercept model -----

# Retain the predictors from the Week 2 linear model.
# Allow average minutes played to vary between teams,
# while keeping the training load effect constant.

random_intercept_model <- lmer(
  minutes_played ~ training_centred + position +
    (1 | team),
  data = week11_data,
  REML = FALSE
)

summary(random_intercept_model)

VarCorr(random_intercept_model)


# ----- 3. Random intercept and slope model -----

# Allow both the intercept and the effect of
# training load to vary between teams.

random_slope_model <- lmer(
  minutes_played ~ training_centred + position +
    (1 + training_centred | team),
  data = week11_data,
  REML = FALSE,
  control = lmerControl(
    optimizer = "bobyqa",
    optCtrl = list(maxfun = 100000)
  )
)

summary(random_slope_model)

VarCorr(random_slope_model)


# ----- 4. Check model stability -----

# A singular fit may indicate that the data do not
# support the full random-effects structure.

intercept_singular <- isSingular(
  random_intercept_model
)

slope_singular <- isSingular(
  random_slope_model
)

cat("\nRandom intercept model singular:\n")
print(intercept_singular)

cat("\nRandom slope model singular:\n")
print(slope_singular)

cat("\nRandom slope convergence messages:\n")
print(
  random_slope_model@optinfo$conv$lme4$messages
)


# ----- 5. Compare the models -----

# Both models use maximum likelihood and the same
# observations and fixed effects.

# Compare AIC, BIC and the likelihood ratio test.

model_test <- anova(
  random_intercept_model,
  random_slope_model
)

print(model_test)

# The likelihood ratio test is approximate because
# random-effect variances lie on the boundary
# of the parameter space under the null hypothesis.

model_comparison <- data.frame(
  model = c(
    "Random intercept",
    "Random intercept and slope"
  ),
  observations = c(
    nobs(random_intercept_model),
    nobs(random_slope_model)
  ),
  AIC = c(
    AIC(random_intercept_model),
    AIC(random_slope_model)
  ),
  BIC = c(
    BIC(random_intercept_model),
    BIC(random_slope_model)
  ),
  log_likelihood = c(
    as.numeric(logLik(random_intercept_model)),
    as.numeric(logLik(random_slope_model))
  ),
  singular = c(
    intercept_singular,
    slope_singular
  )
)

model_comparison$delta_AIC <-
  model_comparison$AIC - min(model_comparison$AIC)

print(model_comparison, digits = 5)


# ----- 6. Compare fixed effects -----

# Check whether allowing team-specific slopes
# changes the estimated population-level effects.

fixed_effect_comparison <- data.frame(
  term = names(fixef(random_intercept_model)),
  random_intercept = unname(
    fixef(random_intercept_model)
  ),
  random_slope = unname(
    fixef(random_slope_model)
  )
)

fixed_effect_comparison$difference <-
  fixed_effect_comparison$random_slope -
  fixed_effect_comparison$random_intercept

print(fixed_effect_comparison, digits = 5)


# ----- 7. Examine random-effect variances -----

intercept_variance <- as.data.frame(
  VarCorr(random_intercept_model)
)

slope_variance <- as.data.frame(
  VarCorr(random_slope_model)
)

print(intercept_variance)

print(slope_variance)

# Calculate the intraclass correlation for the
# random intercept model.

team_variance <- as.numeric(
  VarCorr(random_intercept_model)$team[1, 1]
)

residual_variance <-
  sigma(random_intercept_model)^2

ICC <- team_variance /
  (team_variance + residual_variance)

cat("\nIntraclass correlation:\n")
print(ICC)


# ----- 8. Estimate team-specific slopes -----

# The slope for each team is the overall fixed
# training load effect plus its random deviation.

team_effects <- ranef(random_slope_model)$team

overall_slope <- fixef(
  random_slope_model
)["training_centred"]

team_slopes <- data.frame(
  team = rownames(team_effects),
  random_intercept = team_effects[["(Intercept)"]],
  random_slope = team_effects[["training_centred"]],
  estimated_slope = as.numeric(overall_slope) +
    team_effects[["training_centred"]]
)

team_slopes <- team_slopes[
  order(team_slopes$estimated_slope),
]

print(team_slopes, row.names = FALSE)

cat("\nRange of estimated team slopes:\n")
print(range(team_slopes$estimated_slope))

cat("\nOverall training load effect:\n")
print(overall_slope)


# ----- 9. Plot team-specific slopes -----

# Compare the estimated training load effect
# for each team with the population-level effect.

team_slope_plot <- ggplot(
  team_slopes,
  aes(
    x = estimated_slope,
    y = reorder(team, estimated_slope)
  )
) +
  geom_vline(
    xintercept = 0,
    colour = "grey70",
    linetype = "dotted"
  ) +
  geom_vline(
    xintercept = as.numeric(overall_slope),
    colour = "firebrick",
    linetype = "dashed",
    linewidth = 0.8
  ) +
  geom_point(
    colour = "steelblue",
    size = 2.8
  ) +
  labs(
    title = "Team-specific training load effects",
    subtitle = "Estimated slopes from the random slope model",
    x = "Estimated change in minutes per unit of training load",
    y = NULL,
    caption = paste(
      "Red dashed line: population-level effect.",
      "Points are conditional team estimates."
    )
  ) +
  theme_minimal(base_size = 12) +
  theme(
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold"),
    plot.caption = element_text(hjust = 0)
  )

print(team_slope_plot)


# ----- 10. Save outputs -----

write.csv(
  model_comparison,
  "outputs/week11/sabrina_model_comparison.csv",
  row.names = FALSE
)

write.csv(
  team_slopes,
  "outputs/week11/sabrina_team_slopes.csv",
  row.names = FALSE
)

ggsave(
  "outputs/week11/sabrina_random_slopes.png",
  plot = team_slope_plot,
  width = 10,
  height = 8,
  dpi = 300
)


# ----- 11. Interpretation -----

# The random intercept model accounts for
# differences in average minutes played between teams.

# The random slope model additionally allows the
# association between training load and minutes
# played to differ between teams.

# A lower AIC or BIC indicates a preferred balance
# between model fit and complexity.

# If the random slope variance is close to zero,
# or the model is singular, the simpler random
# intercept model may be more appropriate.

# The likelihood ratio test should be interpreted
# cautiously alongside the information criteria
# and random-effect variance estimates.

# Team-specific slopes are conditional estimates
# and are not separate significance tests.

# The models describe associations rather than
# establishing causal relationships.


# ----- 12. Display final results -----

cat("\n----- WEEK 11 RANDOM SLOPES -----\n")

cat("\nNumber of players:\n")
print(nrow(week11_data))

cat("\nNumber of teams:\n")
print(length(unique(week11_data$team)))

cat("\nModel comparison:\n")
print(model_comparison, digits = 5)

cat("\nLikelihood ratio test:\n")
print(model_test)

cat("\nFixed-effect comparison:\n")
print(fixed_effect_comparison, digits = 5)

cat("\nRandom intercept model variance:\n")
print(intercept_variance)

cat("\nRandom slope model variance:\n")
print(slope_variance)

cat("\nRandom intercept model singular:\n")
print(intercept_singular)

cat("\nRandom slope model singular:\n")
print(slope_singular)

cat("\nRandom slope convergence messages:\n")
print(
  random_slope_model@optinfo$conv$lme4$messages
)

cat("\nIntraclass correlation:\n")
print(ICC)

cat("\nRange of team-specific slopes:\n")
print(range(team_slopes$estimated_slope))

cat("\nPopulation-level training load effect:\n")
print(overall_slope)

print(team_slope_plot)

cat("\nAll Week 11 outputs have been saved.\n")
# ----- 13. Final interpretation -----

# The random slope model was fitted to investigate whether
# the association between training load and minutes played
# varies across teams.

# Both models were fitted using 620 player observations.
# The random intercept model had a lower AIC
# (9707.969 compared with 9711.818) and a lower BIC
# (9738.977 compared with 9751.685).

# The likelihood ratio test produced a statistic of
# 0.1512 and an approximate p-value of 0.9272, suggesting
# little evidence that adding random slopes improves fit.

# However, the usual chi-squared approximation should
# be interpreted cautiously because random-effect
# variance parameters lie on the boundary under the null.

# The random slope model also produced a singular fit,
# with an intercept-slope correlation of -1.
# This suggests that the full random-effects covariance
# structure is not reliably supported by the data.

# The population-level training load coefficient in the
# random slope model was approximately 140.45 minutes.
# Estimated team-specific slopes ranged from 126.30
# to 157.10 minutes per unit increase in training load.
# These estimates should be interpreted cautiously
# because of the singular fit.

# The intraclass correlation from the random intercept
# model was approximately 0.0176, suggesting that around
# 1.76% of the remaining variation is attributable to
# differences between teams.

# Overall, the random intercept model is preferred.
# It accounts for clustering within teams while avoiding
# unnecessary model complexity.

# There is insufficient evidence to conclude that the
# association between training load and minutes played
# varies substantially between teams.