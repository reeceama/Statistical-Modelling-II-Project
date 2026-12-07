
# Week 06 - Poisson regression
# Rough exploratory work: Sabrina
# Section 1: Fit a Poisson GLM for goals scored

source("code/setup.R")

library(dplyr)
library(ggplot2)

dir.create(
  "outputs/week06",
  recursive = TRUE,
  showWarnings = FALSE
)


# ----- 1. Explore the response variable -----

# Goals scored is a non-negative integer count,
# making Poisson regression a suitable starting point.

str(match_data)
summary(match_data)

table(match_data$goals_scored)
table(match_data$home_away)

# Compare the mean and variance of goals scored.

goals_summary <- data.frame(
  observations = nrow(match_data),
  mean = mean(match_data$goals_scored),
  variance = var(match_data$goals_scored),
  minimum = min(match_data$goals_scored),
  maximum = max(match_data$goals_scored)
)

print(goals_summary)

# The Poisson distribution assumes that the
# conditional mean and variance are equal.
#
# The marginal mean and variance provide an initial
# indication of dispersion, but overdispersion
# should be assessed after fitting the model.


# ----- 2. Explore goals by match location -----

# Compare average goals scored at home and away.

location_summary <- match_data |>
  group_by(home_away) |>
  summarise(
    matches = n(),
    mean_goals = mean(goals_scored),
    variance_goals = var(goals_scored),
    .groups = "drop"
  )

print(location_summary)


# ----- 3. Fit the Poisson regression model -----

# Use Away as the reference category so the
# home coefficient represents the home advantage.

match_data$home_away <- relevel(
  factor(match_data$home_away),
  ref = "Away"
)

# Opponent rank is treated as a numerical predictor.
# A larger rank represents a lower-ranked opponent.
#
# The log link ensures that fitted expected goal
# counts are positive.
#
# log(mu) = beta0 + beta1 * Home + beta2 * Rank
#
# where mu is the expected number of goals scored.

poisson_model <- glm(
  goals_scored ~ home_away + opponent_rank,
  data = match_data,
  family = poisson(link = "log")
)

summary(poisson_model)


# ----- 4. Interpret the model coefficients -----

# Exponentiating the coefficients gives expected
# goal count ratios, holding other predictors fixed.
#
# Since each observation represents one match,
# the ratios can also be interpreted as ratios
# of expected goals per match.

poisson_coef <- coef(summary(poisson_model))

poisson_estimates <- poisson_coef[, 1]
poisson_se <- poisson_coef[, 2]

poisson_results <- data.frame(
  term = rownames(poisson_coef),
  coefficient = poisson_estimates,
  standard_error = poisson_se,
  count_ratio = exp(poisson_estimates),
  lower_95 = exp(
    poisson_estimates - 1.96 * poisson_se
  ),
  upper_95 = exp(
    poisson_estimates + 1.96 * poisson_se
  ),
  percentage_effect = 100 * (
    exp(poisson_estimates) - 1
  ),
  p_value = poisson_coef[, 4],
  row.names = NULL
)

# Percentage changes are not meaningful for
# the intercept, which represents a baseline mean.

poisson_results$percentage_effect[
  poisson_results$term == "(Intercept)"
] <- NA

print(poisson_results)

write.csv(
  poisson_results,
  "outputs/week06/sabrina_poisson_coefficients.csv",
  row.names = FALSE
)

# home_awayHome:
# Multiplicative difference in expected goals
# between home and away matches at the same rank.
#
# opponent_rank:
# Multiplicative change in expected goals for
# a one-unit increase in opponent rank,
# holding match location fixed.
#
# The intercept corresponds to an away match
# against an opponent ranked zero, which is
# outside the observed range and therefore
# has limited practical interpretation.


# ----- 5. Initial model fit summary -----

# Record basic model fit statistics for use in
# the group's subsequent model assessment.

poisson_fit_summary <- data.frame(
  observations = nobs(poisson_model),
  null_deviance = poisson_model$null.deviance,
  residual_deviance = deviance(poisson_model),
  residual_df = df.residual(poisson_model),
  AIC = AIC(poisson_model),
  deviance_dispersion =
    deviance(poisson_model) /
    df.residual(poisson_model),
  pearson_dispersion =
    sum(residuals(
      poisson_model, type = "pearson"
    )^2) / df.residual(poisson_model)
)

print(poisson_fit_summary)

# Dispersion estimates substantially above one
# may indicate overdispersion.
#
# Further diagnostics are needed before deciding
# whether the Poisson model is adequate.


# ----- 6. Generate fitted goal counts -----

# Predict expected goals across the observed range
# of opponent ranks for home and away matches.

prediction_data <- expand.grid(
  opponent_rank = seq(
    min(match_data$opponent_rank),
    max(match_data$opponent_rank),
    length.out = 100
  ),
  home_away = levels(match_data$home_away)
)

# Calculate confidence intervals on the link scale
# before transforming back to expected goal counts.

poisson_predictions <- predict(
  poisson_model,
  newdata = prediction_data,
  type = "link",
  se.fit = TRUE
)

prediction_data$expected_goals <-
  exp(poisson_predictions$fit)

prediction_data$lower_95 <- exp(
  poisson_predictions$fit -
    1.96 * poisson_predictions$se.fit
)

prediction_data$upper_95 <- exp(
  poisson_predictions$fit +
    1.96 * poisson_predictions$se.fit
)


# ----- 7. Plot observed and fitted goals -----

# Show the relationship between opponent rank
# and expected goals for home and away matches.
#
# Shaded regions represent pointwise 95% confidence
# intervals for the expected goal count, rather
# than prediction intervals for individual matches.

poisson_plot <- ggplot(
  prediction_data,
  aes(
    x = opponent_rank,
    y = expected_goals,
    colour = home_away,
    fill = home_away
  )
) +
  geom_ribbon(
    aes(
      ymin = lower_95,
      ymax = upper_95
    ),
    alpha = 0.15,
    colour = NA
  ) +
  geom_line(linewidth = 1) +
  geom_point(
    data = match_data,
    aes(
      x = opponent_rank,
      y = goals_scored,
      colour = home_away
    ),
    inherit.aes = FALSE,
    size = 2.5,
    alpha = 0.7,
    position = position_jitter(
      width = 0.12,
      height = 0,
      seed = 123
    )
  ) +
  scale_colour_manual(
    values = c(
      "Away" = "steelblue",
      "Home" = "firebrick"
    )
  ) +
  scale_fill_manual(
    values = c(
      "Away" = "steelblue",
      "Home" = "firebrick"
    )
  ) +
  scale_x_continuous(
    breaks = c(1, 5, 10, 15, 20, 24)
  ) +
  labs(
    title = "Poisson regression of goals scored",
    subtitle = "Observed goals and fitted expected counts",
    x = "Opponent rank",
    y = "Goals scored per match",
    colour = "Match location",
    fill = "Match location"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    legend.position = "bottom",
    plot.title = element_text(face = "bold")
  )

print(poisson_plot)

ggsave(
  "outputs/week06/sabrina_poisson_fitted.png",
  plot = poisson_plot,
  width = 9,
  height = 6,
  dpi = 300
)


# ----- 8. Methodological conclusions -----

# Poisson regression provides a natural starting
# point for modelling the number of goals scored.
#
# The log link ensures positive expected counts
# and allows multiplicative interpretation of
# the explanatory variables.
#
# The model assumes independent match outcomes,
# equal conditional means and variances, and a
# linear relationship between opponent rank
# and the log of the expected goal count.
#
# The unusual 8-0 result identified in Week 5
# is retained because there is no confirmed
# reason to treat it as a data error.
#
# Its potential influence and any evidence of
# overdispersion should be investigated during
# the group's subsequent diagnostic analysis.
#
# The fitted model describes associations rather
# than establishing causal relationships.


# ----- 9. Display final results -----

cat("\n----- WEEK 6 POISSON REGRESSION -----\n")

cat("\nSummary of goals scored:\n")
print(goals_summary)

cat("\nGoals scored by match location:\n")
print(location_summary)

cat("\nPoisson regression coefficients:\n")
print(poisson_results, digits = 4)

cat("\nInitial model fit statistics:\n")
print(poisson_fit_summary, digits = 4)

cat("\nAll Week 6 outputs have been saved.\n")

# ----- 10. Interpretation of results -----

# The Poisson regression model was fitted to 46
# matches, consisting of 23 home and 23 away games.

# Both home_away and opponent_rank are statistically
# significant at the 5% level.

# The coefficient for home matches is 0.69315,
# corresponding to an expected count ratio of 2.00
# (95% CI: 1.169 to 3.421, p = 0.0114).
#
# Ashford is expected to score twice as many goals
# at home as away, holding opponent rank constant.
# This provides evidence of a home advantage.

# The coefficient for opponent rank is 0.05435,
# corresponding to an expected count ratio of 1.0559
# (95% CI: 1.0165 to 1.0968, p = 0.0051).
#
# Each one-place increase in opponent rank is
# associated with a 5.59% increase in expected goals,
# holding match location constant.
#
# This suggests Ashford tends to score more goals
# against lower-ranked opponents.

# The fitted curves show increasing expected goal
# counts as opponent rank increases, with higher
# expected counts for home matches throughout.

# The confidence intervals become wider towards
# higher opponent ranks, indicating greater
# uncertainty in the estimated expected counts.

# The null deviance is 64.84 and the residual
# deviance is 49.78 on 43 degrees of freedom.
# The model has an AIC of 133.4.

# Although the raw variance (1.994) exceeds the
# raw mean (1.304), the Pearson dispersion statistic
# is 0.9904 and the deviance dispersion is 1.158.
#
# These values provide no strong initial evidence
# of overdispersion after accounting for match
# location and opponent rank.

# The unusual 8-0 home victory remains in the model.
# Its potential influence should be investigated
# before drawing final conclusions about model fit.

# Overall, the Poisson model provides a reasonable
# starting point for modelling goals scored, with
# evidence that both match location and opponent
# rank are associated with expected goal counts.
