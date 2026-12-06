
# Week 02 - Exploration and normal linear regression
# Rough exploratory work: Sabrina
# Diagnostics for the final model of minutes played

source("code/setup.R")


# ----- 1. Final linear regression model -----

# Following Reece's model selection, training load and position
# are retained as explanatory variables for minutes played.

final_model <- lm(
  minutes_played ~ training_load + position,
  data = player_data
)

summary(final_model)

# Number of observations and estimated coefficients.
n <- nobs(final_model)
p <- final_model$rank


# ----- 2. Residuals vs fitted values -----

# This plot checks the linearity and constant variance assumptions.
# Residuals should be scattered around zero without a systematic
# pattern or substantial changes in their spread.

png("outputs/week02/sabrina_residuals_vs_fitted.png",
    width = 900, height = 600, res = 120)

plot(final_model, which = 1)

dev.off()


# ----- 3. Normal Q-Q plot -----

# This plot assesses whether the residuals approximately follow
# a normal distribution. Points close to the reference line
# support the normality assumption.

png("outputs/week02/sabrina_qq_plot.png",
    width = 900, height = 600, res = 120)

plot(final_model, which = 2)

dev.off()


# ----- 4. Leverage -----

# Leverage measures how unusual a player's explanatory variable
# values are compared with the other observations.
# Observations above 2p/n are flagged for further investigation.

leverage <- hatvalues(final_model)
leverage_cutoff <- 2 * p / n

high_leverage <- which(leverage > leverage_cutoff)

png("outputs/week02/sabrina_leverage.png",
    width = 900, height = 600, res = 120)

plot(
  leverage,
  type = "h",
  col = "steelblue",
  main = "Leverage of individual players",
  xlab = "Observation index",
  ylab = "Leverage"
)

abline(h = leverage_cutoff, col = "red", lty = 2)

legend(
  "topright",
  legend = "Threshold: 2p/n",
  col = "red",
  lty = 2,
  bty = "n"
)

dev.off()

length(high_leverage)


# ----- 5. Cook's distance -----

# Cook's distance measures how much an individual observation
# influences the fitted regression model.
# Observations above 4/n are flagged as potentially influential.
# This threshold is a guide rather than a strict removal rule.

cooks <- cooks.distance(final_model)
cooks_cutoff <- 4 / n

high_cooks <- which(cooks > cooks_cutoff)

png("outputs/week02/sabrina_cooks_distance.png",
    width = 900, height = 600, res = 120)

plot(
  cooks,
  type = "h",
  col = "steelblue",
  main = "Cook's distance for individual players",
  xlab = "Observation index",
  ylab = "Cook's distance"
)

abline(h = cooks_cutoff, col = "red", lty = 2)

legend(
  "topright",
  legend = "Threshold: 4/n",
  col = "red",
  lty = 2,
  bty = "n"
)

dev.off()

length(high_cooks)


# ----- 6. Identify potentially influential players -----

# Standardised residuals identify players whose observed minutes
# differ substantially from the model predictions.

std_residuals <- rstandard(final_model)

# Match observations in the fitted model to the original dataset,
# accounting for any observations omitted due to missing values.

used_rows <- match(
  rownames(model.frame(final_model)),
  rownames(player_data)
)

diagnostics <- data.frame(
  observation = used_rows,
  player_data[used_rows, , drop = FALSE],
  fitted_minutes = fitted(final_model),
  residual = residuals(final_model),
  standardised_residual = std_residuals,
  leverage = leverage,
  cooks_distance = cooks,
  high_leverage = leverage > leverage_cutoff,
  high_cooks_distance = cooks > cooks_cutoff,
  large_residual = abs(std_residuals) > 2
)

# Select players flagged by either leverage or Cook's distance.

influential_players <- diagnostics[
  diagnostics$high_leverage |
    diagnostics$high_cooks_distance,
]

# Rank flagged players by Cook's distance.

influential_players <- influential_players[
  order(influential_players$cooks_distance,
        decreasing = TRUE),
]

head(influential_players, 10)

# Save flagged players for further investigation in Week 5.

write.csv(
  influential_players,
  "outputs/week02/sabrina_influential_players.csv",
  row.names = FALSE
)


# ----- 7. Residual variation by position -----

# Compare the spread of residuals across playing positions.
# Differences in spread may indicate non-constant error variance.

png("outputs/week02/sabrina_residuals_by_position.png",
    width = 900, height = 600, res = 120)

boxplot(
  residual ~ position,
  data = diagnostics,
  col = "lightblue",
  main = "Residuals by player position",
  xlab = "Position",
  ylab = "Residual minutes"
)

abline(h = 0, col = "red", lty = 2)

dev.off()

# Calculate residual standard deviation for each position.

residual_sd <- aggregate(
  residual ~ position,
  data = diagnostics,
  FUN = sd
)

names(residual_sd)[2] <- "residual_sd"

print(residual_sd)


# ----- 8. Summary of diagnostic results -----

diagnostic_summary <- data.frame(
  Statistic = c(
    "Number of observations",
    "Number of estimated coefficients",
    "Leverage threshold",
    "Cooks distance threshold",
    "High leverage observations",
    "High Cooks distance observations",
    "Observations flagged by either measure",
    "Absolute standardised residual above 2",
    "Absolute standardised residual above 3",
    "Maximum leverage",
    "Maximum Cooks distance",
    paste("Residual SD:", residual_sd$position)
  ),
  Value = c(
    n,
    p,
    leverage_cutoff,
    cooks_cutoff,
    length(high_leverage),
    length(high_cooks),
    nrow(influential_players),
    sum(abs(std_residuals) > 2),
    sum(abs(std_residuals) > 3),
    max(leverage),
    max(cooks),
    residual_sd$residual_sd
  )
)

write.csv(
  diagnostic_summary,
  "outputs/week02/sabrina_diagnostic_summary.csv",
  row.names = FALSE
)


# ----- 9. Overall diagnostic conclusions -----

# The residuals vs fitted plot and residuals by position
# are used to assess linearity and constant variance.
# The Q-Q plot assesses the normality assumption.
#
# Leverage and Cook's distance identify observations that
# may require further investigation. High leverage alone
# does not necessarily mean that an observation is influential.
#
# Flagged players should not be removed automatically, as
# they may represent genuine differences between players.
# A sensitivity analysis in Week 5 can assess whether
# excluding influential observations changes the results.
#
# Independence cannot be established from these plots alone,
# particularly because players are grouped within teams.


# ----- 10. Display results -----

cat("\n----- WEEK 2 DIAGNOSTIC RESULTS -----\n")

print(diagnostic_summary)

cat("\nResidual standard deviation by position:\n")

print(residual_sd)

cat("\nFive most influential observations:\n")

print(
  head(
    diagnostics[
      order(diagnostics$cooks_distance, decreasing = TRUE),
      c("observation", "position", "training_load",
        "minutes_played", "fitted_minutes",
        "standardised_residual", "leverage",
        "cooks_distance")
    ],
    5
  )
)

cat("\nAll Week 2 diagnostic outputs have been saved.\n")

# ----- 11. Interpretation of diagnostic results -----

# Residuals vs fitted:
# The residuals are generally centred around zero and the
# smoothed line is approximately horizontal, suggesting that
# the linearity assumption is reasonable.
# The vertical bands occur because position and training load
# have a limited number of possible combinations.
# However, the residual spread varies across fitted values,
# suggesting that constant variance may not fully hold.

# Normal Q-Q plot:
# Most points closely follow the reference line, particularly
# in the centre of the distribution. There are some deviations
# in the tails, but normality appears approximately reasonable.
# Of the 620 observations, 25 have absolute standardised
# residuals above 2, and none have values above 3.
# This suggests there are no extremely large standardised residuals.

# Leverage:
# Using the threshold 2p/n = 0.01613, 62 players are identified
# as having relatively high leverage. These players have less
# common combinations of training load and position.
# The maximum leverage is approximately 0.02556.
# High leverage does not necessarily imply high influence.

# Cook's distance:
# Using the threshold 4/n = 0.00645, 28 players are flagged
# as potentially influential. The largest Cook's distance
# is 0.02772, belonging to observation 531.
# This goalkeeper played 1705 minutes compared with approximately
# 3419 predicted minutes, giving a large negative residual.
# Observations 43, 297, 466 and 40 also have relatively high
# Cook's distances.
# Although these exceed the screening threshold, all Cook's
# distances are well below 1.

# Residual variation by position:
# The residual standard deviations are approximately:
# GK: 522.2 minutes
# DEF: 577.3 minutes
# FWD: 618.2 minutes
# MID: 643.1 minutes
# Goalkeepers have the smallest residual spread, while
# midfielders have the largest. This is also reflected in
# the boxplots and suggests some unequal error variance
# across playing positions.

# Overall conclusion:
# The linearity and normality assumptions appear broadly
# reasonable, although there is some evidence of unequal
# error variance. A total of 83 players are flagged by
# either leverage or Cook's distance.
# These observations should not be removed automatically.
# A sensitivity analysis in Week 5 can investigate whether
# influential players materially affect the estimated
# relationships between training load, position and minutes.
# Independence remains an assumption requiring consideration
# because players are grouped within teams.
