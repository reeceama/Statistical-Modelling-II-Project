# Week 10 - Specialised models
# Rough exploratory work: Sabrina
# Section 4: Transformation of a continuous response

source("code/setup.R")

dir.create(
  "outputs/week10",
  recursive = TRUE,
  showWarnings = FALSE
)


# ----- 1. Prepare the data -----

week10_data <- player_data[, c(
  "minutes_played",
  "training_load",
  "position"
)]

week10_data <- na.omit(week10_data)

week10_data$position <- relevel(
  factor(week10_data$position),
  ref = "GK"
)

# Scale minutes before squaring to keep
# the transformed values manageable.

week10_data$minutes_squared <-
  (week10_data$minutes_played / 1000)^2


# ----- 2. Examine the response distribution -----

summary(week10_data$minutes_played)

# Calculate sample skewness using central moments.

skewness <- function(x) {
  centred <- x - mean(x)
  mean(centred^3) / mean(centred^2)^(3/2)
}

distribution_summary <- data.frame(
  observations = nrow(week10_data),
  mean_minutes = mean(week10_data$minutes_played),
  sd_minutes = sd(week10_data$minutes_played),
  minimum = min(week10_data$minutes_played),
  maximum = max(week10_data$minutes_played),
  non_positive = sum(week10_data$minutes_played <= 0),
  at_maximum = sum(week10_data$minutes_played == 3960),
  original_skewness = skewness(
    week10_data$minutes_played
  ),
  transformed_skewness = skewness(
    week10_data$minutes_squared
  )
)

print(distribution_summary)

# The original histogram suggests left skewness.
# A squared transformation is investigated to see
# whether it improves the distribution and model
# assumptions.
#
# Gamma regression is not selected because the
# response appears left-skewed and has an upper
# limit of 3960 minutes.


# ----- 3. Compare response distributions -----

plot_distributions <- function() {
  
  par(mfrow = c(1, 2),
      mar = c(5, 4, 4, 1))
  
  hist(
    week10_data$minutes_played,
    breaks = 25,
    col = "steelblue",
    border = "white",
    main = "Original response",
    xlab = "Minutes played"
  )
  
  hist(
    week10_data$minutes_squared,
    breaks = 25,
    col = "indianred",
    border = "white",
    main = "Squared response",
    xlab = "Squared minutes (scaled)"
  )
  
  par(mfrow = c(1, 1))
}

png(
  "outputs/week10/sabrina_response_distributions.png",
  width = 1600,
  height = 750,
  res = 130
)

plot_distributions()

dev.off()


# ----- 4. Fit the original Week 2 model -----

original_model <- lm(
  minutes_played ~ training_load + position,
  data = week10_data
)

summary(original_model)


# ----- 5. Fit the transformed model -----

transformed_model <- lm(
  minutes_squared ~ training_load + position,
  data = week10_data
)

summary(transformed_model)

# Both models use the same explanatory variables.
# This allows the effect of transforming the
# response to be investigated separately.


# ----- 6. Compare coefficient conclusions -----

original_coef <- summary(original_model)$coefficients

transformed_coef <-
  summary(transformed_model)$coefficients

coefficient_comparison <- data.frame(
  term = rownames(original_coef),
  original_estimate = original_coef[, 1],
  transformed_estimate = transformed_coef[, 1],
  original_p_value = original_coef[, 4],
  transformed_p_value = transformed_coef[, 4],
  direction_changed =
    sign(original_coef[, 1]) !=
    sign(transformed_coef[, 1]),
  significance_changed =
    (original_coef[, 4] < 0.05) !=
    (transformed_coef[, 4] < 0.05)
)

print(
  coefficient_comparison,
  row.names = FALSE,
  digits = 4
)

# The coefficients are measured on different
# response scales, so their numerical sizes
# cannot be compared directly.
#
# Instead, compare their directions and
# statistical significance.


# ----- 7. Compare regression diagnostics -----

plot_diagnostics <- function() {
  
  par(mfrow = c(2, 2),
      mar = c(4.5, 4.5, 3, 1))
  
  # Original model: residuals against fitted values
  
  plot(
    fitted(original_model),
    rstandard(original_model),
    pch = 19,
    col = adjustcolor("steelblue", alpha.f = 0.5),
    main = "Original: residuals vs fitted",
    xlab = "Fitted minutes",
    ylab = "Standardised residuals"
  )
  
  abline(h = 0, lty = 2, col = "grey40")
  
  lines(
    lowess(
      fitted(original_model),
      rstandard(original_model)
    ),
    col = "red",
    lwd = 2
  )
  
  # Transformed model: residuals against fitted
  
  plot(
    fitted(transformed_model),
    rstandard(transformed_model),
    pch = 19,
    col = adjustcolor("indianred", alpha.f = 0.5),
    main = "Transformed: residuals vs fitted",
    xlab = "Fitted squared response",
    ylab = "Standardised residuals"
  )
  
  abline(h = 0, lty = 2, col = "grey40")
  
  lines(
    lowess(
      fitted(transformed_model),
      rstandard(transformed_model)
    ),
    col = "red",
    lwd = 2
  )
  
  # Original model: normal Q-Q plot
  
  qqnorm(
    rstandard(original_model),
    pch = 19,
    col = "steelblue",
    main = "Original: normal Q-Q plot"
  )
  
  qqline(
    rstandard(original_model),
    col = "red",
    lwd = 2
  )
  
  # Transformed model: normal Q-Q plot
  
  qqnorm(
    rstandard(transformed_model),
    pch = 19,
    col = "indianred",
    main = "Transformed: normal Q-Q plot"
  )
  
  qqline(
    rstandard(transformed_model),
    col = "red",
    lwd = 2
  )
  
  par(mfrow = c(1, 1))
}

png(
  "outputs/week10/sabrina_model_diagnostics.png",
  width = 1600,
  height = 1300,
  res = 140
)

plot_diagnostics()

dev.off()


# ----- 8. Numerical residual diagnostics -----

original_residuals <- rstandard(original_model)

transformed_residuals <-
  rstandard(transformed_model)

residual_summary <- data.frame(
  model = c("Original", "Squared response"),
  
  residual_skewness = c(
    skewness(original_residuals),
    skewness(transformed_residuals)
  ),
  
  residuals_above_2 = c(
    sum(abs(original_residuals) > 2),
    sum(abs(transformed_residuals) > 2)
  ),
  
  residuals_above_3 = c(
    sum(abs(original_residuals) > 3),
    sum(abs(transformed_residuals) > 3)
  ),
  
  shapiro_p_value = c(
    shapiro.test(original_residuals)$p.value,
    shapiro.test(transformed_residuals)$p.value
  )
)

print(residual_summary, digits = 4)

# The Shapiro-Wilk test is used as a supporting
# diagnostic alongside the Q-Q plots.
# With a relatively large sample, small departures
# from normality may be statistically significant.


# ----- 9. Compare residual spread by position -----

residual_spread <- data.frame(
  position = levels(week10_data$position),
  
  original_sd = as.numeric(
    tapply(
      original_residuals,
      week10_data$position,
      sd
    )
  ),
  
  transformed_sd = as.numeric(
    tapply(
      transformed_residuals,
      week10_data$position,
      sd
    )
  )
)

print(residual_spread, digits = 4)

# Similar standardised residual spreads across
# positions would support the constant variance
# assumption.


# ----- 10. Cross-validation -----

# Compare predictive accuracy on the original
# minutes scale using the same 10 folds.
#
# R-squared and ordinary AIC values are not
# directly comparable across different
# response transformations.

set.seed(123)

n <- nrow(week10_data)

folds <- sample(
  rep(1:10, length.out = n)
)

original_predictions <- rep(NA_real_, n)

transformed_predictions <- rep(NA_real_, n)

for (k in 1:10) {
  
  training_data <- week10_data[folds != k, ]
  
  testing_data <- week10_data[folds == k, ]
  
  cv_original <- lm(
    minutes_played ~ training_load + position,
    data = training_data
  )
  
  cv_transformed <- lm(
    minutes_squared ~ training_load + position,
    data = training_data
  )
  
  original_predictions[folds == k] <-
    predict(
      cv_original,
      newdata = testing_data
    )
  
  squared_predictions <- predict(
    cv_transformed,
    newdata = testing_data
  )
  
  # Approximate bias correction using the
  # transformed model's training residuals.
  # Back-transform each adjusted prediction
  # and average on the original minutes scale.
  
  training_residuals <- residuals(cv_transformed)
  
  transformed_predictions[folds == k] <-
    vapply(
      squared_predictions,
      function(mu) {
        mean(
          1000 * sqrt(
            pmax(mu + training_residuals, 0)
          )
        )
      },
      numeric(1)
    )
}


# ----- 11. Compare predictive performance -----

actual <- week10_data$minutes_played

rmse <- function(actual, predicted) {
  sqrt(mean((actual - predicted)^2))
}

mae <- function(actual, predicted) {
  mean(abs(actual - predicted))
}

prediction_comparison <- data.frame(
  model = c("Original", "Squared response"),
  
  cv_rmse = c(
    rmse(actual, original_predictions),
    rmse(actual, transformed_predictions)
  ),
  
  cv_mae = c(
    mae(actual, original_predictions),
    mae(actual, transformed_predictions)
  ),
  
  mean_prediction_error = c(
    mean(original_predictions - actual),
    mean(transformed_predictions - actual)
  ),
  
  predictions_outside_range = c(
    sum(
      original_predictions < 0 |
        original_predictions > 3960
    ),
    sum(
      transformed_predictions < 0 |
        transformed_predictions > 3960
    )
  )
)

print(prediction_comparison, digits = 4)

# Lower RMSE and MAE indicate better predictive
# accuracy on the original minutes scale.
#
# The back-transformation uses an approximate
# residual-based correction and assumes the
# residual distribution is reasonably stable.


# ----- 12. Save model comparison -----

model_comparison <- data.frame(
  model = prediction_comparison$model,
  
  observations = n,
  
  response_skewness = c(
    skewness(week10_data$minutes_played),
    skewness(week10_data$minutes_squared)
  ),
  
  residual_skewness =
    residual_summary$residual_skewness,
  
  shapiro_p_value =
    residual_summary$shapiro_p_value,
  
  residuals_above_2 =
    residual_summary$residuals_above_2,
  
  residuals_above_3 =
    residual_summary$residuals_above_3,
  
  cv_rmse = prediction_comparison$cv_rmse,
  
  cv_mae = prediction_comparison$cv_mae,
  
  mean_prediction_error =
    prediction_comparison$mean_prediction_error,
  
  predictions_outside_range =
    prediction_comparison$predictions_outside_range
)

write.csv(
  model_comparison,
  "outputs/week10/sabrina_model_comparison.csv",
  row.names = FALSE
)


# ----- 13. Modelling considerations -----

# Normality is an assumption about the regression
# errors rather than the response itself.
#
# A more symmetric response distribution does not
# necessarily produce a better regression model.
#
# The transformation should therefore be assessed
# using residual diagnostics and predictive accuracy.
#
# Both models have limitations because minutes
# played is bounded between 0 and 3960.
#
# Neither model explicitly accounts for this
# upper limit.
#
# Cross-validation is performed at player level.
# Dependence between players from the same team
# is not explicitly accounted for.


# ----- 14. Display final results -----

cat("\n----- WEEK 10 MODEL COMPARISON -----\n")

cat("\nResponse distribution:\n")
print(distribution_summary, digits = 4)

cat("\nCoefficient comparison:\n")
print(
  coefficient_comparison,
  row.names = FALSE,
  digits = 4
)

cat("\nResidual diagnostics:\n")
print(residual_summary, digits = 4)

cat("\nResidual spread by position:\n")
print(residual_spread, digits = 4)

cat("\nCross-validation results:\n")
print(prediction_comparison, digits = 4)

cat("\nOverall model comparison:\n")
print(model_comparison, digits = 4)

plot_distributions()

plot_diagnostics()

cat("\nAll Week 10 outputs have been saved.\n")
# ----- 15. Final interpretation -----

# The original response had only slight negative
# skewness (-0.109), suggesting that a transformation
# may not have been necessary.

# Squaring the response increased its skewness
# to 0.533 and introduced positive skewness
# into the regression residuals.

# The original model had residual skewness of
# -0.067, compared with 0.455 for the transformed
# model.

# The Shapiro-Wilk test gave a p-value of 0.513
# for the original model, providing no evidence
# against residual normality.

# The transformed model had a p-value of
# approximately 0.0000014, suggesting a departure
# from normality. This is also supported by the
# Q-Q plots.

# The residuals versus fitted plots do not show
# a clear improvement in constant variance
# following the transformation.

# Cross-validation produced very similar results.
# RMSE was 607.7 minutes for the original model
# and 607.0 minutes for the transformed model.

# MAE was 495.0 and 495.5 minutes respectively,
# suggesting no meaningful improvement in
# predictive accuracy.

# Neither model produced cross-validated
# predictions outside the observed response limits.

# Overall, the squared transformation does not
# improve the model sufficiently to justify its use.

# The original Week 2 linear regression model
# is preferred because of its better residual
# normality, comparable predictive accuracy
# and more straightforward interpretation.

# Neither model explicitly accounts for the
# upper limit of 3960 minutes or dependence
# between players from the same team.