
# Week 05 - Residuals and diagnostics
# Rough exploratory work: Sabrina
# Section 5: Sensitivity analysis

source("code/setup.R")

dir.create(
  "outputs/week05",
  recursive = TRUE,
  showWarnings = FALSE
)


# ----- 1. Fit the original models -----

# Group's agreed Week 2 linear regression model.

linear_model <- lm(
  minutes_played ~ training_load + position,
  data = player_data
)

# Group's Week 4 logistic regression model.

logistic_model <- glm(
  injured ~ age + training_load + prev_injuries,
  data = player_data,
  family = binomial(link = "logit")
)


# ----- 2. Identify potentially influential observations -----

# Following Summer's influence diagnostics, observations
# with Cook's distance above 4/n are flagged.
# This is a screening guideline rather than a formal
# rule for removing observations.

linear_cooks <- cooks.distance(linear_model)
logistic_cooks <- cooks.distance(logistic_model)

linear_cutoff <- 4 / nobs(linear_model)
logistic_cutoff <- 4 / nobs(logistic_model)

linear_flagged <- which(linear_cooks > linear_cutoff)
logistic_flagged <- which(logistic_cooks > logistic_cutoff)

cat("Linear model flagged observations:",
    length(linear_flagged), "\n")

cat("Logistic model flagged observations:",
    length(logistic_flagged), "\n")


# ----- 3. Create reduced datasets -----

# Match flagged observations to the original dataset
# using row names, accounting for any missing values.

linear_rows <- rownames(model.frame(linear_model))
logistic_rows <- rownames(model.frame(logistic_model))

linear_removed <- linear_rows[linear_flagged]
logistic_removed <- logistic_rows[logistic_flagged]

linear_reduced_data <- player_data[
  rownames(player_data) %in%
    setdiff(linear_rows, linear_removed),
  , drop = FALSE
]

logistic_reduced_data <- player_data[
  rownames(player_data) %in%
    setdiff(logistic_rows, logistic_removed),
  , drop = FALSE
]

# The original player_data remains unchanged.

cat("Players retained in linear model:",
    nrow(linear_reduced_data), "\n")

cat("Players retained in logistic model:",
    nrow(logistic_reduced_data), "\n")


# ----- 4. Refit both models -----

# Keep the same explanatory variables so that changes
# reflect the exclusion of influential observations
# rather than a change in model specification.

linear_refit <- lm(
  minutes_played ~ training_load + position,
  data = linear_reduced_data
)

logistic_refit <- glm(
  injured ~ age + training_load + prev_injuries,
  data = logistic_reduced_data,
  family = binomial(link = "logit")
)

summary(linear_model)
summary(linear_refit)

summary(logistic_model)
summary(logistic_refit)


# ----- 5. Compare regression coefficients -----

# Compare estimates, confidence intervals and p-values
# before and after excluding influential observations.
# Wald confidence intervals are used consistently.

compare_models <- function(original, refitted,
                           odds_ratio = FALSE) {
  
  original_coef <- coef(summary(original))
  refitted_coef <- coef(summary(refitted))
  
  terms <- rownames(original_coef)
  
  original_est <- original_coef[terms, 1]
  refitted_est <- refitted_coef[terms, 1]
  
  original_se <- original_coef[terms, 2]
  refitted_se <- refitted_coef[terms, 2]
  
  original_p <- original_coef[terms, 4]
  refitted_p <- refitted_coef[terms, 4]
  
  # Use the t distribution for linear regression
  # and normal approximation for logistic regression.
  
  if (inherits(original, "glm")) {
    
    original_critical <- qnorm(0.975)
    refitted_critical <- qnorm(0.975)
    
  } else {
    
    original_critical <- qt(
      0.975, df.residual(original)
    )
    
    refitted_critical <- qt(
      0.975, df.residual(refitted)
    )
  }
  
  original_lower <- original_est -
    original_critical * original_se
  
  original_upper <- original_est +
    original_critical * original_se
  
  refitted_lower <- refitted_est -
    refitted_critical * refitted_se
  
  refitted_upper <- refitted_est +
    refitted_critical * refitted_se
  
  # Check changes in direction and significance.
  
  direction_changed <-
    sign(original_est) != sign(refitted_est)
  
  significance_changed <-
    (original_p < 0.05) != (refitted_p < 0.05)
  
  # Convert logistic coefficients and intervals
  # into odds ratios for easier interpretation.
  
  if (odds_ratio) {
    
    original_est <- exp(original_est)
    refitted_est <- exp(refitted_est)
    
    original_lower <- exp(original_lower)
    original_upper <- exp(original_upper)
    
    refitted_lower <- exp(refitted_lower)
    refitted_upper <- exp(refitted_upper)
  }
  
  data.frame(
    term = terms,
    original_estimate = original_est,
    original_lower_95 = original_lower,
    original_upper_95 = original_upper,
    original_p_value = original_p,
    refitted_estimate = refitted_est,
    refitted_lower_95 = refitted_lower,
    refitted_upper_95 = refitted_upper,
    refitted_p_value = refitted_p,
    absolute_change = refitted_est - original_est,
    percentage_change = ifelse(
      abs(original_est) > 1e-8,
      100 * (refitted_est - original_est) /
        abs(original_est),
      NA_real_
    ),
    direction_changed = direction_changed,
    significance_changed = significance_changed,
    row.names = NULL
  )
}


# ----- 5.1 Linear regression comparison -----

# Coefficients represent differences in expected
# minutes played, holding other predictors fixed.

linear_comparison <- compare_models(
  linear_model,
  linear_refit
)

print(linear_comparison)

write.csv(
  linear_comparison,
  "outputs/week05/sabrina_linear_sensitivity.csv",
  row.names = FALSE
)


# ----- 5.2 Logistic regression comparison -----

# Exponentiated coefficients represent odds ratios
# for injury, holding other predictors fixed.

logistic_comparison <- compare_models(
  logistic_model,
  logistic_refit,
  odds_ratio = TRUE
)

print(logistic_comparison)

write.csv(
  logistic_comparison,
  "outputs/week05/sabrina_logistic_sensitivity.csv",
  row.names = FALSE
)


# ----- 6. Compare model summaries -----

# Fit statistics calculated on different datasets
# cannot be used as formal evidence that one model
# is better than another.

linear_fit_summary <- data.frame(
  model = c("Original", "Without flagged players"),
  observations = c(
    nobs(linear_model),
    nobs(linear_refit)
  ),
  r_squared = c(
    summary(linear_model)$r.squared,
    summary(linear_refit)$r.squared
  ),
  adjusted_r_squared = c(
    summary(linear_model)$adj.r.squared,
    summary(linear_refit)$adj.r.squared
  ),
  residual_standard_error = c(
    sigma(linear_model),
    sigma(linear_refit)
  )
)

print(linear_fit_summary)


# Compare the observed injury rate before and after
# excluding potentially influential observations.

logistic_fit_summary <- data.frame(
  model = c("Original", "Without flagged players"),
  observations = c(
    nobs(logistic_model),
    nobs(logistic_refit)
  ),
  observed_injury_rate = c(
    mean(logistic_model$y),
    mean(logistic_refit$y)
  ),
  residual_deviance = c(
    deviance(logistic_model),
    deviance(logistic_refit)
  ),
  residual_df = c(
    df.residual(logistic_model),
    df.residual(logistic_refit)
  )
)

print(logistic_fit_summary)


# ----- 7. Plot coefficient comparisons -----

# Compare original and refitted estimates using
# points and 95% confidence intervals.
# Exclude intercepts to focus on predictor effects.

plot_sensitivity <- function(results, title,
                             x_label, reference) {
  
  results <- results[
    results$term != "(Intercept)",
  ]
  
  labels <- results$term
  
  labels[labels == "training_load"] <- "Training load"
  labels[labels == "prev_injuries"] <- "Previous injuries"
  labels[labels == "age"] <- "Age"
  
  labels <- sub("^position", "Position: ", labels)
  
  y <- rev(seq_len(nrow(results)))
  
  x_limits <- range(
    results$original_lower_95,
    results$original_upper_95,
    results$refitted_lower_95,
    results$refitted_upper_95,
    reference
  )
  
  plot(
    results$original_estimate,
    y + 0.12,
    xlim = x_limits,
    ylim = c(0.5, nrow(results) + 0.5),
    yaxt = "n",
    pch = 16,
    col = "steelblue",
    main = title,
    xlab = x_label,
    ylab = "",
    cex.main = 1.1,
    cex.lab = 0.9,
    cex.axis = 0.9
  )
  
  axis(
    2,
    at = y,
    labels = labels,
    las = 1,
    cex.axis = 0.85
  )
  
  abline(
    v = reference,
    col = "grey50",
    lty = 2
  )
  
  # Original model confidence intervals.
  
  segments(
    results$original_lower_95,
    y + 0.12,
    results$original_upper_95,
    y + 0.12,
    col = "steelblue",
    lwd = 2
  )
  
  # Refitted model estimates and confidence intervals.
  
  points(
    results$refitted_estimate,
    y - 0.12,
    pch = 17,
    col = "firebrick"
  )
  
  segments(
    results$refitted_lower_95,
    y - 0.12,
    results$refitted_upper_95,
    y - 0.12,
    col = "firebrick",
    lwd = 2
  )
}


# ----- 8. Save combined sensitivity plot -----

# Use a separate shared legend to avoid covering
# any coefficient estimates or confidence intervals.

draw_sensitivity_plots <- function() {
  
  old_par <- par(no.readonly = TRUE)
  
  on.exit({
    layout(1)
    par(old_par)
  })
  
  layout(
    matrix(c(1, 2, 3, 3),
           nrow = 2, byrow = TRUE),
    heights = c(5, 0.7)
  )
  
  par(mar = c(5, 8, 4, 2))
  
  plot_sensitivity(
    linear_comparison,
    "Linear model sensitivity",
    "Estimated effect on minutes played",
    reference = 0
  )
  
  plot_sensitivity(
    logistic_comparison,
    "Logistic model sensitivity",
    "Odds ratio for injury",
    reference = 1
  )
  
  par(mar = c(0, 0, 0, 0))
  
  plot.new()
  
  legend(
    "center",
    legend = c("Original model", "Refitted model"),
    col = c("steelblue", "firebrick"),
    pch = c(16, 17),
    lwd = 2,
    horiz = TRUE,
    bty = "n",
    cex = 1
  )
}

png(
  "outputs/week05/sabrina_sensitivity_comparison.png",
  width = 2000,
  height = 900,
  res = 120
)

draw_sensitivity_plots()

dev.off()


# ----- 9. Assess changes in conclusions -----

# Exclude intercepts when assessing changes in
# substantive predictor effects.

linear_effects <- linear_comparison[
  linear_comparison$term != "(Intercept)",
]

logistic_effects <- logistic_comparison[
  logistic_comparison$term != "(Intercept)",
]

cat("\nLinear model direction changes:\n")

print(
  linear_effects$term[
    linear_effects$direction_changed
  ]
)

cat("\nLinear model significance changes:\n")

print(
  linear_effects$term[
    linear_effects$significance_changed
  ]
)

cat("\nLogistic model direction changes:\n")

print(
  logistic_effects$term[
    logistic_effects$direction_changed
  ]
)

cat("\nLogistic model significance changes:\n")

print(
  logistic_effects$term[
    logistic_effects$significance_changed
  ]
)


# ----- 10. Interpretation of sensitivity analysis -----

# Linear regression:
#
# Removing the 28 flagged observations reduces the
# sample size from 620 to 592 players.
#
# R-squared increases from 0.2801 to 0.3272, while
# the residual standard error decreases from
# 604.42 to 546.70 minutes.
#
# Training load retains its positive association
# with minutes played, and all position coefficients
# remain negative relative to goalkeepers.
#
# The coefficient estimates change relatively little,
# suggesting that the linear model is reasonably
# robust to the exclusion of influential observations.


# Logistic regression:
#
# Removing the 51 flagged observations reduces the
# sample size from 620 to 569 players.
#
# The observed injury rate decreases from 18.55%
# to 11.78%, as 48 of the excluded players were
# injured.
#
# Residual deviance decreases from 539.27 to 288.76.
#
# Age, training load and previous injuries retain
# positive associations with injury risk. However,
# their estimated odds ratios increase noticeably.
#
# This suggests that the direction of the effects
# is robust, but their magnitude is sensitive to
# the exclusion of influential observations.
#
# Removing unexpected injury outcomes may exaggerate
# the estimated relationships and produce a less
# representative sample.


# Overall conclusion:
#
# The linear model appears more robust than the
# logistic model to the exclusion of influential
# observations.
#
# Improvements in fit statistics should be interpreted
# cautiously because the models are fitted to
# different datasets.
#
# Influential observations may represent genuine
# variation rather than errors in the data.
#
# Confidence intervals from the reduced datasets
# are descriptive because observations were selected
# for exclusion using the original fitted models.
#
# The original models should therefore remain the
# primary analyses, with the refitted models used
# to demonstrate sensitivity.


# ----- 11. Display final results -----

cat("\n----- WEEK 5 SENSITIVITY ANALYSIS -----\n")

cat("\nLinear model observations removed:",
    length(linear_flagged), "\n")

cat("Logistic model observations removed:",
    length(logistic_flagged), "\n")

display_columns <- c(
  "term",
  "original_estimate",
  "refitted_estimate",
  "original_p_value",
  "refitted_p_value",
  "percentage_change",
  "direction_changed",
  "significance_changed"
)

cat("\nLinear regression coefficient comparison:\n")

print(
  linear_comparison[, display_columns],
  row.names = FALSE,
  digits = 4
)

cat("\nLogistic regression odds ratio comparison:\n")

print(
  logistic_comparison[, display_columns],
  row.names = FALSE,
  digits = 4
)

cat("\nLinear model fit summary:\n")

print(linear_fit_summary, row.names = FALSE)

cat("\nLogistic model fit summary:\n")

print(logistic_fit_summary, row.names = FALSE)

cat("\nAll Week 5 sensitivity outputs have been saved.\n")
# ----- 12. Final conclusions -----

# The linear regression model is relatively robust
# to the exclusion of influential observations.
# Training load retains a positive association with
# minutes played, while all position effects remain
# negative relative to goalkeepers.
# The confidence intervals indicate that all predictor
# coefficients remain statistically significant.

# In the logistic regression model, all three
# predictors remain positive and statistically
# significant at the 5% level.

# However, the estimated odds ratios increase:
# Age: 1.111 to 1.268 (14.09% increase).
# Training load: 1.377 to 2.494 (81.08% increase).
# Previous injuries: 1.667 to 2.754 (65.15% increase).

# Training load shows the largest relative change
# in its estimated odds ratio.

# Therefore, the qualitative conclusions remain
# unchanged, but the estimated magnitude of the
# logistic regression effects is sensitive to the
# exclusion of influential observations.

# Removing 48 injured players disproportionately
# reduces the number of injury cases and may
# exaggerate the estimated associations.

# As these observations represent genuine player
# outcomes rather than confirmed data errors,
# the original models should be retained.

# Overall, the linear model demonstrates greater
# robustness than the logistic model.