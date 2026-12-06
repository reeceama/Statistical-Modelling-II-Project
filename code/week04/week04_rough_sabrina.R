
# Week 04 - Binomial regression
# Rough exploratory work: Sabrina
# Section 4: Goodness of fit for the final injury model

source("code/setup.R")


# ----- 1. Fit the agreed final model -----

# The group's selected model retains age, training load
# and previous injuries, excluding position and BMI.
# Refit the same model so this script can run independently.

model_no_position_bmi <- glm(
  injured ~ age + training_load + prev_injuries,
  data = player_data,
  family = binomial(link = "logit")
)

summary(model_no_position_bmi)

gof_model <- model_no_position_bmi


# ----- 2. Residual deviance -----

# Residual deviance measures the difference in fit
# between the fitted model and the saturated model.
# A smaller deviance indicates a better fit to the
# observed data, for models fitted to the same observations.

null_dev <- gof_model$null.deviance
residual_dev <- deviance(gof_model)

null_df <- gof_model$df.null
residual_df <- df.residual(gof_model)

deviance_ratio <- residual_dev / residual_df

cat("Null deviance:", null_dev, "\n")
cat("Residual deviance:", residual_dev, "\n")
cat("Residual degrees of freedom:", residual_df, "\n")
cat("Residual deviance / df:", deviance_ratio, "\n")

# For grouped binomial data, residual deviance can
# sometimes be compared with a chi-squared distribution.
#
# However, each player here contributes an individual
# binary observation. The chi-squared approximation
# for absolute goodness of fit is therefore unreliable.
#
# A deviance-to-df ratio below 1 does not by itself
# establish that the model fits well.
# Grouped observed and fitted comparisons are used
# to assess calibration more directly.


# ----- 3. Comparison with the null model -----

# The difference between null and residual deviance
# tests whether the explanatory variables collectively
# improve the fit compared with an intercept-only model.

deviance_reduction <- null_dev - residual_dev
df_difference <- null_df - residual_df

lr_p_value <- pchisq(
  deviance_reduction,
  df = df_difference,
  lower.tail = FALSE
)

cat("Reduction in deviance:", deviance_reduction, "\n")
cat("Difference in degrees of freedom:", df_difference, "\n")
cat("Likelihood ratio test p-value:", lr_p_value, "\n")

# A small p-value indicates that the predictors improve
# the fit relative to the null model.
# This does not necessarily establish good absolute fit.


# ----- 4. Extract observed and fitted values -----

# Use the observations actually included in the model.
# The stored response is coded as 0 for no injury
# and 1 for injury.

observed <- gof_model$y
predicted <- fitted(gof_model)

gof_data <- data.frame(
  observed = observed,
  predicted = predicted
)

stopifnot(
  all(observed %in% c(0, 1)),
  length(observed) == length(predicted),
  all(predicted > 0 & predicted < 1)
)

n_players <- nrow(gof_data)

cat("Number of players:", n_players, "\n")
cat("Observed injuries:", sum(observed), "\n")
cat("Expected injuries:", sum(predicted), "\n")
cat("Mean observed injury rate:", mean(observed), "\n")
cat("Mean fitted injury probability:", mean(predicted), "\n")

# The total observed and expected injury counts should
# be approximately equal because the model includes
# an intercept. This alone does not establish good fit
# within different groups of players.


# ----- 5. Group players by fitted injury probability -----

# Individual binary outcomes are difficult to compare
# directly with fitted probabilities.
#
# Players are therefore grouped into approximately
# ten groups based on their predicted injury risk.
# Within each group, observed and expected injuries
# can be compared.
#
# Quantile-based groups give approximately equal
# sample sizes while keeping identical fitted
# probabilities together.

breaks <- unique(
  quantile(
    gof_data$predicted,
    probs = seq(0, 1, length.out = 11)
  )
)

gof_data$risk_group <- cut(
  gof_data$predicted,
  breaks = breaks,
  include.lowest = TRUE,
  labels = FALSE
)

risk_groups <- split(
  gof_data,
  gof_data$risk_group
)

grouped_gof <- do.call(
  rbind,
  lapply(names(risk_groups), function(group) {
    
    d <- risk_groups[[group]]
    
    n <- nrow(d)
    obs <- sum(d$observed)
    exp <- sum(d$predicted)
    
    # Under the fitted model, the variance of the
    # number of injuries is the sum of p*(1-p).
    
    expected_variance <- sum(
      d$predicted * (1 - d$predicted)
    )
    
    observed_rate <- mean(d$observed)
    fitted_rate <- mean(d$predicted)
    
    rate_se <- sqrt(expected_variance) / n
    
    data.frame(
      group = as.integer(group),
      players = n,
      observed_injuries = obs,
      expected_injuries = exp,
      observed_noninjuries = n - obs,
      expected_noninjuries = n - exp,
      observed_rate = observed_rate,
      fitted_rate = fitted_rate,
      rate_difference = observed_rate - fitted_rate,
      lower_expected = max(0, fitted_rate - 1.96 * rate_se),
      upper_expected = min(1, fitted_rate + 1.96 * rate_se),
      standardised_difference =
        (obs - exp) / sqrt(expected_variance)
    )
  })
)

rownames(grouped_gof) <- NULL

print(round(grouped_gof, 4))

# Positive differences indicate that the model
# underpredicts injury risk within a group.
# Negative differences indicate overprediction.


# ----- 6. Hosmer-Lemeshow goodness-of-fit test -----

# The Hosmer-Lemeshow test compares observed and
# expected injury and non-injury counts across
# groups of fitted probabilities.
#
# H0: The grouped observations are consistent
#     with the fitted model.
#
# H1: There is evidence of lack of fit.

hl_components <-
  (grouped_gof$observed_injuries -
     grouped_gof$expected_injuries)^2 /
  grouped_gof$expected_injuries +
  (grouped_gof$observed_noninjuries -
     grouped_gof$expected_noninjuries)^2 /
  grouped_gof$expected_noninjuries

hl_statistic <- sum(hl_components)
hl_df <- nrow(grouped_gof) - 2

hl_p_value <- pchisq(
  hl_statistic,
  df = hl_df,
  lower.tail = FALSE
)

cat("Hosmer-Lemeshow statistic:", hl_statistic, "\n")
cat("Degrees of freedom:", hl_df, "\n")
cat("Hosmer-Lemeshow p-value:", hl_p_value, "\n")

# Check whether expected counts are sufficiently large
# for the approximate chi-squared reference distribution.

small_expected <- sum(
  grouped_gof$expected_injuries < 5
) + sum(
  grouped_gof$expected_noninjuries < 5
)

cat("Expected counts below 5:", small_expected, "\n")

# A p-value below 0.05 provides evidence of lack of fit.
# A larger p-value indicates insufficient evidence
# of lack of fit, rather than proving the model is correct.
#
# The result depends on the choice of risk groups
# and the adequacy of the expected counts.


# ----- 7. Observed versus fitted probability plot -----

# A well-calibrated model should produce observed
# injury rates close to the mean fitted probabilities.
#
# Points close to the diagonal indicate agreement.
# Points above the diagonal indicate underprediction,
# while points below indicate overprediction.

plot_calibration <- function() {
  
  plot_limit <- min(
    1,
    max(
      grouped_gof$observed_rate,
      grouped_gof$upper_expected
    ) + 0.05
  )
  
  plot(
    grouped_gof$fitted_rate,
    grouped_gof$observed_rate,
    xlim = c(0, plot_limit),
    ylim = c(0, plot_limit),
    pch = 19,
    col = "steelblue",
    asp = 1,
    main = "Observed vs fitted injury probabilities",
    xlab = "Mean fitted injury probability",
    ylab = "Observed injury proportion"
  )
  
  abline(
    a = 0, b = 1,
    col = "red",
    lty = 2,
    lwd = 2
  )
  
  text(
    grouped_gof$fitted_rate,
    grouped_gof$observed_rate,
    labels = grouped_gof$group,
    pos = 3,
    cex = 0.8
  )
  
  legend(
    "topleft",
    legend = c("Risk groups", "Perfect calibration"),
    col = c("steelblue", "red"),
    pch = c(19, NA),
    lty = c(NA, 2),
    bty = "n",
    cex = 0.8
  )
}


# ----- 8. Grouped observed and expected injury counts -----

# Compare the actual number of injuries with the
# number predicted by the model in each risk group.

plot_grouped_counts <- function() {
  
  barplot(
    rbind(
      grouped_gof$observed_injuries,
      grouped_gof$expected_injuries
    ),
    beside = TRUE,
    names.arg = grouped_gof$group,
    col = c("steelblue", "grey70"),
    border = NA,
    ylim = c(
      0,
      max(
        grouped_gof$observed_injuries,
        grouped_gof$expected_injuries
      ) * 1.3
    ),
    main = "Observed and expected injuries",
    xlab = "Predicted risk group (low to high)",
    ylab = "Number of injured players",
    legend.text = c("Observed", "Expected"),
    args.legend = list(
      x = "topleft",
      bty = "n",
      cex = 0.8
    )
  )
}


# ----- 9. Save both plots in one image -----

png(
  "outputs/week04/sabrina_goodness_of_fit.png",
  width = 1500,
  height = 750,
  res = 120
)

par(mfrow = c(1, 2))

plot_calibration()
plot_grouped_counts()

dev.off()


# ----- 10. Save grouped goodness-of-fit results -----

write.csv(
  round(grouped_gof, 4),
  "outputs/week04/sabrina_observed_vs_expected.csv",
  row.names = FALSE
)


# ----- 11. Save overall goodness-of-fit statistics -----

gof_summary <- data.frame(
  statistic = c(
    "Number of players",
    "Null deviance",
    "Residual deviance",
    "Residual degrees of freedom",
    "Residual deviance / df",
    "Deviance reduction",
    "Likelihood ratio test df",
    "Likelihood ratio test p-value",
    "AIC",
    "Observed injuries",
    "Expected injuries",
    "Number of risk groups",
    "Hosmer-Lemeshow statistic",
    "Hosmer-Lemeshow df",
    "Hosmer-Lemeshow p-value",
    "Expected counts below 5",
    "Maximum absolute standardised group difference"
  ),
  value = c(
    n_players,
    null_dev,
    residual_dev,
    residual_df,
    deviance_ratio,
    deviance_reduction,
    df_difference,
    lr_p_value,
    AIC(gof_model),
    sum(observed),
    sum(predicted),
    nrow(grouped_gof),
    hl_statistic,
    hl_df,
    hl_p_value,
    small_expected,
    max(abs(grouped_gof$standardised_difference))
  )
)

write.csv(
  gof_summary,
  "outputs/week04/sabrina_goodness_of_fit_summary.csv",
  row.names = FALSE
)


# ----- 12. Methodological conclusions -----

# Residual deviance is useful for comparing nested
# logistic regression models, but its absolute
# chi-squared goodness-of-fit approximation is
# unreliable for individual binary observations.
#
# Grouped comparisons provide a more informative
# assessment of agreement between observed and
# fitted injury probabilities.
#
# The Hosmer-Lemeshow test supplements the graphical
# assessment but depends on how the groups are formed.
#
# These diagnostics assess calibration using the
# same data on which the model was fitted.
# They do not establish predictive performance
# on new players.
#
# Independence is also assumed, although players
# are grouped within teams. This will be considered
# further when fitting mixed models in Week 11.


# ----- 13. Display final results -----

cat("\n----- WEEK 4 GOODNESS OF FIT -----\n")

print(gof_summary, row.names = FALSE)

cat("\nGrouped observed and expected results:\n")

print(
  round(
    grouped_gof[, c(
      "group",
      "players",
      "observed_injuries",
      "expected_injuries",
      "observed_rate",
      "fitted_rate",
      "standardised_difference"
    )],
    4
  ),
  row.names = FALSE
)

cat("\nAll Week 4 goodness-of-fit outputs have been saved.\n")

# ----- 14. Interpretation of results -----

# Residual deviance:
# The residual deviance is 539.27 on 616 degrees
# of freedom, compared with a null deviance of 594.71.
# The likelihood ratio test gives p = 5.52e-12,
# showing that the predictors collectively improve
# the fit compared with the intercept-only model.
#
# The residual deviance-to-df ratio is 0.8754.
# However, because the response consists of individual
# binary observations, this ratio alone cannot establish
# whether the model provides an adequate fit.


# Grouped observed and expected injuries:
# There are 115 observed injuries and 115 expected
# injuries across the 620 players.
# Although the overall totals agree, this is expected
# for a logistic regression model with an intercept.
#
# Differences remain between observed and expected
# injury counts within individual risk groups.


# Calibration plot:
# Several groups lie reasonably close to the diagonal,
# suggesting some agreement between observed injury
# rates and fitted probabilities.
#
# However, the model underpredicts injury risk in
# the highest-risk group and overpredicts it in
# some intermediate-risk groups.
#
# The maximum absolute standardised group difference
# is 2.66, suggesting a noticeable discrepancy
# between observed and expected injuries in one group.


# Hosmer-Lemeshow test:
# The test statistic is 15.39 on 8 degrees of freedom,
# with p = 0.05196.
#
# At the 5% significance level, there is insufficient
# evidence to reject the null hypothesis of adequate fit.
# However, the p-value is very close to 0.05, suggesting
# that potential lack of fit should not be ignored.
#
# Two expected counts are below 5, so the chi-squared
# approximation should also be interpreted cautiously.


# Overall conclusion:
# The selected logistic regression model improves
# substantially on the intercept-only model and
# captures the general pattern of injury risk.
#
# However, the grouped comparisons reveal some
# discrepancies between observed and fitted values,
# particularly among the highest-risk players.
#
# The model is useful but its calibration is not perfect.
# Further residual and influence diagnostics in Week 5
# may help identify possible reasons for these discrepancies.
#
# These results assess fit within the original dataset
# and do not establish performance on new observations.
# Possible dependence between players within teams
# should also be considered in later analyses.
