# Week 10 — Specialised models
#
# 1. Negative binomial for goals scored, compared with the Poisson model from week 6.
# 2. Exposure: whether minutes played improves the injury model.
# 3. The injury model: other link functions, curved effects, interactions, and the age x training load interaction.
# 4. Minutes played: whether a transformed response improves the week 2 linear model.
# 5. Excess zeros in goals scored and goals conceded.
# The overall conclusion at the end summarises the findings.

source("code/setup.R")
library(dplyr)
library(tidyr)
library(ggplot2)

# Every output from this file is saved in outputs/week10/final, separate from the rough work outputs.
dir.create("outputs/week10/final", showWarnings = FALSE, recursive = TRUE)


# ---- Sufia: 1. negative binomial for goals, compared with Poisson ----

# ----- 1.1 Mean and variance -----

# Goals scored: mean 1.30, variance 1.99. Goals conceded: mean 0.826, variance 0.636.

c(mean = mean(match_data$goals_scored), variance = var(match_data$goals_scored))
c(mean = mean(match_data$goals_conceded), variance = var(match_data$goals_conceded))

# ----- 1.2 Poisson and negative binomial models for goals scored -----

pois_scored <- glm(goals_scored ~ home_away + opponent_rank, family = poisson, data = match_data)
summary(pois_scored)
# Week 6 found no overdispersion for goals scored: Pearson / df is 0.990 (deviance / df 1.16).
# The raw variance is above the mean, but home/away and opponent rank explain it.
sum(residuals(pois_scored, type = "pearson")^2) / df.residual(pois_scored)
deviance(pois_scored) / df.residual(pois_scored)

nb_scored <- MASS::glm.nb(goals_scored ~ home_away + opponent_rank, data = match_data)
summary(nb_scored)
# theta is 34.2 (SE 144). It's very large, so the negative binomial is almost a Poisson.
nb_scored$theta
nb_scored$SE.theta

# The AIC goes up by 2 (133.4 to 135.4), and the rate ratios (home 2.00, rank 1.06) and standard errors barely change.

compare <- data.frame(
  model = c("Poisson", "Negative binomial"),
  logLik = round(c(logLik(pois_scored), logLik(nb_scored)), 2),
  AIC = round(c(AIC(pois_scored), AIC(nb_scored)), 2),
  home_RR = round(exp(c(coef(pois_scored)[2], coef(nb_scored)[2])), 3),
  rank_RR = round(exp(c(coef(pois_scored)[3], coef(nb_scored)[3])), 3),
  home_SE = round(c(sqrt(diag(vcov(pois_scored)))[2], sqrt(diag(vcov(nb_scored)))[2]), 3),
  rank_SE = round(c(sqrt(diag(vcov(pois_scored)))[3], sqrt(diag(vcov(nb_scored)))[3]), 4)
)
compare
write.csv(compare, "outputs/week10/final/sufia_poisson_vs_negbin.csv", row.names = FALSE)

# ----- 1.3 Likelihood ratio test for overdispersion -----

# theta is tested on the edge of its range (Poisson is theta = infinity), so the p-value is halved.
# The statistic is 0.0622 (p = 0.401), so the negative binomial doesn't fit better.
lrt_stat <- as.numeric(2 * (logLik(nb_scored) - logLik(pois_scored)))
lrt_stat
0.5 * pchisq(lrt_stat, df = 1, lower.tail = FALSE)

# ----- 1.4 Observed and expected numbers of goals -----

# Both models match the observed counts about equally well (14 matches with no goals, against 15.0 and 15.2 expected).

max_goals <- 0:8
mu_p <- fitted(pois_scored)
mu_nb <- fitted(nb_scored)
obs_freq <- as.numeric(table(factor(match_data$goals_scored, levels = max_goals)))
pois_freq <- sapply(max_goals, function(k) sum(dpois(k, mu_p)))
nb_freq <- sapply(max_goals, function(k) sum(dnbinom(k, mu = mu_nb, size = nb_scored$theta)))
round(data.frame(goals = max_goals, observed = obs_freq, poisson = pois_freq, neg_bin = nb_freq), 2)

png("outputs/week10/final/sufia_goals_observed_vs_expected.png", width = 900, height = 600, res = 120)
barplot(rbind(obs_freq, pois_freq, nb_freq), beside = TRUE, names.arg = max_goals,
        col = c("grey30", "steelblue", "darkorange"),
        legend.text = c("Observed", "Poisson", "Negative binomial"),
        args.legend = list(x = "topright", bty = "n"),
        xlab = "Goals scored", ylab = "Number of matches",
        main = "Observed and expected goals per match")
dev.off()

# ----- 1.5 Goals conceded -----

# Goals conceded are underdispersed (Pearson / df 0.575), so the negative binomial, which allows for extra spread, doesn't apply.
pois_conceded <- glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = match_data)
sum(residuals(pois_conceded, type = "pearson")^2) / df.residual(pois_conceded)

# The Poisson model is kept for goals scored.


# ---- Summer: 2. exposure: minutes played in the injury model ----

# ----- 2.1 Preparing the data -----

# Is playing time associated with injury after allowing for the other predictors?
# Minutes played range from 105 to 3960 (median 2544), and 115 of the 620 players were injured.

summary(player_data$minutes_played)
table(player_data$injured)

# Minutes played in thousands, so the odds ratio is per 1000 minutes.
player_data$minutes_1000 <- player_data$minutes_played / 1000

# ----- 2.2 Baseline model and the model with minutes played -----

# The baseline is the week 4 final injury model.
injury_model <- glm(injured ~ age + training_load + prev_injuries, data = player_data, family = binomial(link = "logit"))
exposure_model <- update(injury_model, . ~ . + minutes_1000)
summary(exposure_model)

# ----- 2.3 Comparing the two models -----

# Adding minutes played raises the AIC (547.3 to 549.0) and doesn't improve the fit (likelihood ratio test p = 0.584).
AIC(injury_model, exposure_model)
anova(injury_model, exposure_model, test = "Chisq")

# The odds ratio per extra 1000 minutes is 1.09 (95% CI 0.799 to 1.49). The CI includes 1, so there's no evidence of an association
# once age, training load and previous injuries are allowed for. That doesn't prove there's none, and injury may also reduce minutes played,
# so the direction can't be established.

minutes_or <- exp(coef(exposure_model)["minutes_1000"])
minutes_ci <- exp(suppressMessages(confint(exposure_model))["minutes_1000", ])
minutes_or
minutes_ci

model_comparison <- data.frame(
  Model = c("Baseline", "With minutes played"),
  AIC = c(AIC(injury_model), AIC(exposure_model)),
  Residual_Deviance = c(deviance(injury_model), deviance(exposure_model)),
  Residual_Df = c(df.residual(injury_model), df.residual(exposure_model))
)
model_comparison
write.csv(model_comparison, "outputs/week10/final/summer_model_comparison.csv", row.names = FALSE)

minutes_results <- data.frame(
  Predictor = "Minutes played (per 1000)",
  Odds_Ratio = as.numeric(minutes_or),
  CI_Lower = minutes_ci[1],
  CI_Upper = minutes_ci[2],
  P_Value = summary(exposure_model)$coefficients["minutes_1000", "Pr(>|z|)"],
  row.names = NULL
)
minutes_results
write.csv(minutes_results, "outputs/week10/final/summer_minutes_effect.csv", row.names = FALSE)


# ---- Reece: 3. the injury model: links, curved effects and interactions ----

# ----- 3.1 Other link functions and curved effects -----

# Probit and complementary log-log are the usual alternatives to the logit link for a binary response.
probit_model <- update(injury_model, family = binomial(link = "probit"))
cloglog_model <- update(injury_model, family = binomial(link = "cloglog"))

# Checks whether age has a curved effect, and whether previous injuries works better as categories than as a number.
# Training load was already checked this way in week 4.
age_squared_model <- update(injury_model, . ~ . + I(age^2))
prev_categories_model <- update(injury_model, . ~ . - prev_injuries + factor(prev_injuries))

# None of these help. The AICs of the three links are within 3 of each other (logit 547.3, probit 549.0, cloglog 546.1),
# age squared has p = 0.400, and previous injuries as categories has p = 0.861.
AIC(injury_model, probit_model, cloglog_model)
anova(injury_model, age_squared_model, test = "Chisq")
anova(injury_model, prev_categories_model, test = "Chisq")

# ----- 3.2 Interactions -----

# Tests each pair of predictors, to see whether the effect of one depends on the other.
age_load_model <- update(injury_model, . ~ . + age:training_load)
age_prev_model <- update(injury_model, . ~ . + age:prev_injuries)
load_prev_model <- update(injury_model, . ~ . + training_load:prev_injuries)

# Age x training load is strongly significant (p = 0.000185) and lowers the AIC from 547.3 to 535.3.
# The other two aren't significant (p = 0.781 and p = 0.119). Even allowing for testing three interactions, p = 0.000185 is well below 0.05.
anova(injury_model, age_load_model, test = "Chisq")
anova(injury_model, age_prev_model, test = "Chisq")
anova(injury_model, load_prev_model, test = "Chisq")

# The AIC of every model tried.
alternatives <- list(
  week4_model = injury_model, probit = probit_model, cloglog = cloglog_model, age_squared = age_squared_model,
  prev_injuries_categories = prev_categories_model, age_x_load = age_load_model,
  age_x_prev_injuries = age_prev_model, load_x_prev_injuries = load_prev_model
)
alternative_aic <- data.frame(AIC = round(sapply(alternatives, AIC), 1))
alternative_aic
write.csv(alternative_aic, "outputs/week10/final/reece_injury_model_alternatives.csv")

# ----- 3.3 What the interaction means -----

# The odds ratio for each extra training load level at a given age, with a 95% profile CI.
# Centring age at that value makes the training load coefficient the log odds ratio at that age.
load_or_at_age <- function(a) {
  centred_model <- glm(injured ~ I(age - a) * training_load + prev_injuries, data = player_data, family = binomial)
  estimate <- coef(centred_model)["training_load"]
  ci <- suppressMessages(confint(centred_model, "training_load"))
  c(age = a, round(exp(c(odds_ratio = unname(estimate), lower_95 = unname(ci[1]), upper_95 = unname(ci[2]))), 2))
}
load_by_age <- t(sapply(c(20, 25, 30, 35), load_or_at_age))
# At 20, extra training load isn't linked to injury (OR 0.71, 0.47 to 1.07).
# At 25 it's borderline (OR 1.24, 0.99 to 1.56), at 30 each level multiplies the odds by 2.17 (1.56 to 3.08), and at 35 by 3.78 (2.10 to 7.03).
load_by_age
write.csv(load_by_age, "outputs/week10/final/reece_load_odds_ratio_by_age.csv", row.names = FALSE)

# Observed injury rates by age group and training load band agree: rates rise with load for players over 24
# (25-29: 9.4% to 29.8%, 30-36: 17.6% to 48.4%) but stay flat for younger players (12.0% to 14.0%).
age_group <- cut(player_data$age, c(0, 24, 29, 40), labels = c("17-24", "25-29", "30-36"))
load_band <- cut(player_data$training_load, c(0, 2, 3, 5), labels = c("Low", "Medium", "High"))
round(tapply(player_data$injured, list(age_group, load_band), mean), 3)

# Predicted injury risk against training load at four ages, for a player with one previous injury.
plot_ages <- c(20, 25, 30, 35)
new_players <- expand.grid(training_load = 1:5, age = plot_ages, prev_injuries = 1)
new_players$risk <- predict(age_load_model, new_players, type = "response")

png("outputs/week10/final/reece_risk_by_load_and_age.png", width = 800, height = 600, res = 120)
plot(NULL, xlim = c(1, 5), ylim = c(0, 1), main = "Predicted injury risk by training load and age",
     xlab = "Training load", ylab = "Predicted probability of injury")
for (i in seq_along(plot_ages)) {
  lines(risk ~ training_load, data = subset(new_players, age == plot_ages[i]), lty = i, type = "b", pch = i)
}
legend("topleft", legend = paste("Age", plot_ages), lty = 1:4, pch = 1:4, bty = "n")
dev.off()

# ----- 3.4 How well the interaction model fits -----

# Groups players by predicted risk (tenths by default) and compares the observed and predicted injury rates in each group.
# Returns the table and a chi-squared fit test on (number of groups - 2) df.
grouped_fit <- function(model, groups = 10) {
  predicted <- fitted(model)
  group <- cut(predicted, unique(quantile(predicted, seq(0, 1, length.out = groups + 1))), include.lowest = TRUE)
  n <- tapply(model$y, group, length)
  observed_injuries <- tapply(model$y, group, sum)
  expected_injuries <- tapply(predicted, group, sum)
  statistic <- sum((observed_injuries - expected_injuries)^2 / (expected_injuries * (1 - expected_injuries / n)))
  list(
    table = round(cbind(n, observed = observed_injuries / n, predicted = expected_injuries / n), 3),
    statistic = statistic,
    p_value = pchisq(statistic, nlevels(group) - 2, lower.tail = FALSE)
  )
}

# With 10 groups the interaction model fits poorly (X^2 = 23.6 on 8 df, p = 0.00264), mostly because the lowest risk group
# is underpredicted (14.3% injured vs 5.5% predicted).
grouped_fit(age_load_model)
# But that depends on how the groups are cut. With 5, 8 or 12 groups it fits fine (p = 0.708, 0.179, 0.321), as does week 4's model (p = 0.261, 0.0936, 0.465).
sapply(c(5, 8, 10, 12), function(g) c(groups = g, week4 = grouped_fit(injury_model, g)$p_value, interaction = grouped_fit(age_load_model, g)$p_value))


# ---- Sabrina: 4. transforming minutes played ----

# ----- 4.1 The response distribution -----

minutes_data <- player_data[, c("minutes_played", "training_load", "position")]
# Minutes are scaled to thousands before squaring, to keep the transformed values manageable.
minutes_data$minutes_squared <- (minutes_data$minutes_played / 1000)^2

# Sample skewness from the central moments.
skewness <- function(x) {
  centred <- x - mean(x)
  mean(centred^3) / mean(centred^2)^(3 / 2)
}
# Minutes played run from 105 to 3960, with 16 players at the 3960 cap and none at 0 or below.
# The skewness is only slightly negative (-0.109), so a transformation may not be needed. Squaring is tried to see whether it helps.
# A Gamma GLM isn't used, because the response is slightly left-skewed and has an upper limit of 3960 minutes.
distribution_summary <- data.frame(
  observations = nrow(minutes_data),
  mean_minutes = mean(minutes_data$minutes_played),
  sd_minutes = sd(minutes_data$minutes_played),
  minimum = min(minutes_data$minutes_played),
  maximum = max(minutes_data$minutes_played),
  non_positive = sum(minutes_data$minutes_played <= 0),
  at_maximum = sum(minutes_data$minutes_played == 3960),
  original_skewness = skewness(minutes_data$minutes_played),
  transformed_skewness = skewness(minutes_data$minutes_squared)
)
distribution_summary

png("outputs/week10/final/sabrina_response_distributions.png", width = 1600, height = 750, res = 130)
par(mfrow = c(1, 2), mar = c(5, 4, 4, 1))
hist(minutes_data$minutes_played, breaks = 25, col = "steelblue", border = "white",
     main = "Original response", xlab = "Minutes played")
hist(minutes_data$minutes_squared, breaks = 25, col = "indianred", border = "white",
     main = "Squared response", xlab = "Squared minutes (scaled)")
dev.off()

# ----- 4.2 The week 2 model and the transformed model -----

# Both models use the same explanatory variables, so any difference comes from transforming the response.
original_model <- lm(minutes_played ~ training_load + position, data = minutes_data)
transformed_model <- lm(minutes_squared ~ training_load + position, data = minutes_data)
summary(original_model)
summary(transformed_model)

# The coefficients are on different scales, so only their directions and significance are compared.
original_coef <- summary(original_model)$coefficients
transformed_coef <- summary(transformed_model)$coefficients
coefficient_comparison <- data.frame(
  term = rownames(original_coef),
  original_estimate = original_coef[, 1],
  transformed_estimate = transformed_coef[, 1],
  original_p_value = original_coef[, 4],
  transformed_p_value = transformed_coef[, 4],
  direction_changed = sign(original_coef[, 1]) != sign(transformed_coef[, 1]),
  significance_changed = (original_coef[, 4] < 0.05) != (transformed_coef[, 4] < 0.05),
  row.names = NULL
)
# No coefficient changes direction or significance.
coefficient_comparison

# ----- 4.3 Residual diagnostics -----

original_residuals <- rstandard(original_model)
transformed_residuals <- rstandard(transformed_model)

png("outputs/week10/final/sabrina_model_diagnostics.png", width = 1600, height = 1300, res = 140)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3, 1))
plot(fitted(original_model), original_residuals, pch = 19, col = adjustcolor("steelblue", alpha.f = 0.5),
     main = "Original: residuals vs fitted", xlab = "Fitted minutes", ylab = "Standardised residuals")
abline(h = 0, lty = 2, col = "grey40")
lines(lowess(fitted(original_model), original_residuals), col = "red", lwd = 2)
plot(fitted(transformed_model), transformed_residuals, pch = 19, col = adjustcolor("indianred", alpha.f = 0.5),
     main = "Transformed: residuals vs fitted", xlab = "Fitted squared response", ylab = "Standardised residuals")
abline(h = 0, lty = 2, col = "grey40")
lines(lowess(fitted(transformed_model), transformed_residuals), col = "red", lwd = 2)
qqnorm(original_residuals, pch = 19, col = "steelblue", main = "Original: normal Q-Q plot")
qqline(original_residuals, col = "red", lwd = 2)
qqnorm(transformed_residuals, pch = 19, col = "indianred", main = "Transformed: normal Q-Q plot")
qqline(transformed_residuals, col = "red", lwd = 2)
dev.off()

# The Shapiro-Wilk test supports the Q-Q plots. With 620 players, small departures from normality can be significant.
# Squaring makes the residuals worse: residual skewness goes from -0.0668 to 0.455, and the Shapiro-Wilk p-value from 0.513 to 1.42 x 10^-6.
# The residuals vs fitted plots show no clear improvement in constant variance.
residual_summary <- data.frame(
  model = c("Original", "Squared response"),
  residual_skewness = c(skewness(original_residuals), skewness(transformed_residuals)),
  residuals_above_2 = c(sum(abs(original_residuals) > 2), sum(abs(transformed_residuals) > 2)),
  residuals_above_3 = c(sum(abs(original_residuals) > 3), sum(abs(transformed_residuals) > 3)),
  shapiro_p_value = c(shapiro.test(original_residuals)$p.value, shapiro.test(transformed_residuals)$p.value)
)
residual_summary

# Similar residual spreads across positions support the constant variance assumption.
data.frame(
  position = levels(minutes_data$position),
  original_sd = as.numeric(tapply(original_residuals, minutes_data$position, sd)),
  transformed_sd = as.numeric(tapply(transformed_residuals, minutes_data$position, sd))
)

# ----- 4.4 Cross-validation -----

# Compares predictive accuracy on the original minutes scale using the same 10 folds,
# since R^2 and AIC can't be compared across different transformations of the response.
# Transformed predictions are back-transformed with an approximate correction from the training residuals.
set.seed(123)
n <- nrow(minutes_data)
folds <- sample(rep(1:10, length.out = n))
original_predictions <- rep(NA_real_, n)
transformed_predictions <- rep(NA_real_, n)
for (k in 1:10) {
  training_data <- minutes_data[folds != k, ]
  testing_data <- minutes_data[folds == k, ]
  cv_original <- lm(minutes_played ~ training_load + position, data = training_data)
  cv_transformed <- lm(minutes_squared ~ training_load + position, data = training_data)
  original_predictions[folds == k] <- predict(cv_original, newdata = testing_data)
  squared_predictions <- predict(cv_transformed, newdata = testing_data)
  training_residuals <- residuals(cv_transformed)
  transformed_predictions[folds == k] <- vapply(
    squared_predictions, function(mu) mean(1000 * sqrt(pmax(mu + training_residuals, 0))), numeric(1)
  )
}

actual <- minutes_data$minutes_played
rmse <- function(actual, predicted) sqrt(mean((actual - predicted)^2))
mae <- function(actual, predicted) mean(abs(actual - predicted))
prediction_comparison <- data.frame(
  model = c("Original", "Squared response"),
  cv_rmse = c(rmse(actual, original_predictions), rmse(actual, transformed_predictions)),
  cv_mae = c(mae(actual, original_predictions), mae(actual, transformed_predictions)),
  mean_prediction_error = c(mean(original_predictions - actual), mean(transformed_predictions - actual)),
  predictions_outside_range = c(sum(original_predictions < 0 | original_predictions > 3960),
                                sum(transformed_predictions < 0 | transformed_predictions > 3960))
)
# The two models predict equally well: RMSE 608 and 607 minutes, MAE 495 and 496. Neither predicts outside 0 to 3960.
prediction_comparison

# ----- 4.5 Model comparison -----

minutes_comparison <- data.frame(
  model = prediction_comparison$model,
  observations = n,
  response_skewness = c(skewness(minutes_data$minutes_played), skewness(minutes_data$minutes_squared)),
  residual_skewness = residual_summary$residual_skewness,
  shapiro_p_value = residual_summary$shapiro_p_value,
  residuals_above_2 = residual_summary$residuals_above_2,
  residuals_above_3 = residual_summary$residuals_above_3,
  cv_rmse = prediction_comparison$cv_rmse,
  cv_mae = prediction_comparison$cv_mae,
  mean_prediction_error = prediction_comparison$mean_prediction_error,
  predictions_outside_range = prediction_comparison$predictions_outside_range
)
# The squared response doesn't improve the model enough to justify it. The week 2 linear model is kept, as it has better residual normality,
# the same predictive accuracy and a simpler interpretation. Neither model allows for the 3960 minute cap or for players in the same team being alike.
minutes_comparison
write.csv(minutes_comparison, "outputs/week10/final/sabrina_model_comparison.csv", row.names = FALSE)


# ---- Saema: 5. excess zeros in the goals counts ----

# ----- 5.1 Observed and expected zeros -----

# Compares the number of matches with no goals with the number the Poisson model for each count expects.
# Uses the two Poisson models from section 1.
check_zeros <- function(model, response_name) {
  observed_zero_count <- sum(model$y == 0)
  expected_zero_count <- sum(dpois(0, lambda = fitted(model)))
  data.frame(
    outcome = response_name,
    observed_zeros = observed_zero_count,
    expected_zeros = expected_zero_count,
    observed_zero_proportion = observed_zero_count / length(model$y),
    expected_zero_proportion = expected_zero_count / length(model$y),
    AIC = AIC(model)
  )
}
zero_summary <- bind_rows(check_zeros(pois_scored, "goals_scored"), check_zeros(pois_conceded, "goals_conceded"))
# Goals scored: 14 matches with no goals against 15.0 expected. Goals conceded: 17 against 21.7 expected.
# Neither count has more zeros than the Poisson expects, so there's no sign of excess zeros.
# This is a diagnostic comparison, not a formal test, and there are only 46 matches.
zero_summary
write.csv(zero_summary, "outputs/week10/final/saema_poisson_excess_zeros_summary.csv", row.names = FALSE)

# ----- 5.2 Observed and expected goals conceded -----

# The same comparison for goals scored, with the negative binomial as well, is in section 1.4.
plot_count_comparison <- function(model, response_name) {
  count_values <- 0:max(model$y)
  plot_data <- data.frame(
    goals = count_values,
    Observed = vapply(count_values, function(k) sum(model$y == k), numeric(1)),
    `Poisson expected` = vapply(count_values, function(k) sum(dpois(k, lambda = fitted(model))), numeric(1)),
    check.names = FALSE
  ) %>%
    pivot_longer(cols = c("Observed", "Poisson expected"), names_to = "frequency_type", values_to = "frequency")
  ggplot(plot_data, aes(x = goals, y = frequency, fill = frequency_type)) +
    geom_col(position = "dodge") +
    labs(title = paste("Observed and Poisson-expected counts:", response_name), x = "Goals", y = "Frequency", fill = "Frequency")
}
plot_goals_conceded <- plot_count_comparison(pois_conceded, "goals_conceded")
ggsave("outputs/week10/final/saema_observed_vs_poisson_goals_conceded.png", plot_goals_conceded, width = 7, height = 5, dpi = 300)


# ---- Overall conclusion ----

# None of the standard models needs replacing. Goals scored aren't overdispersed (negative binomial theta 34.2, p = 0.401),
# goals conceded are underdispersed, and neither has excess zeros, so the Poisson models from week 6 are kept.
# Minutes played don't improve the injury model (OR 1.09 per 1000 minutes, 95% CI 0.799 to 1.49, p = 0.584).
# The logistic injury model is still the right approach, as other links and curved effects don't help,
# but it needs an age x training load interaction (p = 0.000185, AIC 547.3 to 535.3).
# Extra training load is linked to higher injury risk for older players (OR 2.17 per level at 30) but not for the youngest (0.71 at 20).
# Squaring minutes played makes the residuals less normal without improving predictions, so the week 2 linear model is kept.
