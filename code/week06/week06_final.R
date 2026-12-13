# Week 06 — Poisson regression
#
# 1. Poisson model for goals scored with home/away and opponent rank, and a plot of the fitted goals.
# 2. Model selection: the home/away × opponent rank interaction and each main term.
# 3. Rate ratios with 95% CIs, and predicted goals for example matches.
# 4. Goodness of fit and overdispersion: deviance / df, Pearson dispersion and a quasi-Poisson comparison.
# 5. The same model for goals conceded.
# The overall conclusion at the end summarises the findings.

source("code/setup.R")
library(dplyr)
library(ggplot2)

# Every output from this file is saved in outputs/week06/final, separate from the rough work outputs.
dir.create("outputs/week06/final", showWarnings = FALSE, recursive = TRUE)


# ---- Sabrina: 1. Poisson model for goals scored ----

# ----- 1.1 Goals scored -----

# Goals scored is a non-negative count, so Poisson regression is a natural starting point.
# Over the 46 matches the mean is 1.30 and the variance 1.99. The Poisson assumes they're equal given the predictors,
# so overdispersion is checked after fitting (section 4).
table(match_data$goals_scored)
c(mean = mean(match_data$goals_scored), variance = var(match_data$goals_scored))

# Ashford average 1.74 goals at home (variance 2.93, including the 8-0) and 0.870 away (variance 0.755).
match_data |>
  group_by(home_away) |>
  summarise(matches = n(), mean_goals = mean(goals_scored), variance_goals = var(goals_scored), .groups = "drop")


# ----- 1.2 Fitting the model -----

# log(mu) = beta0 + beta1 * Home + beta2 * Rank, where mu is the expected number of goals scored.
# Away is the reference level, so the home coefficient is the home advantage.
# Opponent rank is a number, where a larger rank means a weaker opponent. The log link keeps expected goals positive.
goals_model <- glm(goals_scored ~ home_away + opponent_rank, data = match_data, family = poisson(link = "log"))
summary(goals_model)

# Coefficients on the log scale. Both terms are significant: home 0.693 (p = 0.0114) and opponent rank 0.0543 (p = 0.00507).
# The intercept is an away match against a team ranked 0, outside the data, so it isn't interpreted.
# Section 3 converts these to rate ratios.
poisson_coef <- coef(summary(goals_model))
poisson_results <- data.frame(term = rownames(poisson_coef), coefficient = poisson_coef[, 1],
                              standard_error = poisson_coef[, 2], p_value = poisson_coef[, 4], row.names = NULL)
poisson_results
write.csv(poisson_results, "outputs/week06/final/sabrina_poisson_coefficients.csv", row.names = FALSE)

# The deviance falls from 64.8 (null) to 49.8 on 43 df, with AIC 133.
data.frame(null_deviance = goals_model$null.deviance, residual_deviance = deviance(goals_model),
           residual_df = df.residual(goals_model), AIC = AIC(goals_model))


# ----- 1.3 Fitted goals -----

# Expected goals across opponent ranks at home and away, with pointwise 95% CIs worked out on the log scale.
# The shaded bands are CIs for the expected number of goals, not prediction intervals for single matches.
prediction_data <- expand.grid(
  opponent_rank = seq(min(match_data$opponent_rank), max(match_data$opponent_rank), length.out = 100),
  home_away = levels(match_data$home_away)
)
poisson_predictions <- predict(goals_model, newdata = prediction_data, type = "link", se.fit = TRUE)
prediction_data$expected_goals <- exp(poisson_predictions$fit)
prediction_data$lower_95 <- exp(poisson_predictions$fit - 1.96 * poisson_predictions$se.fit)
prediction_data$upper_95 <- exp(poisson_predictions$fit + 1.96 * poisson_predictions$se.fit)

# Expected goals rise with opponent rank and are higher at home throughout. The CIs widen against the weakest teams.
poisson_plot <- ggplot(prediction_data, aes(x = opponent_rank, y = expected_goals, colour = home_away, fill = home_away)) +
  geom_ribbon(aes(ymin = lower_95, ymax = upper_95), alpha = 0.15, colour = NA) +
  geom_line(linewidth = 1) +
  geom_point(data = match_data, aes(x = opponent_rank, y = goals_scored, colour = home_away), inherit.aes = FALSE,
             size = 2.5, alpha = 0.7, position = position_jitter(width = 0.12, height = 0, seed = 123)) +
  scale_colour_manual(values = c("Away" = "steelblue", "Home" = "firebrick")) +
  scale_fill_manual(values = c("Away" = "steelblue", "Home" = "firebrick")) +
  scale_x_continuous(breaks = c(1, 5, 10, 15, 20, 24)) +
  labs(title = "Poisson regression of goals scored", subtitle = "Observed goals and fitted expected counts",
       x = "Opponent rank", y = "Goals scored per match", colour = "Match location", fill = "Match location") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom", plot.title = element_text(face = "bold"))
ggsave("outputs/week06/final/sabrina_poisson_fitted.png", poisson_plot, width = 9, height = 6, dpi = 300)

# The model assumes matches are independent, mean equals variance given the predictors,
# and a straight-line relationship between opponent rank and log expected goals.
# The 8-0 match from week 5 is kept, as there's no reason to treat it as an error.


# ---- Saema: 2. model selection ----

# ----- 2.1 The interaction -----

# Does the home advantage depend on the opponent's rank?
# Adding the interaction doesn't improve the fit (deviance falls by 0.361, p = 0.548), and AIC rises from 133 to 135,
# so the interaction is dropped.
poisson_full <- glm(goals_scored ~ home_away * opponent_rank, family = poisson(link = "log"), data = match_data)
summary(poisson_full)
interaction_test <- anova(goals_model, poisson_full, test = "Chisq")
interaction_test
write.csv(as.data.frame(interaction_test), "outputs/week06/final/saema_poisson_interaction_likelihood_ratio_test.csv")


# ----- 2.2 The main effects -----

# Removing either term makes the fit significantly worse: home/away p = 0.00914, opponent rank p = 0.00405. Both are kept.
main_effect_tests <- drop1(goals_model, test = "Chisq")
main_effect_tests
write.csv(as.data.frame(main_effect_tests), "outputs/week06/final/saema_poisson_additive_main_effect_tests.csv")

# Together the two terms improve on the null model (deviance falls by 15.1 on 2 df, p < 0.001).
poisson_null <- glm(goals_scored ~ 1, family = poisson(link = "log"), data = match_data)
null_additive_test <- anova(poisson_null, goals_model, test = "Chisq")
null_additive_test
write.csv(as.data.frame(null_additive_test), "outputs/week06/final/saema_poisson_null_vs_additive_test.csv")

# AIC: 144 (null), 133 (main effects), 135 (with interaction). The main effects model has the lowest AIC.
aic_all_models <- AIC(poisson_null, goals_model, poisson_full)
aic_all_models
write.csv(aic_all_models, "outputs/week06/final/saema_poisson_model_aic_comparison.csv")

# The final model for goals scored keeps home/away and opponent rank without the interaction,
# supported by the likelihood ratio tests and AIC together.


# ---- Sufia: 3. rate ratios with 95% CIs ----

# ----- 3.1 Rate ratios -----

# Exponentiating a coefficient gives a rate ratio, which multiplies the expected goals per match.
# The CIs are profile likelihood intervals, the same method as the goals conceded model in section 5.
# Holding opponent rank fixed, Ashford score about twice as many goals at home as away (RR 2.00, 95% CI 1.18 to 3.49).
# Each place lower the opponent sits multiplies expected goals by 1.06 (95% CI 1.02 to 1.10).
goals_ci <- confint(goals_model)
rate_ratios <- data.frame(
  rate_ratio = exp(coef(goals_model)),
  lower_95 = exp(goals_ci)[, 1],
  upper_95 = exp(goals_ci)[, 2],
  p_value = summary(goals_model)$coefficients[, 4]
)
round(rate_ratios, 3)
write.csv(round(rate_ratios, 3), "outputs/week06/final/sufia_goals_rate_ratios.csv")

# Wald CIs, based on the standard errors, give almost the same intervals (home 1.17 to 3.42).
exp(confint.default(goals_model))

# Per 5 places lower, expected goals rise by 31.2% (95% CI 8.90% to 59.5%).
round(exp(5 * c(coef(goals_model)["opponent_rank"], goals_ci["opponent_rank", ])), 3)


# ----- 3.2 Predicted goals for example matches -----

# Expected goals against the top (1), middle (12) and bottom (24) teams, home and away.
# They go from 0.430 away at the top team to 3.00 at home against the bottom team.
# With 46 matches, and the 8-0 home win against the bottom team, the CIs are wide.
new_matches <- expand.grid(home_away = c("Home", "Away"), opponent_rank = c(1, 12, 24))
pred <- predict(goals_model, newdata = new_matches, type = "link", se.fit = TRUE)
new_matches$expected_goals <- round(exp(pred$fit), 2)
new_matches$lower_95 <- round(exp(pred$fit - 1.96 * pred$se.fit), 2)
new_matches$upper_95 <- round(exp(pred$fit + 1.96 * pred$se.fit), 2)
new_matches
write.csv(new_matches, "outputs/week06/final/sufia_goals_predictions.csv", row.names = FALSE)


# ---- Summer: 4. goodness of fit and overdispersion ----

# ----- 4.1 Deviance and Pearson dispersion -----

# The residual deviance is 49.8 on 43 df (deviance / df 1.16, p = 0.221), so there's no evidence of poor fit.
residual_deviance <- deviance(goals_model)
residual_df <- df.residual(goals_model)
deviance_ratio <- residual_deviance / residual_df
pchisq(residual_deviance, residual_df, lower.tail = FALSE)

# The Pearson dispersion is 0.990, very close to 1, so there's no sign of overdispersion.
# The raw variance (1.99) was above the mean (1.30), but home/away and opponent rank explain that extra spread.
pearson_ratio <- sum(residuals(goals_model, type = "pearson")^2) / residual_df

dispersion_results <- data.frame(
  diagnostic = c("Residual deviance", "Residual degrees of freedom", "Deviance divided by df", "Pearson dispersion"),
  value = c(residual_deviance, residual_df, deviance_ratio, pearson_ratio)
)
dispersion_results
write.csv(dispersion_results, "outputs/week06/final/summer_dispersion_results.csv", row.names = FALSE)


# ----- 4.2 Quasi-Poisson comparison -----

# A quasi-Poisson model estimates the dispersion instead of fixing it at 1. It gives 0.990,
# with the same estimates and almost the same standard errors, so the standard Poisson model is kept.
quasi_model <- update(goals_model, family = quasipoisson(link = "log"))
summary(quasi_model)

model_comparison <- data.frame(
  predictor = names(coef(goals_model)),
  poisson_estimate = as.numeric(coef(goals_model)),
  poisson_se = sqrt(diag(vcov(goals_model))),
  quasi_estimate = as.numeric(coef(quasi_model)),
  quasi_se = sqrt(diag(vcov(quasi_model)))
)
model_comparison
write.csv(model_comparison, "outputs/week06/final/summer_poisson_comparison.csv", row.names = FALSE)

# These checks don't show every assumption holds. Week 10 compares a negative binomial model and checks for excess zeros.


# ---- Reece: 5. goals conceded ----

# ----- 5.1 Exploring goals conceded -----

# The number of matches with each number of goals conceded by Ashford (0: 17, 1: 22, 2: 5, 3: 2).
table(match_data$goals_conceded)

# The mean and variance of goals conceded per game (0.826, 0.636).
# The variance is below the mean, so the counts are less spread out than a Poisson model expects.
c(mean = mean(match_data$goals_conceded), variance = var(match_data$goals_conceded))

# Average goals conceded away (1.09) and at home (0.565), so Ashford concede about half as many at home.
tapply(match_data$goals_conceded, match_data$home_away, mean)


# ----- 5.2 Fitting the model -----

# The same Poisson model as for goals scored, with home/away and opponent rank.
conceded_model <- glm(goals_conceded ~ home_away + opponent_rank, data = match_data, family = poisson)
summary(conceded_model)


# ----- 5.3 Checking the terms -----

# Adding the interaction doesn't improve the fit (p = 0.715), so home advantage is the same whatever the opponent's rank.
conceded_int <- update(conceded_model, . ~ . + home_away:opponent_rank)
anova(conceded_model, conceded_int, test = "Chisq")

# Removing either term makes the fit significantly worse (home/away p = 0.0496, opponent rank p = 0.0266), so both are kept.
drop1(conceded_model, test = "Chisq")


# ----- 5.4 Rate ratios with 95% confidence intervals -----

# At home, Ashford concede about half as many goals as away (RR 0.520, 95% CI 0.258 to 0.999).
# Each place lower the opponent ranks reduces goals conceded by 5.05% (RR 0.949, 95% CI 0.905 to 0.994).
conceded_ci <- confint(conceded_model)
conceded_rr <- data.frame(
  rate_ratio = exp(coef(conceded_model)),
  lower_95 = exp(conceded_ci)[, 1],
  upper_95 = exp(conceded_ci)[, 2]
)
round(conceded_rr, 3)
write.csv(round(conceded_rr, 3), "outputs/week06/final/reece_conceded_rate_ratios.csv")

# Per 5 places lower, goals conceded fall by 22.8% (RR 0.772, 95% CI 0.608 to 0.971).
round(exp(5 * c(coef(conceded_model)["opponent_rank"], conceded_ci["opponent_rank", ])), 3)


# ----- 5.5 Fit and dispersion -----

# The residual deviance is 32.8 on 43 df (p = 0.870), so there's no evidence of poor fit.
deviance(conceded_model)
df.residual(conceded_model)
pchisq(deviance(conceded_model), df.residual(conceded_model), lower.tail = FALSE)

# The Pearson dispersion is 0.575, well below 1, so goals conceded are underdispersed.
sum(residuals(conceded_model, type = "pearson")^2) / df.residual(conceded_model)

# A quasi-Poisson model allows for this, and gives smaller standard errors and the same estimates.
# Home/away becomes clearly significant (p = 0.0155), so the Poisson p-values and intervals are on the cautious side.
conceded_quasi <- update(conceded_model, family = quasipoisson)
summary(conceded_quasi)

# Quasi-Poisson multiplies the standard errors by the square root of the dispersion (0.758), so they shrink by about a quarter.
round(cbind(poisson_se = sqrt(diag(vcov(conceded_model))), quasi_se = sqrt(diag(vcov(conceded_quasi)))), 4)

# Ashford concede about half as many goals at home, and fewer against weaker opponents.
# This mirrors goals scored, where they score about twice as many at home and more against weaker opponents.
# Goals conceded are underdispersed, so the Poisson intervals are wider than they need to be.


# ---- Overall conclusion ----

# Goals scored are modelled with a Poisson GLM with home/away and opponent rank. The interaction isn't needed (p = 0.548),
# and both main effects are (p = 0.00914 and 0.00405), with the lowest AIC (133).
# Ashford score about twice as many goals at home (RR 2.00, 95% CI 1.18 to 3.49), and 5.59% more per place lower
# the opponent sits (RR 1.06, 1.02 to 1.10), from 0.430 expected goals away at the top team to 3.00 at home against the bottom team.
# The model fits adequately (deviance p = 0.221) with no overdispersion (Pearson dispersion 0.990), so quasi-Poisson isn't needed.
# Goals conceded mirror this: about half as many at home (RR 0.520, 0.258 to 0.999) and fewer against weaker teams (RR 0.949, 0.905 to 0.994).
# They're underdispersed (0.575), so their Poisson CIs are conservative.
# All results rest on 46 matches, and the 8-0 home win against the bottom team affects the goals scored estimates. Without it the home and rank effects
# become borderline (week 5, section 4.1).
