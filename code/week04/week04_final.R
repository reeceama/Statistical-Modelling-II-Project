# Week 04 — Binomial regression for injury
#
# 1. Injury rates and the full logistic model with all five player variables.
# 2. Model selection with likelihood ratio tests and AIC.
# 3. Odds ratios with 95% CIs for the final model, and a check of training load as a number.
# 4. Goodness of fit: residual deviance, observed vs expected injuries in risk groups, and the Hosmer-Lemeshow test.
# 5. Predicted injury risk across training load and previous injuries.
# The overall conclusion at the end summarises the findings.

source("code/setup.R")
library(ggplot2)

# Every output from this file is saved in outputs/week04/final, separate from the rough work outputs.
dir.create("outputs/week04/final", showWarnings = FALSE, recursive = TRUE)


# ---- Sufia: 1. full logistic model for injured ----

# ----- 1.1 Injury rates -----

# 115 of the 620 players (18.5%) were injured. Injured is binary, so a binomial GLM with logit link suits it.
table(player_data$injured)
mean(player_data$injured)

# Proportion injured by training load, previous injuries, position and age group.
round(tapply(player_data$injured, player_data$training_load, mean), 3)
round(tapply(player_data$injured, player_data$prev_injuries, mean), 3)
round(tapply(player_data$injured, player_data$position, mean), 3)
round(tapply(player_data$injured, cut(player_data$age, c(16, 21, 25, 29, 36)), mean), 3)


# ----- 1.2 Full model -----

# All five player variables are included. Team is left out, as week 3 found no clear team effect.
# Training load is kept as a number, as in week 2.
full_logit <- glm(
  injured ~ age + training_load + prev_injuries + bmi + position,
  data = player_data,
  family = binomial(link = "logit")
)
summary(full_logit)

# Age (OR 1.11 per year), training load (OR 1.35 per level) and previous injuries (OR 1.66 each) raise injury risk.
# BMI and position have 95% CIs that include 1.
full_ci <- confint(full_logit)
full_or <- data.frame(
  odds_ratio = exp(coef(full_logit)),
  lower_95   = exp(full_ci)[, 1],
  upper_95   = exp(full_ci)[, 2]
)
round(full_or, 3)
write.csv(round(full_or, 3), "outputs/week04/final/sufia_full_model_odds_ratios.csv")

# The full model is much better than the null model: deviance falls from 595 to 536 (p < 0.001), with AIC 552.
null_logit <- glm(injured ~ 1, data = player_data, family = binomial)
anova(null_logit, full_logit, test = "Chisq")


# ---- Summer: 2. model selection ----

# Likelihood ratio tests for removing each variable from the full model.
# BMI (p = 0.582) and position (p = 0.452) can be removed, and age, training load and previous injuries can't.
drop1(full_logit, test = "Chisq")

# Removing position, then BMI.
model_no_position <- update(full_logit, . ~ . - position)
model_no_position_bmi <- update(model_no_position, . ~ . - bmi)

# AIC falls from 552 (full) to 549 (without position) to 547 (without position and BMI).
AIC(full_logit, model_no_position, model_no_position_bmi)

# Removing BMI and position together doesn't significantly worsen the fit (p = 0.551).
anova(model_no_position_bmi, full_logit, test = "Chisq")

# All three remaining variables are still significant, so the final model keeps age, training load and previous injuries.
# Model selection doesn't prove the removed variables have no effect, or that the kept ones cause injury.
drop1(model_no_position_bmi, test = "Chisq")
summary(model_no_position_bmi)

model_comparison <- data.frame(
  Model = c("Full model", "Without position", "Without position and BMI"),
  AIC = c(AIC(full_logit), AIC(model_no_position), AIC(model_no_position_bmi))
)
model_comparison
write.csv(model_comparison, "outputs/week04/final/summer_model_comparison.csv", row.names = FALSE)


# ---- Reece: 3. odds ratios for the injury model ----

# ----- 3.1 Odds ratios with 95% confidence intervals -----

# Converts the coefficients from log-odds to odds ratios, which are easier to interpret.
odds_ratios <- exp(coef(model_no_position_bmi))
# 95% confidence intervals on the log-odds scale, calculated once and used in both tables.
log_ci <- confint(model_no_position_bmi)
# The same intervals converted to odds ratios.
or_ci <- exp(log_ci)

# Table of each odds ratio with its 95% confidence interval.
# An odds ratio above 1 means higher odds of injury, below 1 means lower odds, and 1 means no effect.
# If the interval doesn't include 1, the effect is significant at the 5% level.
# Each odds ratio is the effect of one variable with the other two held fixed.
# The intercept isn't interpreted, as it describes a player aged 0 with no training load.
or_table <- data.frame(
  odds_ratio = odds_ratios,
  lower_95 = or_ci[, 1],
  upper_95 = or_ci[, 2]
)
round(or_table, 3)

# Saves the odds ratio table rounded to 3 decimal places.
write.csv(round(or_table, 3), "outputs/week04/final/reece_odds_ratios.csv")


# ----- 3.2 Rescaled odds ratios -----

# An odds ratio per year of age is small and hard to picture, so it's also given per 5 years.
# Training load is scored 1 to 5, so going from the lowest to the highest level is 4 steps.
# Multiplying a coefficient before exponentiating gives the effect of that larger change.
rescaled_table <- data.frame(
  odds_ratio = exp(c(5, 4) * coef(model_no_position_bmi)[c("age", "training_load")]),
  lower_95 = exp(c(5, 4) * log_ci[c("age", "training_load"), 1]),
  upper_95 = exp(c(5, 4) * log_ci[c("age", "training_load"), 2]),
  row.names = c("age (per 5 years)", "training_load (1 to 5)")
)
round(rescaled_table, 3)

# Saves the rescaled odds ratio table rounded to 3 decimal places.
write.csv(round(rescaled_table, 3), "outputs/week04/final/reece_odds_ratios_rescaled.csv")


# ----- 3.3 Training load check -----

# The model treats training load as a number, so every step up has the same effect.
# This refits it as categories, which lets each level have its own effect.
cat_load_model <- glm(
  injured ~ age + factor(training_load) + prev_injuries,
  data = player_data,
  family = binomial
)

# Categories don't fit significantly better (p = 0.242) and have a higher AIC (549 vs 547),
# so treating training load as a number is justified.
anova(model_no_position_bmi, cat_load_model, test = "Chisq")
AIC(model_no_position_bmi, cat_load_model)


# ---- Sabrina: 4. goodness of fit for the final model ----

# ----- 4.1 Residual deviance -----

# The residual deviance is 539 on 616 degrees of freedom (ratio 0.875).
# Each player is a single 0/1 observation, so the deviance can't be compared with a chi-squared distribution to test fit.
# Grouping players by predicted risk below checks the fit more directly.
deviance(model_no_position_bmi)
df.residual(model_no_position_bmi)
deviance(model_no_position_bmi) / df.residual(model_no_position_bmi)


# ----- 4.2 Observed and expected injuries in risk groups -----

# Players are split into 10 groups of about 62 by predicted injury risk.
# Each group's observed injuries are compared with the number the model expects.
predicted <- fitted(model_no_position_bmi)
observed <- model_no_position_bmi$y
risk_group <- cut(predicted, breaks = unique(quantile(predicted, seq(0, 1, 0.1))),
                  include.lowest = TRUE, labels = FALSE)

grouped_gof <- data.frame(
  group = 1:10,
  players = as.numeric(tapply(observed, risk_group, length)),
  observed_injuries = as.numeric(tapply(observed, risk_group, sum)),
  expected_injuries = as.numeric(tapply(predicted, risk_group, sum))
)
grouped_gof$observed_rate <- grouped_gof$observed_injuries / grouped_gof$players
grouped_gof$fitted_rate <- grouped_gof$expected_injuries / grouped_gof$players
round(grouped_gof, 3)
write.csv(round(grouped_gof, 3), "outputs/week04/final/sabrina_observed_vs_expected.csv", row.names = FALSE)


# ----- 4.3 Hosmer-Lemeshow test -----

# Compares observed and expected injuries and non-injuries across the 10 groups, on 10 - 2 = 8 degrees of freedom.
# HL = 14.9 (p = 0.0609), so there's no significant lack of fit at the 5% level, but the result is borderline.
# Two expected counts are below 5, so the chi-squared approximation is rough.
o <- grouped_gof$observed_injuries
e <- grouped_gof$expected_injuries
m <- grouped_gof$players
hl_statistic <- sum((o - e)^2 / e + (o - e)^2 / (m - e))
hl_statistic
pchisq(hl_statistic, df = nrow(grouped_gof) - 2, lower.tail = FALSE)


# ----- 4.4 Calibration plot -----

# Left: observed injury rate against mean predicted risk for each group. Points on the line mean good calibration.
# Right: observed and expected injuries in each group.
# The model underpredicts in the lowest-risk group (8 injuries against 3.30 expected) and the highest (34 against 28.8),
# and overpredicts in several of the middle groups (2, 5, 7 and 8).
png("outputs/week04/final/sabrina_goodness_of_fit.png", width = 1500, height = 750, res = 120)
par(mfrow = c(1, 2))

plot(grouped_gof$fitted_rate, grouped_gof$observed_rate, xlim = c(0, 0.6), ylim = c(0, 0.6),
     pch = 19, col = "steelblue", asp = 1, main = "Observed vs fitted injury probabilities",
     xlab = "Mean fitted injury probability", ylab = "Observed injury proportion")
abline(a = 0, b = 1, col = "red", lty = 2, lwd = 2)
text(grouped_gof$fitted_rate, grouped_gof$observed_rate, labels = grouped_gof$group, pos = 3, cex = 0.8)

barplot(rbind(grouped_gof$observed_injuries, grouped_gof$expected_injuries), beside = TRUE,
        names.arg = grouped_gof$group, col = c("steelblue", "grey70"), border = NA, ylim = c(0, 45),
        main = "Observed and expected injuries", xlab = "Predicted risk group (low to high)",
        ylab = "Number of injured players", legend.text = c("Observed", "Expected"),
        args.legend = list(x = "topleft", bty = "n", cex = 0.8))

dev.off()


# ---- Saema: 5. predicted injury risk ----

# Predicted injury risk from the final model at each training load level, with one line per number of previous injuries.
# Age is held at the average (25.1 years). Position isn't in the final model, so it isn't shown.
new_data <- expand.grid(
  training_load = 1:5,
  prev_injuries = 0:4,
  age = mean(player_data$age)
)

# Predictions and 95% CIs are calculated on the logit scale, then converted to probabilities.
pred <- predict(model_no_position_bmi, newdata = new_data, type = "link", se.fit = TRUE)
new_data$probability <- plogis(pred$fit)
new_data$lower_95 <- plogis(pred$fit - 1.96 * pred$se.fit)
new_data$upper_95 <- plogis(pred$fit + 1.96 * pred$se.fit)
round(new_data, 3)
write.csv(round(new_data, 3), "outputs/week04/final/saema_predicted_injury_probabilities.csv", row.names = FALSE)

# Risk rises with both training load and previous injuries.
# A player with no previous injuries goes from 5.58% at load 1 to 17.5% at load 5, and one with four goes from 31.4% to 62.2%.
injury_probability_plot <- ggplot(
  new_data,
  aes(x = training_load, y = probability, colour = factor(prev_injuries), group = prev_injuries)
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = lower_95, ymax = upper_95), width = 0.12) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    title = "Predicted injury probability by training load and previous injuries",
    x = "Training load",
    y = "Predicted probability of injury",
    colour = "Previous injuries"
  )
ggsave("outputs/week04/final/saema_predicted_injury_probability.png", injury_probability_plot,
       width = 9, height = 6, dpi = 300)


# ---- Overall conclusion ----

# The final injury model keeps age, training load and previous injuries. BMI and position were removed (p = 0.551),
# with the lowest AIC (547). Training load works as a number rather than as categories (p = 0.242).
# Odds of injury rise by 66.7% per previous injury (95% CI 1.40 to 2.00), 37.7% per training load level (1.11 to 1.71)
# and 69.3% per 5 years of age (1.28 to 2.26). A player at load 5 has 3.60 times the odds of one at load 1 (1.53 to 8.62).
# The model fits adequately overall (Hosmer-Lemeshow p = 0.0609), but underpredicts injury in the lowest and highest risk groups.
# Predicted risk ranges from 5.58% (load 1, no previous injuries) to 62.2% (load 5, four previous injuries) at average age.
# Players are treated as independent, though they're grouped within teams, which later weeks check with mixed models.
