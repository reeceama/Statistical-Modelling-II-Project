# Week 04 — Binomial regression
# Shared final code. Add good work from your rough work file at the bottom under:
# # ---- Name (15 Oct): what it does ----
# Save outputs to outputs/week04/

source("code/setup.R")
library(ggplot2)

# Every output from this file is saved in outputs/week04/final, separate from the rough work outputs.
dir.create("outputs/week04/final", showWarnings = FALSE, recursive = TRUE)


# ---- Sufia: 1. full logistic model for injured ----

# ----- 1.1 Injury rates -----

# 115 of the 620 players (19%) were injured. Injured is binary, so a binomial GLM with logit link suits it.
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
full_or <- data.frame(
  odds_ratio = exp(coef(full_logit)),
  lower_95   = exp(confint.default(full_logit))[, 1],
  upper_95   = exp(confint.default(full_logit))[, 2]
)
round(full_or, 3)

# The full model is much better than the null model: deviance falls from 594.7 to 536.2 (p < 0.001), with AIC 552.2.
null_logit <- glm(injured ~ 1, data = player_data, family = binomial)
anova(null_logit, full_logit, test = "Chisq")


# ---- Summer: 2. model selection ----

# Likelihood ratio tests for removing each variable from the full model.
# BMI (p = 0.58) and position (p = 0.45) can be removed, and age, training load and previous injuries can't.
drop1(full_logit, test = "Chisq")

# Removing position, then BMI.
model_no_position <- update(full_logit, . ~ . - position)
model_no_position_bmi <- update(model_no_position, . ~ . - bmi)

# AIC falls from 552.2 (full) to 548.9 (without position) to 547.3 (without position and BMI).
AIC(full_logit, model_no_position, model_no_position_bmi)

# Removing BMI and position together doesn't significantly worsen the fit (p = 0.55).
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


# ---- Reece (13 Nov): 3. odds ratios for the injury model ----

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
write.csv(round(or_table, 3), "outputs/week04/reece_odds_ratios.csv")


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
write.csv(round(rescaled_table, 3), "outputs/week04/reece_odds_ratios_rescaled.csv")


# ----- 3.3 Training load check -----

# Proportion of players injured at each training load level: 15%, 11%, 16%, 26%, 26%.
round(prop.table(table(player_data$training_load, player_data$injured), 1), 3)

# The model treats training load as a number, so every step up has the same effect.
# This refits it as categories, which lets each level have its own effect.
cat_load_model <- glm(
  injured ~ age + factor(training_load) + prev_injuries,
  data = player_data,
  family = binomial
)

# Categories don't fit significantly better (p = 0.24) and have a higher AIC (549.1 vs 547.3),
# so treating training load as a number is justified.
anova(model_no_position_bmi, cat_load_model, test = "Chisq")
AIC(model_no_position_bmi, cat_load_model)


# ----- 3.4 Conclusion -----

# All three predictors significantly increase the odds of injury, as no 95% CI includes 1.
# Odds of injury rise by about 67% per previous injury (1.40 to 2.00), 38% per training load level (1.11 to 1.71)
# and 69% per 5 years of age (1.28 to 2.26), with the other variables held fixed.
# A player at training load 5 has about 3.6 times the odds of injury of one at load 1 (1.52 to 8.62).
# The training load interval is widest, so the size of that effect is the least certain.


# ---- Sabrina: 4. goodness of fit for the final model ----

# ----- 4.1 Residual deviance -----

# The residual deviance is 539.3 on 616 degrees of freedom (ratio 0.88).
# Each player is a single 0/1 observation, so the deviance can't be compared with a chi-squared distribution to test fit.
# Grouping players by predicted risk below checks the fit more directly.
deviance(model_no_position_bmi)
df.residual(model_no_position_bmi)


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
# HL = 14.9 (p = 0.061), so there's no significant lack of fit at the 5% level, but the result is borderline.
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
# The model underpredicts in the lowest-risk group (8 injuries against 3.3 expected) and the highest (34 against 28.8),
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

# Predicted injury risk from the full model at each training load level, with one line per position.
# Age, previous injuries and BMI are held at their averages.
new_data <- expand.grid(
  training_load = 1:5,
  position = levels(player_data$position),
  age = mean(player_data$age),
  prev_injuries = mean(player_data$prev_injuries),
  bmi = mean(player_data$bmi)
)

# Predictions and 95% CIs are calculated on the logit scale, then converted to probabilities.
pred <- predict(full_logit, newdata = new_data, type = "link", se.fit = TRUE)
new_data$probability <- plogis(pred$fit)
new_data$lower_95 <- plogis(pred$fit - 1.96 * pred$se.fit)
new_data$upper_95 <- plogis(pred$fit + 1.96 * pred$se.fit)
new_data

injury_probability_plot <- ggplot(
  new_data,
  aes(x = training_load, y = probability, colour = position, group = position)
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(aes(ymin = lower_95, ymax = upper_95), width = 0.12) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    title = "Predicted injury probability by training load and position",
    x = "Training load",
    y = "Predicted probability of injury",
    colour = "Position"
  )
ggsave("outputs/week04/final/saema_predicted_injury_probability.png", injury_probability_plot,
       width = 9, height = 6, dpi = 300)
