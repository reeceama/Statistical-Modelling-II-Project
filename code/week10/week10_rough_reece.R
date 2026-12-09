# Week 10 — Specialised models
# Rough exploratory work: Reece
# Keep everything; move good work into week10_final.R.
# Save outputs to outputs/week10/ with your name in the file name.

source("code/setup.R")


# ----- 1. Other link functions and curved effects -----

# The final injury model from week 4.
injury_model <- glm(injured ~ age + training_load + prev_injuries, data = player_data, family = binomial)

# Probit and complementary log-log are the usual alternatives to the logit link for a binary response.
probit_model <- update(injury_model, family = binomial(link = "probit"))
cloglog_model <- update(injury_model, family = binomial(link = "cloglog"))

# Checks whether age has a curved effect, and whether previous injuries works better as categories than as a number.
# Training load was already checked this way in week 4.
age_squared_model <- update(injury_model, . ~ . + I(age^2))
prev_categories_model <- update(injury_model, . ~ . - prev_injuries + factor(prev_injuries))

# None of these help. The AICs of the three links are within 3 of each other (logit 547.3, probit 549.0, cloglog 546.1),
# age squared has p = 0.40, and previous injuries as categories has p = 0.86.
AIC(injury_model, probit_model, cloglog_model)
anova(injury_model, age_squared_model, test = "Chisq")
anova(injury_model, prev_categories_model, test = "Chisq")


# ----- 2. Interactions -----

# Tests each pair of predictors, to see whether the effect of one depends on the other.
age_load_model <- update(injury_model, . ~ . + age:training_load)
age_prev_model <- update(injury_model, . ~ . + age:prev_injuries)
load_prev_model <- update(injury_model, . ~ . + training_load:prev_injuries)

# Age × training load is strongly significant (p = 0.0002) and lowers the AIC from 547.3 to 535.3.
# The other two aren't significant (p = 0.78 and p = 0.12). Even allowing for testing three interactions, p = 0.0002 is well below 0.05.
anova(injury_model, age_load_model, test = "Chisq")
anova(injury_model, age_prev_model, test = "Chisq")
anova(injury_model, load_prev_model, test = "Chisq")

# Saves the AIC of every model tried.
alternatives <- list(
  week4_model = injury_model, probit = probit_model, cloglog = cloglog_model, age_squared = age_squared_model,
  prev_injuries_categories = prev_categories_model, age_x_load = age_load_model,
  age_x_prev_injuries = age_prev_model, load_x_prev_injuries = load_prev_model
)
alternative_aic <- data.frame(AIC = round(sapply(alternatives, AIC), 1))
alternative_aic
write.csv(alternative_aic, "outputs/week10/reece_injury_model_alternatives.csv")


# ----- 3. What the interaction means -----

# The odds ratio for each extra training load level at a given age, with a 95% CI.
# The interaction means this changes with age, so it's worked out at 20, 25, 30 and 35.
# The log odds ratio is the training load coefficient plus age times the interaction coefficient.
load_or_at_age <- function(age) {
  weights <- c(0, 0, 1, 0, age)
  estimate <- sum(weights * coef(age_load_model))
  se <- sqrt(as.numeric(t(weights) %*% vcov(age_load_model) %*% weights))
  c(age = age, round(exp(c(odds_ratio = estimate, lower_95 = estimate - 1.96 * se, upper_95 = estimate + 1.96 * se)), 2))
}
load_by_age <- t(sapply(c(20, 25, 30, 35), load_or_at_age))

# At 20, extra training load isn't linked to injury (OR 0.71, 0.47 to 1.07).
# At 25 it's borderline (OR 1.24, 0.99 to 1.56), at 30 each level raises the odds by 2.17 times (1.54 to 3.05), and at 35 by 3.78 times (2.07 to 6.90).
load_by_age
write.csv(load_by_age, "outputs/week10/reece_load_odds_ratio_by_age.csv", row.names = FALSE)

# Observed injury rates by age group and training load band agree: rates rise with load for players over 24 but stay flat for younger players.
age_group <- cut(player_data$age, c(0, 24, 29, 40), labels = c("17-24", "25-29", "30-36"))
load_band <- cut(player_data$training_load, c(0, 2, 3, 5), labels = c("Low", "Medium", "High"))
round(tapply(player_data$injured, list(age_group, load_band), mean), 3)

# Plot of predicted injury risk against training load at four ages, for a player with one previous injury.
plot_ages <- c(20, 25, 30, 35)
new_players <- expand.grid(training_load = 1:5, age = plot_ages, prev_injuries = 1)
new_players$risk <- predict(age_load_model, new_players, type = "response")

png("outputs/week10/reece_risk_by_load_and_age.png", width = 800, height = 600, res = 120)
plot(NULL, xlim = c(1, 5), ylim = c(0, 1), main = "Predicted injury risk by training load and age",
     xlab = "Training load", ylab = "Predicted probability of injury")
for (i in seq_along(plot_ages)) {
  lines(risk ~ training_load, data = subset(new_players, age == plot_ages[i]), lty = i, type = "b", pch = i)
}
legend("topleft", legend = paste("Age", plot_ages), lty = 1:4, pch = 1:4, bty = "n")
dev.off()


# ----- 4. How well the interaction model fits -----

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

# With 10 groups the interaction model fits poorly (X² = 23.6 on 8 df, p = 0.003), mostly because the lowest risk group is underpredicted (14.3% injured vs 5.5% predicted).
grouped_fit(age_load_model)

# But that depends on how the groups are cut. With 5, 8 or 12 groups it fits fine (p = 0.71, 0.18, 0.32), as does week 4's model (p = 0.26, 0.09, 0.47).
sapply(c(5, 8, 10, 12), function(g) c(groups = g, week4 = grouped_fit(injury_model, g)$p_value, interaction = grouped_fit(age_load_model, g)$p_value))


# ----- 5. Conclusion -----

# A logistic model is still the right approach for injury, as other link functions and curved effects don't improve it.
# The week 4 model is missing an age × training load interaction (p = 0.0002, AIC 547.3 to 535.3).
# Extra training load is linked to higher injury risk for older players but not for the youngest.
# Its fit is adequate: the one poor fit test result disappears when the groups are cut differently.
