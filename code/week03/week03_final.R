# Week 03 — Introduction to GLMs
# Shared final code. Add good work from your rough work file at the bottom under:
# # ---- Name: what it does ----

source("code/setup.R")
library(dplyr)
library(ggplot2)

# Every output from this file is saved in outputs/week03/final, separate from the rough work outputs.
dir.create("outputs/week03/final", showWarnings = FALSE, recursive = TRUE)


# ---- Summer: 1. variable map ----

# The type of each variable decides which GLM suits it as a response.
player_map <- data.frame(
  variable = c("team", "position", "age", "minutes_played", "training_load", "prev_injuries", "bmi", "injured"),
  type = c("Nominal categorical", "Nominal categorical", "Quantitative (years)", "Quantitative (minutes)",
           "Ordinal categorical (1 to 5)", "Count", "Continuous", "Binary (0/1)"),
  possible_role = c("Explanatory / grouping", "Explanatory", "Explanatory", "Response",
                    "Explanatory", "Explanatory", "Explanatory", "Response")
)
player_map

match_map <- data.frame(
  variable = c("home_away", "goals_scored", "goals_conceded", "opponent_rank"),
  type = c("Nominal categorical", "Count", "Count", "Ordinal ranking"),
  possible_role = c("Explanatory", "Response", "Response", "Explanatory")
)
match_map

write.csv(player_map, "outputs/week03/final/summer_player_variable_map.csv", row.names = FALSE)
write.csv(match_map, "outputs/week03/final/summer_match_variable_map.csv", row.names = FALSE)

# Minutes played is quantitative, so a normal (gaussian) GLM is a starting point (section 2).
# Injured is binary, so a binomial GLM with logit link suits it (section 3).
# Goals scored and conceded are non-negative counts, so Poisson GLMs are the natural start (section 4).
# Training load is ordinal (1 to 5), and team is a grouping of players (section 5).
# A variable's role depends on the question: previous injuries is a predictor of injury, but could be a count response itself.
# Minutes played is recorded in whole minutes, but it isn't an event count like goals.


# ---- Reece: 2. normal GLM for minutes played ----

# ----- 2.1 Refitting -----

# The final linear model from week 2.
final_lm <- lm(minutes_played ~ training_load + position, data = player_data)

# The same model refitted as a GLM. A GLM with a normal (gaussian) distribution and identity link
# should be exactly the same as linear regression, so the results should match the lm.
final_glm <- glm(minutes_played ~ training_load + position, data = player_data, family = gaussian)

# The residual deviance (224,673,378) is the same as the lm's RSS, and the AIC is the same (9707.8).
# The null deviance is the total variation with no predictors, so (null - residual) / null = 0.28, the same R^2 as the lm.
# Linear regression is a GLM with a normal distribution and identity link, and the deviance, dispersion and AIC shown here also work for other GLMs, where R^2 doesn't apply.
summary(final_glm)
# The coefficients, standard errors and p-values are exactly the same in both models.
# The dispersion (365,322.6) is the error variance, equal to the lm's residual SE squared (604.4^2).
cbind(lm = coef(final_lm), glm = coef(final_glm))
cbind(lm_se = sqrt(diag(vcov(final_lm))), glm_se = sqrt(diag(vcov(final_glm))))


# ----- 2.2 Is a normal distribution suitable? -----

# A gaussian GLM assumes the errors are roughly normal, so this checks the shape of minutes played.
summary(player_data$minutes_played)
# The distribution is roughly symmetric, peaking around 2250-2750, with mean (2540) and median (2544) almost equal.
# There is a slightly longer tail on the left, and a hard upper limit (max 3960, out of a possible 4140).
png("outputs/week03/final/reece_mins_histogram.png", width = 900, height = 600, res = 120)
hist(player_data$minutes_played, breaks = seq(0, 4000, by = 250), xaxt = "n",
     main = "Distribution of minutes played", xlab = "Minutes played over the season")
axis(1, at = seq(0, 4000, by = 250), labels = FALSE)
axis(1, at = seq(0, 4000, by = 500))
dev.off()

# Minutes played is continuous and roughly symmetric, so a normal GLM with identity link suits it.
# The GLM gives exactly the same estimates as the week 2 linear model, so the week 2 results still hold as a GLM.
# The histogram suggests normality is reasonable, but the assumption is really about the residuals, so it still needs checking with residual plots.
