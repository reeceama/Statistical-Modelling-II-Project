# Week 03 — Introduction to GLMs
#
# 1. Variable map: the type of every variable and whether it could be a response or a predictor.
# 2. Minutes played as a normal GLM, and whether a normal distribution suits it.
# 3. Injured as a binomial GLM with logit link, and injury rates with 95% CIs by player characteristics.
# 4. Goals scored and conceded as counts: mean vs variance, and observed counts vs a Poisson distribution.
# 5. Players grouped within teams: team sizes, team differences in injury and minutes, and the match data structure.
# The overall conclusion at the end summarises the findings.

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

# The residual deviance (225 million) is the same as the lm's RSS, and the AIC is the same (9710).
# The null deviance is the total variation with no predictors, so (null - residual) / null = 0.280, the same R^2 as the lm.
# Linear regression is a GLM with a normal distribution and identity link, and the deviance, dispersion and AIC shown here also work for other GLMs, where R^2 doesn't apply.
summary(final_glm)
# The coefficients, standard errors and p-values are exactly the same in both models.
# The dispersion (365,000) is the error variance, equal to the lm's residual SE squared (604^2).
cbind(lm = coef(final_lm), glm = coef(final_glm))
c(dispersion = summary(final_glm)$dispersion, lm_residual_se = sigma(final_lm))
cbind(lm_se = sqrt(diag(vcov(final_lm))), glm_se = sqrt(diag(vcov(final_glm))))


# ----- 2.2 Is a normal distribution suitable? -----

# A gaussian GLM assumes the errors are roughly normal, so this checks the shape of minutes played.
summary(player_data$minutes_played)
# The distribution is roughly symmetric, peaking around 2250-2750, with mean and median both about 2540.
# There is a slightly longer tail on the left, and a hard upper limit (max 3960, out of a possible 4140, which is 46 matches of 90 minutes).
png("outputs/week03/final/reece_mins_histogram.png", width = 900, height = 600, res = 120)
hist(player_data$minutes_played, breaks = seq(0, 4000, by = 250), xaxt = "n",
     main = "Distribution of minutes played", xlab = "Minutes played over the season")
axis(1, at = seq(0, 4000, by = 250), labels = FALSE)
axis(1, at = seq(0, 4000, by = 500))
dev.off()

# Minutes played is continuous and roughly symmetric, so a normal GLM with identity link suits it.
# The GLM gives exactly the same estimates as the week 2 linear model, so the week 2 results still hold as a GLM.
# The histogram suggests normality is reasonable, but the assumption is really about the residuals, so it still needs checking with residual plots.


# ---- Sabrina: 3. binomial GLM for injured ----

# ----- 3.1 The binary response -----

# Injured is coded 0 (not injured) or 1 (injured), with no missing values.
# 115 of the 620 players were injured, 18.5% (exact 95% CI 15.6% to 21.8%).
table(player_data$injured, useNA = "ifany")
n_players <- nrow(player_data)
n_injured <- sum(player_data$injured)
injury_rate <- mean(player_data$injured)
overall_ci <- binom.test(n_injured, n_players)$conf.int
overall_ci


# ----- 3.2 Why a binomial GLM with logit link -----

# Each player's response is 0 or 1, so Yi ~ Binomial(1, pi), with E(Yi) = pi and Var(Yi) = pi(1 - pi).
# The variance depends on the mean, unlike in normal linear regression, and a linear model could predict
# probabilities outside 0 to 1.
# The logit link, log(pi / (1 - pi)) = beta_0 + beta_1 x_1 + ..., is the canonical link for the binomial.
# It keeps fitted probabilities between 0 and 1 while the linear predictor can take any value,
# and exponentiating a coefficient gives an odds ratio.


# ----- 3.3 Injury rates by player characteristics -----

# For each group: number of players, number injured, injury rate and an exact 95% binomial CI.
rate_summary <- function(variable, variable_name) {
  groups <- split(player_data$injured, variable, drop = TRUE)
  do.call(rbind, lapply(names(groups), function(group) {
    y <- groups[[group]]
    ci <- binom.test(sum(y), length(y))$conf.int
    data.frame(predictor = variable_name, group = group, players = length(y), injured = sum(y),
               injury_rate = mean(y), lower_ci = ci[1], upper_ci = ci[2])
  }))
}

age_group <- cut(player_data$age, breaks = c(-Inf, 20, 25, 30, Inf),
                 labels = c("Under 20", "20-24", "25-29", "30+"), right = FALSE)

training_rates <- rate_summary(player_data$training_load, "Training load")
previous_rates <- rate_summary(player_data$prev_injuries, "Previous injuries")
position_rates <- rate_summary(player_data$position, "Position")
age_rates <- rate_summary(age_group, "Age group")

# Injury rates rise from 11.3-15.9% at training loads 1 to 3 to 25.7-25.9% at loads 4 and 5.
# They rise steadily with previous injuries, from 10.8% with none to 42.9% with four.
# Goalkeepers have the highest rate (27.4%), but the CIs overlap across positions.
# Rates rise with age, from 9.43% for under 20s to 33.8% for players aged 30 and over.
# These are unadjusted comparisons, so they don't allow for the other variables.
injury_summary <- rbind(
  data.frame(predictor = "Overall", group = "All players", players = n_players, injured = n_injured,
             injury_rate = injury_rate, lower_ci = overall_ci[1], upper_ci = overall_ci[2]),
  training_rates, previous_rates, position_rates, age_rates
)
injury_summary[, c("injury_rate", "lower_ci", "upper_ci")] <- round(100 * injury_summary[, c("injury_rate", "lower_ci", "upper_ci")], 1)
injury_summary
write.csv(injury_summary, "outputs/week03/final/sabrina_injury_rate_summary.csv", row.names = FALSE)


# ----- 3.4 Plots of injury rates -----

# Bars show each group's injury rate, error bars the exact 95% CI, and the dashed line the overall rate.
# Wider intervals come from groups with fewer players, shown as n at the bottom of each bar.
plot_injury_rates <- function(results, title, x_label) {
  centres <- barplot(100 * results$injury_rate, names.arg = results$group, col = "steelblue", border = NA,
                     ylim = c(0, 100), main = title, xlab = x_label, ylab = "Injury rate (%)", cex.names = 0.85)
  arrows(centres, 100 * results$lower_ci, centres, 100 * results$upper_ci, angle = 90, code = 3, length = 0.05)
  abline(h = 100 * injury_rate, col = "red", lty = 2)
  text(centres, 4, labels = paste0("n=", results$players), cex = 0.7)
}

png("outputs/week03/final/sabrina_injury_training_history.png", width = 1200, height = 650, res = 120)
par(mfrow = c(1, 2))
plot_injury_rates(training_rates, "Injury rate by training load", "Training load")
plot_injury_rates(previous_rates, "Injury rate by previous injuries", "Previous injuries")
dev.off()

png("outputs/week03/final/sabrina_injury_position_age.png", width = 1200, height = 650, res = 120)
par(mfrow = c(1, 2))
plot_injury_rates(position_rates, "Injury rate by position", "Playing position")
plot_injury_rates(age_rates, "Injury rate by age group", "Age group")
dev.off()


# ----- 3.5 A first binomial GLM -----

# A logistic regression with training load only, to show the binomial family and logit link.
# The full injury model is built in week 4.
injury_glm <- glm(injured ~ training_load, family = binomial(link = "logit"), data = player_data)
summary(injury_glm)

# Each extra level of training load is associated with 42.1% higher odds of injury
# (OR 1.42, 95% CI 1.16 to 1.75, p < 0.001). The deviance falls from 595 (null) to 583.
round(exp(cbind(odds_ratio = coef(injury_glm), confint(injury_glm))), 3)

# Fitted probabilities range from 9.18% (load 1) to 29.2% (load 5), so the logit link keeps them between 0 and 1.
range(fitted(injury_glm))

# The binomial distribution and logit link suit the binary injury response.
# Training load, previous injuries, age and position are all worth considering in the week 4 model.
# These are associations, not causes, and the CIs assume players are independent, though they're grouped within teams (section 5).


# ---- Saema: 4. goals as counts ----

# ----- 4.1 Goal counts -----

# 46 matches with no missing values. Goals scored range from 0 to 8, and goals conceded from 0 to 3.
summary(match_data[, c("goals_scored", "goals_conceded")])
colSums(is.na(match_data[, c("goals_scored", "goals_conceded")]))
table(match_data$goals_scored)
table(match_data$goals_conceded)


# ----- 4.2 Mean vs variance -----

# A Poisson distribution has variance equal to its mean, so a variance to mean ratio near 1 supports it.
goals_summary <- data.frame(
  outcome = c("goals_scored", "goals_conceded"),
  n_matches = c(length(match_data$goals_scored), length(match_data$goals_conceded)),
  min = c(min(match_data$goals_scored), min(match_data$goals_conceded)),
  max = c(max(match_data$goals_scored), max(match_data$goals_conceded)),
  mean = c(mean(match_data$goals_scored), mean(match_data$goals_conceded)),
  variance = c(var(match_data$goals_scored), var(match_data$goals_conceded))
) %>%
  mutate(var_to_mean_ratio = round(variance / mean, 3), mean = round(mean, 3), variance = round(variance, 3))
goals_summary
write.csv(goals_summary, "outputs/week03/final/saema_goals_mean_variance.csv", row.names = FALSE)

# Goals scored: mean 1.30, variance 1.99, ratio 1.53, so more spread than a Poisson expects.
# This comes from the one 8 goal match. Without it the ratio is 0.864, slightly below 1.
# Goals conceded: mean 0.826, variance 0.636, ratio 0.770, so less spread than a Poisson expects.
# Neither ratio is far from 1 with only 46 matches, so Poisson is a reasonable start. Dispersion is tested formally in week 6.
var(match_data$goals_scored[match_data$goals_scored < 8]) / mean(match_data$goals_scored[match_data$goals_scored < 8])


# ----- 4.3 Observed counts vs a Poisson distribution -----

# Compares the proportion of matches with each number of goals against Poisson(lambda = sample mean).
build_poisson_df <- function(x, label) {
  k_vals <- 0:max(x)
  data.frame(
    outcome = label,
    goals = k_vals,
    observed = as.numeric(table(factor(x, levels = k_vals))) / length(x),
    poisson_expected = dpois(k_vals, lambda = mean(x))
  )
}

dist_df <- bind_rows(
  build_poisson_df(match_data$goals_scored, "Goals Scored"),
  build_poisson_df(match_data$goals_conceded, "Goals Conceded")
)
data.frame(dist_df[, 1:2], observed_matches = 46 * dist_df$observed,
           expected_matches = round(46 * dist_df$poisson_expected, 1))

# Goals scored follow the Poisson shape closely for 0 to 3 goals (14, 15, 11 and 5 matches against 12.5, 16.3, 10.6 and 4.62 expected),
# but the 8 goal match is far beyond what a Poisson with mean 1.30 expects.
# Goals conceded have more 1s (22 against 16.6) and fewer 0s (17 against 20.1) than expected, which matches the underdispersion.
poisson_fit_plot <- ggplot(dist_df, aes(x = goals)) +
  geom_col(aes(y = observed), fill = "#4C78A8", alpha = 0.8, width = 0.7) +
  geom_line(aes(y = poisson_expected), color = "#E45756", linewidth = 1) +
  geom_point(aes(y = poisson_expected), color = "#E45756", size = 2.5) +
  facet_wrap(~ outcome, scales = "free_x") +
  scale_x_continuous(breaks = 0:10) +
  labs(
    title = "Observed goal distributions vs Poisson fit",
    subtitle = "Bars = observed proportion of matches | Red line = Poisson(lambda = sample mean)",
    x = "Number of goals",
    y = "Proportion of matches"
  ) +
  theme_minimal()
ggsave("outputs/week03/final/saema_goals_poisson_fit.png", poisson_fit_plot, width = 9, height = 5.5, dpi = 300)


# ----- 4.4 Null Poisson GLMs -----

# Intercept-only Poisson GLMs with log link. exp(intercept) equals the sample mean (1.30 and 0.826),
# which confirms the log link maps the linear predictor back to the mean number of goals.
m_scored_null <- glm(goals_scored ~ 1, family = poisson(link = "log"), data = match_data)
m_conceded_null <- glm(goals_conceded ~ 1, family = poisson(link = "log"), data = match_data)
exp(coef(m_scored_null))
exp(coef(m_conceded_null))

# Goals scored and conceded are non-negative whole numbers, so a Poisson GLM suits them better than a linear model,
# which could predict negative goals and assumes constant variance. The log link keeps predicted goals above 0.


# ---- Sufia: 5. players grouped within teams ----

# ----- 5.1 Team sizes -----

# 620 players in 24 teams, with 24 to 28 players each.
nlevels(player_data$team)
players_per_team <- table(player_data$team)
summary(as.numeric(players_per_team))

team_position <- table(player_data$team, player_data$position)
team_position
write.csv(as.data.frame.matrix(team_position), "outputs/week03/final/sufia_team_position_counts.csv")


# ----- 5.2 Injury and minutes by team -----

# Team injury rates range from 8.33% to 44.4%, and team mean minutes from about 2040 to 2800.
team_summary <- data.frame(
  team = levels(player_data$team),
  players = as.numeric(players_per_team),
  injury_rate = round(as.numeric(tapply(player_data$injured, player_data$team, mean)), 3),
  mean_minutes = round(as.numeric(tapply(player_data$minutes_played, player_data$team, mean)), 1)
)
team_summary <- team_summary[order(team_summary$injury_rate), ]
team_summary
write.csv(team_summary, "outputs/week03/final/sufia_team_summary.csv", row.names = FALSE)

png("outputs/week03/final/sufia_injury_rate_by_team.png", width = 900, height = 900, res = 120)
par(mar = c(5, 9, 3, 1))
bar_pos <- barplot(team_summary$injury_rate, names.arg = NA, horiz = TRUE, xlim = c(0, 0.5),
                   main = "Injury rate by team", xlab = "Proportion of players injured")
mtext(team_summary$team, side = 2, at = bar_pos, las = 1, line = 0.5, cex = 0.65)
abline(v = mean(player_data$injured), lty = 2)
dev.off()

png("outputs/week03/final/sufia_minutes_by_team.png", width = 900, height = 900, res = 120)
par(mar = c(5, 9, 3, 1))
team_order <- reorder(player_data$team, player_data$minutes_played, FUN = median)
boxplot(player_data$minutes_played ~ team_order, horizontal = TRUE, names = rep("", nlevels(team_order)),
        main = "Minutes played by team", xlab = "Minutes played over the season", ylab = "")
mtext(levels(team_order), side = 2, at = 1:nlevels(team_order), las = 1, line = 0.5, cex = 0.65)
abline(v = mean(player_data$minutes_played), lty = 2)
dev.off()


# ----- 5.3 How much do teams differ? -----

# One-way ANOVA of minutes played by team: p = 0.0534, so the team differences are borderline.
team_aov <- anova(lm(minutes_played ~ team, data = player_data))
team_aov

# The intraclass correlation (ICC) is the share of the variation in minutes that lies between teams.
# It's 0.0203, so players in the same team are only slightly more alike than players in different teams.
ms_between <- team_aov["team", "Mean Sq"]
ms_within <- team_aov["Residuals", "Mean Sq"]
n_i <- as.numeric(players_per_team)
n0 <- (sum(n_i) - sum(n_i^2) / sum(n_i)) / (length(n_i) - 1)
(ms_between - ms_within) / (ms_between + (n0 - 1) * ms_within)

# Chi-squared test of injury by team: p = 0.310, so no evidence that injury rates differ between teams.
# 15 expected counts are below 5, so the p-value is approximate.
team_injury_test <- chisq.test(table(player_data$team, player_data$injured))
team_injury_test
sum(team_injury_test$expected < 5)


# ----- 5.4 Match data structure -----

# 46 Ashford matches: each of the other 23 teams home and away. Rank 9 is missing from opponent_rank because Ashford are 9th.
nrow(match_data)
table(match_data$home_away)
table(match_data$opponent_rank)
setdiff(1:24, match_data$opponent_rank)
sum(player_data$team == "Ashford United")

# Players are grouped within teams, so they may not be fully independent, but the team effect is weak (ICC 0.0203).
# Treating players as independent is fine for weeks 4 to 6, and team is allowed for later with a random intercept (week 11).


# ---- Overall conclusion ----

# Each response has a natural GLM: normal for minutes played, binomial with logit link for injured, and Poisson with log link for goals.
# The normal GLM for minutes played reproduces the week 2 linear model exactly (AIC 9710, R^2 0.280).
# 18.5% of players were injured (95% CI 15.6% to 21.8%). Unadjusted injury rates rise with training load, previous injuries and age,
# and each extra training load level is associated with 42.1% higher odds of injury on its own (OR 1.42, 95% CI 1.16 to 1.75).
# Goals scored (variance to mean ratio 1.53, or 0.864 without the one 8 goal match) and conceded (0.770) are close enough to Poisson to start with,
# and dispersion is tested in week 6.
# Teams differ little in minutes played (ANOVA p = 0.0534, ICC 0.0203) or injury (p = 0.310),
# so players are treated as independent until the mixed models in week 11.
