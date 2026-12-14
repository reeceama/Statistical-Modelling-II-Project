# Week 02 — Exploration and normal linear regression
#
# 1. Variable types, match data exploration, and linear models for previous injuries and for goals.
# 2. Injury rates by age, training load, previous injuries, position and team.
# 3. Player data checks, summaries and plots, and a starting linear model for minutes played.
# 4. Model selection for minutes played, and the final model with 95% CIs.
# 5. Diagnostics for the final model: residuals, normality, leverage and Cook's distance.
# 6. Training load and previous injuries as responses: how each relates to the other player variables.
# The overall conclusion at the end summarises the findings.

source("code/setup.R")
library(modelsummary)
library(dplyr)
library(ggplot2)

# Every output from this file is saved in outputs/week02/final, separate from the rough work outputs.
dir.create("outputs/week02/final", showWarnings = FALSE, recursive = TRUE)


# ---- Sufia: 1. exploration of both datasets: variable types, summaries, plots, linear models ----

# ----- 1.1 Variable types -----

# Match dataset:
# home_away       = categorical nominal
# goals_scored    = numerical discrete
# goals_conceded  = numerical discrete
# opponent_rank   = numerical discrete / ordinal

# Player dataset:
# team            = categorical nominal
# position        = categorical nominal
# age             = numerical discrete
# minutes_played  = numerical discrete
# training_load   = ordinal categorical (treated as a number in the models, see section 4.4)
# prev_injuries   = numerical discrete
# bmi             = numerical continuous
# injured         = binary categorical


# ----- 1.2 Match statistics -----

# Mean and standard deviation of goals scored and conceded, and the mean opponent rank.
match_data %>%
  summarise(
    mean_goals_scored = mean(goals_scored),
    sd_goals_scored = sd(goals_scored),
    mean_goals_conceded = mean(goals_conceded),
    sd_goals_conceded = sd(goals_conceded),
    mean_opponent_rank = mean(opponent_rank)
  )

# Number of matches and average goals at home and away.
match_data %>%
  group_by(home_away) %>%
  summarise(
    number_of_matches = n(),
    average_goals_scored = mean(goals_scored),
    average_goals_conceded = mean(goals_conceded),
    .groups = "drop"
  )


# ----- 1.3 Plots -----

# Goals scored at home and away.
plot1 <- ggplot(match_data, aes(x = home_away, y = goals_scored)) +
  geom_boxplot(fill = "skyblue") +
  labs(title = "Goals Scored at Home and Away", x = "Match Location", y = "Goals Scored") +
  theme_minimal()
ggsave("outputs/week02/final/sufia_goals_home_away.png", plot1, width = 7, height = 5, dpi = 120)

# Distribution of goals scored.
plot2 <- ggplot(match_data, aes(x = goals_scored)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "white") +
  scale_x_continuous(breaks = 0:8) +
  labs(title = "Distribution of Goals Scored", x = "Goals Scored", y = "Frequency") +
  theme_minimal()
ggsave("outputs/week02/final/sufia_goals_histogram.png", plot2, width = 7, height = 5, dpi = 120)

# Goals scored against opponent rank, at home and away.
plot3 <- ggplot(match_data, aes(x = opponent_rank, y = goals_scored, color = home_away)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(title = "Goals Scored vs Opponent Rank", x = "Opponent Rank", y = "Goals Scored",
       color = "Match Location") +
  theme_minimal()
ggsave("outputs/week02/final/sufia_goals_vs_rank.png", plot3, width = 7, height = 5, dpi = 120)

# Distribution of player ages. Ages run from 17 to 36, with mean 25.1 and median 25, and the middle half of players are 22 to 28.
summary(player_data$age)
plot4 <- ggplot(player_data, aes(x = age)) +
  geom_histogram(binwidth = 2, fill = "darkseagreen", color = "white") +
  labs(title = "Distribution of Player Ages", x = "Age", y = "Number of Players") +
  theme_minimal()
ggsave("outputs/week02/final/sufia_age_histogram.png", plot4, width = 7, height = 5, dpi = 120)

# Minutes played against previous injuries.
plot6 <- ggplot(player_data, aes(x = prev_injuries, y = minutes_played)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Minutes Played vs Previous Injuries", x = "Previous Injuries", y = "Minutes Played") +
  theme_minimal()
ggsave("outputs/week02/final/sufia_minutes_vs_prev_injuries.png", plot6, width = 7, height = 5, dpi = 120)


# ----- 1.4 Simple linear regression: minutes played and previous injuries -----

# Average minutes played for each number of previous injuries. They range from about 2470 to 2750 with no steady trend.
# The highest is for 3 previous injuries, which only 39 players have.
aggregate(minutes_played ~ prev_injuries, data = player_data, FUN = mean)
table(player_data$prev_injuries)

# The red line in the minutes played vs previous injuries plot.
# The slope is -0.825 minutes per previous injury (p = 0.975), and the 95% CI includes zero.
# So there's no evidence of a linear relationship, although this doesn't prove there's no relationship at all.
model1 <- lm(minutes_played ~ prev_injuries, data = player_data)
summary(model1)
confint(model1)


# ----- 1.5 Linear regression for the match data -----

# Ashford score more at home (+0.870 goals) and against weaker opponents (+0.0681 per place).
# Goals are counts, so a Poisson model suits them better (week 3 onwards).
model_match <- lm(goals_scored ~ opponent_rank + home_away, data = match_data)
summary(model_match)
confint(model_match)


# ---- Summer: 2. injury rates by player characteristics ----

# A separate copy of the data for the injury analysis, with injury as a number.
injury_data <- player_data
injury_data$injured <- as.numeric(as.character(injury_data$injured))
stopifnot(all(injury_data$injured %in% c(0, 1)))

# Overall injury rate as a percentage.
100 * mean(injury_data$injured)


# ----- 2.1 Injury rates by group -----

# Age groups.
injury_data$age_group <- cut(
  injury_data$age,
  breaks = c(-Inf, 22, 27, 32, Inf),
  labels = c("22 or under", "23-27", "28-32", "33+")
)

# Percentage injured in each age group, training load level, number of previous injuries, position and team.
injury_rate <- function(x) 100 * mean(x)
age_rates <- aggregate(injured ~ age_group, data = injury_data, FUN = injury_rate)
training_rates <- aggregate(injured ~ training_load, data = injury_data, FUN = injury_rate)
previous_rates <- aggregate(injured ~ prev_injuries, data = injury_data, FUN = injury_rate)
position_rates <- aggregate(injured ~ position, data = injury_data, FUN = injury_rate)
team_rates <- aggregate(injured ~ team, data = injury_data, FUN = injury_rate)
age_rates
training_rates
previous_rates
position_rates
team_rates


# ----- 2.2 Plots of injury rates -----

png("outputs/week02/final/summer_injury_rate_by_training_load.png", width = 900, height = 600, res = 120)
barplot(training_rates$injured, names.arg = training_rates$training_load, main = "Injury Rate by Training Load",
        xlab = "Training Load", ylab = "Injured Players (%)", col = "lightblue", ylim = c(0, 100))
dev.off()

png("outputs/week02/final/summer_injury_rate_by_age_group.png", width = 900, height = 600, res = 120)
barplot(age_rates$injured, names.arg = age_rates$age_group, main = "Injury Rate by Age Group",
        xlab = "Age Group", ylab = "Injured Players (%)", col = "lightgreen", ylim = c(0, 100))
dev.off()

png("outputs/week02/final/summer_injury_rate_by_previous_injuries.png", width = 900, height = 600, res = 120)
barplot(previous_rates$injured, names.arg = previous_rates$prev_injuries, main = "Injury Rate by Previous Injuries",
        xlab = "Number of Previous Injuries", ylab = "Injured Players (%)", col = "lightblue", ylim = c(0, 100))
dev.off()

# Goalkeepers have the highest rate (27.4%, against 15.7-18.9% for the other positions).
# Week 8 tests this and finds no evidence that injury depends on position.
png("outputs/week02/final/summer_injury_rate_by_position.png", width = 900, height = 600, res = 120)
barplot(position_rates$injured, names.arg = position_rates$position, main = "Injury Rate by Playing Position",
        xlab = "Position", ylab = "Injured Players (%)", col = "lightgreen", ylim = c(0, 100))
dev.off()

# Injury rate by team, saved with space for the 24 team names.
png("outputs/week02/final/summer_injury_rate_by_team.png", width = 1400, height = 1100, res = 130)
par(mar = c(5, 12, 4, 2))
barplot(team_rates$injured, names.arg = team_rates$team, main = "Injury Rate by Team",
        xlab = "Injured Players (%)", horiz = TRUE, las = 1, cex.names = 0.65,
        col = "lightblue", xlim = c(0, 100))
dev.off()

# Team rates range from 8.33% to 44.4%, but with about 25.8 players per team that much variation can happen by chance.
range(team_rates$injured)
range(table(injury_data$team))

# A chi-squared test finds no evidence that injury rates differ between teams (p = 0.312).
# Some teams have fewer than 5 expected injuries, so the p-value is simulated rather than taken from the chi-squared distribution.
set.seed(1)
chisq.test(table(injury_data$team, injury_data$injured), simulate.p.value = TRUE, B = 10000)


# ---- Saema: 3. exploration and linear model for minutes played ----

# ----- 3.1 Checking the data -----

# Size of both datasets: 620 players and 46 matches.
dim(player_data)
dim(match_data)

# Missing values. Neither dataset has any.
colSums(is.na(player_data))
colSums(is.na(match_data))


# ----- 3.2 Summary statistics for the numerical variables -----

numerical_variables <- c("age", "minutes_played", "training_load", "prev_injuries", "bmi")

# Standard deviations of the numerical variables.
sapply(player_data[numerical_variables], sd)


# ----- 3.3 Plots of the player data -----

# Minutes played by position. Goalkeepers play the most (median 3440 minutes) and forwards the least (2140).
tapply(player_data$minutes_played, player_data$position, median)
png("outputs/week02/final/saema_minutes_by_position_boxplot.png", width = 900, height = 600, res = 120)
boxplot(minutes_played ~ position, data = player_data, main = "Minutes Played by Position",
        xlab = "Playing Position", ylab = "Minutes Played", col = "lightblue")
dev.off()

# Age against minutes played, with a linear trend line.
# There's no trend (correlation -0.0165), which agrees with age being dropped in section 4.
cor(player_data$age, player_data$minutes_played)
png("outputs/week02/final/saema_age_vs_minutes_scatterplot.png", width = 900, height = 600, res = 120)
plot(player_data$age, player_data$minutes_played, main = "Age vs Minutes Played",
     xlab = "Age (years)", ylab = "Minutes Played", pch = 19, col = "steelblue")
abline(lm(minutes_played ~ age, data = player_data), col = "red", lwd = 2)
dev.off()


# ----- 3.4 Normal linear regression -----

# How are age, training load, previous injuries and playing position associated with minutes played?
# This is a starting model. Section 4 adds BMI and selects which variables to keep.
starting_model <- lm(minutes_played ~ age + training_load + prev_injuries + position, data = player_data)
summary(starting_model)

# 95% confidence intervals for the coefficients.
confint(starting_model)


# ---- Reece: 4. linear model for minutes played ----

# ----- 4.1 Data exploration -----

# Minutes played at each training load level.
# Median minutes rise steadily with training load, from about 2340 at level 1 to 2770 at level 5,
# which suggests training load is worth testing in the model. Only 20 players have load 1.
tapply(player_data$minutes_played, player_data$training_load, median)
table(player_data$training_load)
png("outputs/week02/final/reece_mins_training_load.png", width = 900, height = 600, res = 120)
boxplot(
  minutes_played ~ training_load,
  data = player_data,
  main = "Minutes played by training load",
  xlab = "Training load (1 = low, 5 = high)",
  ylab = "Minutes played over the season"
)
dev.off()


# ----- 4.2 Full model -----

# A linear model is used to see how each variable affects player minutes. We start with all five as we are currently unsure which have the biggest impact.
full_model <- lm(
  minutes_played ~ age + training_load + prev_injuries + position + bmi,
  data = player_data
)

# The summary shows that position and training load are the most impactful variables.
summary(full_model)


# ----- 4.3 Backward elimination -----

# drop1 tests removing each term from the model one at a time, using an F test to see how much worse the fit gets.
# I remove the term with the largest p-value if it is > 0.05, and stop when all remaining terms have p < 0.05.
drop1(full_model, test = "F")

# Round 1: I start by dropping age, as it has the highest p-value (0.815). 
# The higher the p-value, the weaker the evidence that the variable matters.
# Age reduces error by 20000 out of 224 million, and p = 0.815 means that even if age had no effect, you'd see an improvement this big at least 81.5% of the time.
# Therefore, the age variable is largely just noise, and has no significant impact on the model.
model_a <- update(full_model, . ~ . - age)
drop1(model_a, test = "F")

# Round 2: remove bmi, with p = 0.749.
model_b <- update(model_a, . ~ . - bmi)
drop1(model_b, test = "F")

# Round 3: remove prev_injuries, with p = 0.535.
model_c <- update(model_b, . ~ . - prev_injuries)
drop1(model_c, test = "F")

# Round 4: as the final two variables have p < 0.05, we keep them and build the final model.
final_model <- model_c
# The three dropped terms are not needed together. F(3, 612) = 0.180, p = 0.910.
# F = 0.180 means adding all 3 back barely changes the fit, and p > 0.05 means there's no evidence for their usefulness.
anova(final_model, full_model)
# AIC compares models by rewarding good fit but penalising extra variables, where lower is better.
# The final model has an AIC 5.45 lower than the full model, so the simpler model is preferred.
AIC(full_model, final_model)


# ----- 4.4 Training load check -----

# Training load is a 1-5 rating, so I check whether it works better as categories than as a number.
# F(3, 612) = 0.404, p = 0.750, so categories don't improve the fit, and keeping it as a number is justified.
cat_model <- update(final_model, . ~ . - training_load + factor(training_load))
anova(final_model, cat_model)


# ----- 4.5 Results -----

# The final model keeps training load and position, with 95% confidence intervals for each effect.
# Each one-level increase in training load is linked to about 144 more minutes (95% CI 95.9 to 191).
# Compared with goalkeepers, defenders play about 578 fewer minutes, midfielders 900 fewer and forwards 1200 fewer.
# R^2 = 0.280, so the model explains 28.0% of the variation in minutes, and the rest is due to factors not in the data.
summary(final_model)
confint(final_model)

# This table compares the full and final models side by side.
# The kept estimates barely change, so removing the three variables doesn't change the conclusions.
# Adjusted R^2 rises and AIC falls, so the simpler final model is preferred.
comparison <- modelsummary(
  list("Full model" = full_model, "Final model" = final_model),
  statistic = "conf.int",
  stars = TRUE,
  gof_map = c("nobs", "r.squared", "adj.r.squared", "aic"),
  fmt = 1,
  output = "dataframe"
)

# Organises the table comparing the two models, and saves it as a CSV.
comparison$term[comparison$statistic == "conf.int"] <- ""
comparison$statistic <- ifelse(comparison$part == "gof", "Fit statistic",
                               ifelse(comparison$statistic == "conf.int", "95% CI", "Estimate"))
comparison <- comparison[, c("term", "statistic", "Full model", "Final model")]
comparison[nrow(comparison) + 1, ] <- c("Note", "*** p < 0.001, ** p < 0.01, * p < 0.05", "", "")

write.csv(comparison, "outputs/week02/final/reece_model_comparison.csv", row.names = FALSE)
comparison


# ---- Sabrina: 5. diagnostics for the final model ----

# Checks the final model from section 4 (training load and position) for linearity, normality and unusual players.
n <- nobs(final_model)
p <- final_model$rank


# ----- 5.1 Residuals vs fitted values -----

# Residuals should scatter around zero with no pattern or change in spread.
# They're centred around zero and the smoothed line is roughly flat, so linearity is reasonable.
# The vertical bands appear because training load and position only have a few combinations.
# The spread changes across fitted values, so constant variance may not fully hold.
png("outputs/week02/final/sabrina_residuals_vs_fitted.png", width = 900, height = 600, res = 120)
plot(final_model, which = 1)
dev.off()


# ----- 5.2 Normal Q-Q plot -----

# Most points follow the line, with some deviation in the tails, so normality is roughly reasonable.
# 25 of the 620 players have standardised residuals beyond ±2 and none beyond ±3, so there are no extreme residuals.
png("outputs/week02/final/sabrina_qq_plot.png", width = 900, height = 600, res = 120)
plot(final_model, which = 2)
dev.off()

std_residuals <- rstandard(final_model)
sum(abs(std_residuals) > 2)
sum(abs(std_residuals) > 3)


# ----- 5.3 Leverage -----

# Leverage measures how unusual a player's combination of training load and position is. Players above 2p/n are flagged.
# 62 players are above the threshold of 0.0161, and all of them are goalkeepers.
# They're flagged because goalkeeper is the smallest position group (62 players), not because their minutes are unusual.
# High leverage alone doesn't make a player influential, so Cook's distance below is the main check.
leverage <- hatvalues(final_model)
leverage_cutoff <- 2 * p / n
leverage_cutoff
sum(leverage > leverage_cutoff)
table(player_data$position[leverage > leverage_cutoff])


# ----- 5.4 Cook's distance -----

# Cook's distance measures how much each player changes the fitted model. Players above 4/n are flagged.
# 28 players are flagged. The largest is observation 531 (0.0277), a goalkeeper who played 1705 minutes against about 3420 predicted.
# Every value is well below 1, so no single player has a large effect on the model.
cooks <- cooks.distance(final_model)
cooks_cutoff <- 4 / n
sum(cooks > cooks_cutoff)
most_influential <- which.max(cooks)
c(row = most_influential, cooks = cooks[most_influential],
  minutes = player_data$minutes_played[most_influential], predicted = fitted(final_model)[most_influential])
player_data$position[most_influential]

png("outputs/week02/final/sabrina_cooks_distance.png", width = 900, height = 600, res = 120)
plot(cooks, type = "h", col = "steelblue", main = "Cook's distance for individual players",
     xlab = "Observation index", ylab = "Cook's distance")
abline(h = cooks_cutoff, col = "red", lty = 2)
legend("topright", legend = "Threshold: 4/n", col = "red", lty = 2, bty = "n")
dev.off()


# ----- 5.5 Residual spread by position -----

# The residual SD is smallest for goalkeepers (522 minutes) and largest for midfielders (643), with defenders 577 and forwards 618.
# This suggests some unequal error variance across positions.
png("outputs/week02/final/sabrina_residuals_by_position.png", width = 900, height = 600, res = 120)
boxplot(residuals(final_model) ~ player_data$position, col = "lightblue",
        main = "Residuals by player position", xlab = "Position", ylab = "Residual minutes")
abline(h = 0, col = "red", lty = 2)
dev.off()

round(tapply(residuals(final_model), player_data$position, sd), 1)


# ---- Reece: 6. training load and previous injuries as responses ----

# Training load (ordered 1 to 5) and previous injuries (a count from 0 to 4) are predictors above, but each is also
# a response in its own right later on. This section looks at how they relate to the other player variables before modelling them.
explore_data <- player_data
explore_data$age_group <- cut(explore_data$age, breaks = c(-Inf, 22, 27, 32, Inf),
                              labels = c("22 or under", "23-27", "28-32", "33+"))


# ----- 6.1 Training load by player characteristics -----

# Training load mix in each position. Goalkeepers train hardest on average (mean load 3.42) and defenders least (3.10),
# with forwards 3.23 and midfielders 3.22. Defenders have the most players at load 2 (28.7%), and goalkeepers the most at load 5 (16.1%).
load_by_position <- table(explore_data$position, explore_data$training_load)
round(100 * prop.table(load_by_position, 1), 1)
round(tapply(explore_data$training_load, explore_data$position, mean), 2)

# Mean load changes little with age: 3.09 for 22 or under, 3.21 for 23-27, 3.32 for 28-32 and 3.09 for 33 and over (only 22 players).
round(tapply(explore_data$training_load, explore_data$age_group, mean), 2)
table(explore_data$age_group)

# It rises slightly with previous injuries, from 3.15 with none to 3.29-3.33 with two or more.
round(tapply(explore_data$training_load, explore_data$prev_injuries, mean), 2)

# Spearman correlations of training load with age (0.0651), previous injuries (0.0569) and BMI (-0.0483) are all close to 0.
# Position is the clearest difference, so a model for training load may explain only a little of it.
signif(c(age = cor(explore_data$training_load, explore_data$age, method = "spearman"),
        prev_injuries = cor(explore_data$training_load, explore_data$prev_injuries, method = "spearman"),
        bmi = cor(explore_data$training_load, explore_data$bmi, method = "spearman")), 3)

# Stacked bars of the training load mix in each position.
load_position_plot <- ggplot(explore_data, aes(x = position, fill = factor(training_load))) +
  geom_bar(position = "fill") +
  scale_fill_brewer(palette = "Blues") +
  labs(title = "Training load by position", x = "Position", y = "Proportion of players", fill = "Training load") +
  theme_minimal()
load_position_plot
ggsave("outputs/week02/final/reece_training_load_by_position.png", load_position_plot, width = 7, height = 5, dpi = 120)


# ----- 6.2 Previous injuries by player characteristics -----

# Previous injuries have mean 0.903 and variance 1.18 (ratio 1.30), so they're more spread out than a Poisson allows.
# There are more players with none than a Poisson expects (295 against 251) and with four (21 against 6.97), and fewer with one (171 against 227).
# So a count model for previous injuries needs to allow for overdispersion and extra zeros (negative binomial or zero-inflated).
c(mean = mean(explore_data$prev_injuries), variance = var(explore_data$prev_injuries),
  ratio = var(explore_data$prev_injuries) / mean(explore_data$prev_injuries))
prev_observed <- table(factor(explore_data$prev_injuries, levels = 0:4))
prev_expected <- nrow(explore_data) * dpois(0:4, mean(explore_data$prev_injuries))
rbind(observed = as.numeric(prev_observed), poisson_expected = signif(prev_expected, 3))

# Older players don't have more previous injuries, even though they've had longer careers.
# The mean is highest for 23-27 (1.02), and 0.770-0.790 in the other groups.
round(tapply(explore_data$prev_injuries, explore_data$age_group, mean), 2)

# Position makes little difference (0.850 for midfielders to 1.02 for goalkeepers).
# Players at load 1 have the fewest (0.450, but there are only 20), and loads 2 to 5 range from 0.830 to 0.960.
# Correlations with age (0.0253) and BMI (0.00118) are close to 0.
round(tapply(explore_data$prev_injuries, explore_data$position, mean), 2)
round(tapply(explore_data$prev_injuries, explore_data$training_load, mean), 2)
signif(c(age = cor(explore_data$prev_injuries, explore_data$age, method = "spearman"),
        bmi = cor(explore_data$prev_injuries, explore_data$bmi, method = "spearman")), 3)

# Mean previous injuries by age group, with approximate 95% CIs (mean ± 1.96 standard errors).
prev_age_summary <- explore_data |>
  group_by(age_group) |>
  summarise(players = n(), mean_prev = mean(prev_injuries), se = sd(prev_injuries) / sqrt(n()), .groups = "drop")
prev_age_summary
prev_age_plot <- ggplot(prev_age_summary, aes(x = age_group, y = mean_prev)) +
  geom_col(fill = "steelblue") +
  geom_errorbar(aes(ymin = mean_prev - 1.96 * se, ymax = mean_prev + 1.96 * se), width = 0.2) +
  labs(title = "Mean previous injuries by age group", subtitle = "Error bars: approximate 95% CIs",
       x = "Age group", y = "Mean previous injuries") +
  theme_minimal()
prev_age_plot
ggsave("outputs/week02/final/reece_previous_injuries_by_age.png", prev_age_plot, width = 7, height = 5, dpi = 120)

# Neither variable is strongly linked to the other player characteristics. Training load differs most by position,
# and previous injuries are overdispersed, with extra zeros and no clear rise with age.


# ---- Overall conclusion ----

# Minutes played: training load and position are the only variables kept. Each extra level of training load is associated with
# about 144 more minutes, and goalkeepers play the most. Linearity and normality are broadly reasonable, though the residual spread
# differs by position. The 28 players flagged by Cook's distance shouldn't be removed automatically, as none has a large effect
# and they may reflect genuine differences.
# Independence can't be checked from the plots, because players are grouped within teams, so later weeks fit mixed models.
# Age and previous injuries show no link with minutes played (p = 0.975 for previous injuries on their own).
# Injury: rates rise with previous injuries (10.8% with none to 42.9% with four), age (11.9% for 22 or under to 27.3% for 33 and over)
# and training load (11.3-15.9% at levels 1-3, 25.7-25.9% at levels 4-5). They don't clearly differ by position (tested in week 8)
# or by team (p = 0.312).
# Ashford: about twice as many goals scored at home (1.74 vs 0.870 per match) and fewer conceded (0.565 vs 1.09).
# Goals are counts, so later weeks use Poisson models.
# Training load and previous injuries are only weakly linked to the other player variables. Previous injuries are overdispersed
# (variance to mean ratio 1.30) with more zeros than a Poisson expects (295 against 251).
