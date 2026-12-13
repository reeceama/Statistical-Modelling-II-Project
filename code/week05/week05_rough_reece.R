# Week 05 — Residuals and diagnostics
# Rough exploratory work: Reece
# Keep everything; move good work into week05_final.R.
# Save outputs to outputs/week05/ with your name in the file name.

source("code/setup.R")


# ----- 1. The 8-0 match -----

# The number of matches with each number of goals scored by Ashford.
table(match_data$goals_scored)

# Finds the game where Ashford won 8-0 and displays its details.
# The 8-0 game, played at home, occurred against the bottom ranked team in the dataset (24).
big_win <- which(match_data$goals_scored == 8)
match_data[big_win, ]

# The mean and variance of goals scored per game (1.304, 1.994)
c(
  mean = mean(match_data$goals_scored),
  variance = var(match_data$goals_scored)
)

# The mean and variance of goals scored per game, excluding the big win (1.156, 0.998)
# The mean changes a small amount when removing the 8-0 result, while the variance falls by roughly half.
c(
  mean = mean(match_data$goals_scored[-big_win]),
  variance = var(match_data$goals_scored[-big_win])
)

# The Poisson model for goals scored from week 6, refitted without the 8-0 match to see how much it drives the results.
goals_model <- glm(goals_scored ~ home_away + opponent_rank, data = match_data, family = poisson(link = "log"))
goals_model_no_big_win <- update(goals_model, data = match_data[-big_win, ])

# Rate ratios with and without the 8-0 match, with likelihood ratio test p-values for each term.
# The home rate ratio falls from 2.00 to 1.71 (p = 0.009 to 0.058) and the opponent rank rate ratio from 1.056 to 1.034 (p = 0.004 to 0.10).
# Both effects keep their direction but are no longer significant at 5%, so the goals scored results lean heavily on this one match.
# The match is a real result, not a data error, so it stays in the models, and this refit is reported alongside them as a sensitivity check.
big_win_comparison <- data.frame(
  term = c("home_awayHome", "opponent_rank"),
  rate_ratio_all = exp(coef(goals_model))[-1],
  p_all = drop1(goals_model, test = "Chisq")[-1, "Pr(>Chi)"],
  rate_ratio_without_8_0 = exp(coef(goals_model_no_big_win))[-1],
  p_without_8_0 = drop1(goals_model_no_big_win, test = "Chisq")[-1, "Pr(>Chi)"]
)
big_win_comparison[, -1] <- round(big_win_comparison[, -1], 3)
big_win_comparison
write.csv(big_win_comparison, "outputs/week05/reece_goals_without_8_0.csv", row.names = FALSE)


# ----- 2. Unusual players in the minutes played model -----

# The minutes played model from week 2, where minutes depend on training load and position.
minutes_model <- lm(
  minutes_played ~ training_load + position,
  data = player_data
)

# Residuals, leverage and Cook's distance, calculated here only to find the players to investigate.

# Standardised residuals: 25 players beyond ±2 and none beyond ±3.
minutes_resid <- rstandard(minutes_model)
sum(abs(minutes_resid) > 2)
sum(abs(minutes_resid) > 3)

# Leverage: 62 players above 2p/n.
minutes_lev <- hatvalues(minutes_model)
sum(minutes_lev > 2 * length(coef(minutes_model)) / nrow(player_data))

# Cook's distance: 28 players above 4/n, but the largest is only 0.028, far below 1.
minutes_cooks <- cooks.distance(minutes_model)
sum(minutes_cooks > 4 / nrow(player_data))
max(minutes_cooks)

# The most influential player: an Ulverton FC goalkeeper who played 1705 minutes (predicted 3419).
player_data[which.max(minutes_cooks), ]

# Row numbers of players with Cook's distance above 4/n, from largest to smallest.
top_minutes <- order(-minutes_cooks)[1:sum(minutes_cooks > 4 / nrow(player_data))]

# Table of those players, with the minutes the model predicted for them.
top_minutes_table <- data.frame(
  team = player_data$team[top_minutes],
  position = player_data$position[top_minutes],
  training_load = player_data$training_load[top_minutes],
  minutes_played = player_data$minutes_played[top_minutes],
  predicted = round(fitted(minutes_model)[top_minutes]),
  residual = round(minutes_resid[top_minutes], 2),
  cooks = round(minutes_cooks[top_minutes], 4)
)
top_minutes_table

# Saves the influential players in the minutes model.
write.csv(top_minutes_table, "outputs/week05/reece_mins_influential.csv")


# ----- 3. Unusual players in the injury model -----

# Summer's final injury model, where injury depends on age, training load and previous injuries.
injury_model <- glm(
  injured ~ age + training_load + prev_injuries,
  data = player_data,
  family = binomial
)

# Cook's distance for each player, used only to find the players to investigate (51 above 4/n, max 0.025).
injury_cooks <- cooks.distance(injury_model)
sum(injury_cooks > 4 / nrow(player_data))
max(injury_cooks)

# Row numbers of players with Cook's distance above 4/n, from largest to smallest.
top_injury <- order(-injury_cooks)[1:sum(injury_cooks > 4 / nrow(player_data))]

# Table of those players with their predicted chance of injury. None are seriously influential, as every Cook's distance is far below 1.
# 48 of the 51 were injured despite a low predicted chance and the other 3 weren't despite a high one, so these are players the model can't explain, not errors in the data.
top_injury_table <- data.frame(
  team = player_data$team[top_injury],
  age = player_data$age[top_injury],
  training_load = player_data$training_load[top_injury],
  prev_injuries = player_data$prev_injuries[top_injury],
  injured = player_data$injured[top_injury],
  predicted = round(fitted(injury_model)[top_injury], 3),
  cooks = round(injury_cooks[top_injury], 4)
)
top_injury_table
table(top_injury_table$injured)

# Saves the influential players in the injury model.
write.csv(top_injury_table, "outputs/week05/reece_injury_influential.csv")


# ----- 4. Conclusion -----

# None of the unusual observations are data errors, so all are kept in the data.
# The 8-0 match is far above Ashford's usual score, and removing it halves the variance of goals scored (1.994 to 0.998).
# Removing it also makes the home and opponent rank effects on goals scored borderline (p = 0.058 and 0.10), so the goals results should be read with caution.
# No player is seriously influential in either model, as the largest Cook's distances are only 0.028 and 0.025.
# The players that stand out are mostly backup goalkeepers and players at the 3960 minute cap in the minutes model, and unexpected injuries in the injury model.