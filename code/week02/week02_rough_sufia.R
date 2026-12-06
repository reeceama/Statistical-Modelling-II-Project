# Week 02 — Exploration and normal linear regression
# Rough exploratory work: Sufia

source("code/setup.R")  # loads match_data and player_data from data/
library(tidyverse)

# ---- Sufia: exploration of both datasets: variable types, summaries, plots, linear models ----

# STEP 1: CHECK THE IMPORTED DATA
head(match_data)
dim(match_data)
str(match_data)

head(player_data)
dim(player_data)
str(player_data)

# STEP 2: SET VARIABLE TYPES (see decision-notes.md, 15 Oct)
match_data <- match_data %>%
  mutate(
    home_away = factor(home_away)
  )

player_data <- player_data %>%
  mutate(
    team = factor(team),
    position = relevel(factor(position), ref = "GK"),
    training_load = factor(training_load, ordered = TRUE),
    injured = factor(injured, levels = c(0, 1),
                     labels = c("No", "Yes"))
  )

str(match_data)
str(player_data)

# Check missing values
colSums(is.na(match_data))
colSums(is.na(player_data))

# Variable classification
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
# training_load   = ordinal categorical
# prev_injuries   = numerical discrete
# bmi             = numerical continuous
# injured         = binary categorical

# STEP 3: SUMMARY STATISTICS
summary(match_data)
summary(player_data)

# Match statistics
match_data %>%
  summarise(
    mean_goals_scored = mean(goals_scored, na.rm = TRUE),
    sd_goals_scored = sd(goals_scored, na.rm = TRUE),
    mean_goals_conceded = mean(goals_conceded, na.rm = TRUE),
    sd_goals_conceded = sd(goals_conceded, na.rm = TRUE),
    mean_opponent_rank = mean(opponent_rank, na.rm = TRUE)
  )

# Compare home and away matches
match_data %>%
  group_by(home_away) %>%
  summarise(
    number_of_matches = n(),
    average_goals_scored = mean(goals_scored, na.rm = TRUE),
    average_goals_conceded = mean(goals_conceded, na.rm = TRUE),
    .groups = "drop"
  )

# Player statistics
player_data %>%
  summarise(
    mean_age = mean(age, na.rm = TRUE),
    sd_age = sd(age, na.rm = TRUE),
    min_age = min(age, na.rm = TRUE),
    max_age = max(age, na.rm = TRUE),
    mean_minutes = mean(minutes_played, na.rm = TRUE),
    sd_minutes = sd(minutes_played, na.rm = TRUE),
    mean_bmi = mean(bmi, na.rm = TRUE),
    sd_bmi = sd(bmi, na.rm = TRUE),
    mean_previous_injuries = mean(prev_injuries, na.rm = TRUE)
  )

# Count players by position and team
table(player_data$position)
table(player_data$team)

# Count injured and non-injured players
table(player_data$injured)

# Injury rates by position
injury_by_position <- player_data %>%
  group_by(position) %>%
  summarise(
    total_players = n(),
    injured_players = sum(injured == "Yes", na.rm = TRUE),
    injury_rate = mean(injured == "Yes", na.rm = TRUE),
    .groups = "drop"
  )
injury_by_position
write.csv(injury_by_position, "outputs/week02/sufia_injury_by_position.csv", row.names = FALSE)

# STEP 4: MATCH DATA PLOTS
# Plot 1: Goals scored at home and away
plot1 <- ggplot(match_data, aes(x = home_away, y = goals_scored)) +
  geom_boxplot(fill = "skyblue") +
  labs(
    title = "Goals Scored at Home and Away",
    x = "Match Location",
    y = "Goals Scored"
  ) +
  theme_minimal()
ggsave("outputs/week02/sufia_goals_home_away.png", plot1, width = 7, height = 5, dpi = 120)

# Plot 2: Distribution of goals scored
plot2 <- ggplot(match_data, aes(x = goals_scored)) +
  geom_histogram(
    binwidth = 1,
    fill = "steelblue",
    color = "white"
  ) +
  scale_x_continuous(breaks = 0:8) +
  labs(
    title = "Distribution of Goals Scored",
    x = "Goals Scored",
    y = "Frequency"
  ) +
  theme_minimal()
ggsave("outputs/week02/sufia_goals_histogram.png", plot2, width = 7, height = 5, dpi = 120)

# Plot 3: Goals scored versus opponent rank
plot3 <- ggplot(match_data,
                aes(x = opponent_rank, y = goals_scored,
                    color = home_away)) +
  geom_point(size = 3) +
  geom_smooth(method = "lm", se = FALSE) +
  labs(
    title = "Goals Scored vs Opponent Rank",
    x = "Opponent Rank",
    y = "Goals Scored",
    color = "Match Location"
  ) +
  theme_minimal()
ggsave("outputs/week02/sufia_goals_vs_rank.png", plot3, width = 7, height = 5, dpi = 120)

# STEP 5: PLAYER DATA PLOTS
# Plot 4: Distribution of player ages
plot4 <- ggplot(player_data, aes(x = age)) +
  geom_histogram(
    binwidth = 2,
    fill = "darkseagreen",
    color = "white"
  ) +
  labs(
    title = "Distribution of Player Ages",
    x = "Age",
    y = "Number of Players"
  ) +
  theme_minimal()
ggsave("outputs/week02/sufia_age_histogram.png", plot4, width = 7, height = 5, dpi = 120)

# Plot 5: BMI by playing position
plot5 <- ggplot(player_data, aes(x = position, y = bmi)) +
  geom_boxplot(fill = "orange") +
  labs(
    title = "BMI by Playing Position",
    x = "Position",
    y = "BMI"
  ) +
  theme_minimal()
ggsave("outputs/week02/sufia_bmi_by_position.png", plot5, width = 7, height = 5, dpi = 120)

# Plot 6: Minutes played versus previous injuries
plot6 <- ggplot(player_data,
                aes(x = prev_injuries, y = minutes_played)) +
  geom_point(alpha = 0.6, color = "purple") +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(
    title = "Minutes Played vs Previous Injuries",
    x = "Previous Injuries",
    y = "Minutes Played"
  ) +
  theme_minimal()
ggsave("outputs/week02/sufia_minutes_vs_prev_injuries.png", plot6, width = 7, height = 5, dpi = 120)

# STEP 6: SIMPLE LINEAR REGRESSION (the line in plot 6)
model1 <- lm(minutes_played ~ prev_injuries, data = player_data)
summary(model1)
confint(model1)

# Check regression assumptions for model 1
png("outputs/week02/sufia_model1_diagnostics.png", width = 1000, height = 900, res = 120)
par(mfrow = c(2, 2))
plot(model1)
dev.off()

# STEP 7: MULTIPLE LINEAR REGRESSION
model2 <- lm(
  minutes_played ~ age + position + training_load +
    prev_injuries + bmi,
  data = player_data
)

summary(model2)
confint(model2)

# Check regression assumptions for model 2
png("outputs/week02/sufia_model2_diagnostics.png", width = 1000, height = 900, res = 120)
par(mfrow = c(2, 2))
plot(model2)
dev.off()

# STEP 8: LINEAR REGRESSION FOR MATCH DATA
model_match <- lm(
  goals_scored ~ opponent_rank + home_away,
  data = match_data
)

summary(model_match)
confint(model_match)

# STEP 9: SAVE RESULTS
write.csv(as.data.frame(coef(summary(model1))),
          "outputs/week02/sufia_model1_coefficients.csv")
write.csv(as.data.frame(coef(summary(model2))),
          "outputs/week02/sufia_model2_coefficients.csv")
write.csv(as.data.frame(coef(summary(model_match))),
          "outputs/week02/sufia_match_model_coefficients.csv")

# Overview
# 620 players in 24 teams and 46 Ashford matches; no missing values.
# Previous injuries alone don't explain minutes played (model 1: slope about -1, p = 0.98).
# Model 2 explains about 28% of the variation in minutes (R squared 0.28).
# Position matters most: GKs play the most minutes, forwards the fewest.
# Minutes rise steadily with training load (mean about 2110 at level 1 to 2800 at level 5).
# Age, previous injuries and BMI show no clear effect once the others are included.
# training_load is an ordered factor, so R reports it as .L, .Q, .C, ^4 (polynomial) terms;
# the significant .L term is the steady rise.
# Ashford score more at home (+0.87 goals) and against weaker opponents (+0.07 per place).
# Goals are counts, so a Poisson model suits them better (week 3 onwards).
