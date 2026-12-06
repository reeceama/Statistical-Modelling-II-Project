# Week 02 — Exploration and normal linear regression
# Rough exploratory work: Saema
# Keep everything; move good work into week02_final.R.
# Save outputs to outputs/week02/ with your name in the file name.

source("code/setup.R")


# Create the output folder if it does not already exist.
dir.create("outputs/week02", recursive = TRUE, showWarnings = FALSE)


# 2. EXPLORE THE DATA


# Number of rows and columns
dim(player_data)
dim(match_data)


# Variable names
names(player_data)
names(match_data)


# First six rows
head(player_data)
head(match_data)


# Structure and variable types
str(player_data)
str(match_data)


# Summary statistics
summary(player_data)
summary(match_data)


# 3. CHECK FOR MISSING VALUES


colSums(is.na(player_data))
colSums(is.na(match_data))


# 4. CLASSIFY CATEGORICAL VARIABLES


player_data$team <- as.factor(player_data$team)

player_data$position <- factor(
  player_data$position,
  levels = c("GK", "DEF", "MID", "FWD")
)

match_data$home_away <- as.factor(match_data$home_away)


# Frequency of each playing position
table(player_data$position)


# Number of players per team
table(player_data$team)


# Number of injured and non-injured players
table(player_data$injured)


# Proportion of players injured
prop.table(table(player_data$injured))


# 5. SUMMARY STATISTICS FOR NUMERICAL VARIABLES


numerical_variables <- c(
  "age",
  "minutes_played",
  "training_load",
  "prev_injuries",
  "bmi"
)


# Means
sapply(player_data[numerical_variables], mean)


# Medians
sapply(player_data[numerical_variables], median)


# Standard deviations
sapply(player_data[numerical_variables], sd)


# Minimum and maximum
sapply(player_data[numerical_variables], min)
sapply(player_data[numerical_variables], max)


# 6. HISTOGRAM: AGE


hist(
  player_data$age,
  main = "Distribution of Player Age",
  xlab = "Age (years)",
  ylab = "Number of Players",
  col = "lightblue",
  border = "white"
)

dev.copy(
  png,
  "outputs/week02/saema_player_age_histogram.png",
  width = 900,
  height = 600,
  res = 120
)
dev.off()


# 7. HISTOGRAM: MINUTES PLAYED


hist(
  player_data$minutes_played,
  main = "Distribution of Minutes Played",
  xlab = "Minutes Played",
  ylab = "Number of Players",
  col = "lightgreen",
  border = "white"
)

dev.copy(
  png,
  "outputs/week02/saema_minutes_played_histogram.png",
  width = 900,
  height = 600,
  res = 120
)
dev.off()


# 8. BOXPLOT: MINUTES PLAYED BY POSITION


boxplot(
  minutes_played ~ position,
  data = player_data,
  main = "Minutes Played by Position",
  xlab = "Playing Position",
  ylab = "Minutes Played",
  col = "lightblue"
)

dev.copy(
  png,
  "outputs/week02/saema_minutes_by_position_boxplot.png",
  width = 900,
  height = 600,
  res = 120
)
dev.off()


# 9. SCATTERPLOT: AGE AND MINUTES PLAYED


plot(
  player_data$age,
  player_data$minutes_played,
  main = "Age vs Minutes Played",
  xlab = "Age (years)",
  ylab = "Minutes Played",
  pch = 19,
  col = "steelblue"
)


# Add a linear trend line
abline(
  lm(minutes_played ~ age, data = player_data),
  col = "red",
  lwd = 2
)

dev.copy(
  png,
  "outputs/week02/saema_age_vs_minutes_scatterplot.png",
  width = 900,
  height = 600,
  res = 120
)
dev.off()


# 10. EXPLORE THE MATCH DATA


# Summary of match variables
summary(match_data)


# Number of home and away matches
table(match_data$home_away)


# Average goals scored and conceded at home and away
aggregate(
  cbind(goals_scored, goals_conceded) ~ home_away,
  data = match_data,
  FUN = mean
)


# Histogram of goals scored
hist(
  match_data$goals_scored,
  main = "Goals Scored by Ashford United",
  xlab = "Goals Scored",
  ylab = "Number of Matches",
  col = "lightblue"
)

dev.copy(
  png,
  "outputs/week02/saema_goals_scored_histogram.png",
  width = 900,
  height = 600,
  res = 120
)
dev.off()


# 11. NORMAL LINEAR REGRESSION


# Research question:
# How are age, training load, previous injuries,
# and playing position associated with minutes played?


model <- lm(
  minutes_played ~ age + training_load +
    prev_injuries + position,
  data = player_data
)


# Full regression results
summary(model)


# 12. CONFIDENCE INTERVALS FOR COEFFICIENTS


confint(model)


# 13. DIAGNOSTIC PLOTS


# Check linear regression assumptions
par(mfrow = c(2, 2))
plot(model)

dev.copy(
  png,
  "outputs/week02/saema_regression_diagnostic_plots.png",
  width = 900,
  height = 600,
  res = 120
)
dev.off()


# Return to one plot per screen
par(mfrow = c(1, 1))





