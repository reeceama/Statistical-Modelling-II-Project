# Week 02 — Exploration and normal linear regression
# Rough exploratory work: Saema
# Keep everything; move good work into week02_final.R.
# Save outputs to outputs/week02/ with your name in the file name.


players <- read.csv("data/league_players.csv")
matches <- read.csv("data/ashford_matches.csv")

# Create the output folder if it does not already exist.
dir.create("outputs/week02", recursive = TRUE, showWarnings = FALSE)




# 2. EXPLORE THE DATA


# Number of rows and columns
dim(players)
dim(matches)


# Variable names
names(players)
names(matches)


# First six rows
head(players)
head(matches)


# Structure and variable types
str(players)
str(matches)


# Summary statistics
summary(players)
summary(matches)




# 3. CHECK FOR MISSING VALUES


colSums(is.na(players))
colSums(is.na(matches))




# 4. CLASSIFY CATEGORICAL VARIABLES


players$team <- as.factor(players$team)
players$position <- factor(
 players$position,
 levels = c("GK", "DEF", "MID", "FWD")
)


matches$home_away <- as.factor(matches$home_away)


# Frequency of each playing position
table(players$position)


# Number of players per team
table(players$team)


# Number of injured and non-injured players
table(players$injured)


# Proportion of players injured
prop.table(table(players$injured))




# 5. SUMMARY STATISTICS FOR NUMERICAL VARIABLES


numerical_variables <- c(
 "age",
 "minutes_played",
 "training_load",
 "prev_injuries",
 "bmi"
)


# Means
sapply(players[numerical_variables], mean)


# Medians
sapply(players[numerical_variables], median)


# Standard deviations
sapply(players[numerical_variables], sd)


# Minimum and maximum
sapply(players[numerical_variables], min)
sapply(players[numerical_variables], max)




# 6. HISTOGRAM: AGE


hist(
 players$age,
 main = "Distribution of Player Age",
 xlab = "Age (years)",
 ylab = "Number of Players",
 col = "lightblue",
 border = "white"
)
dev.copy(png, "outputs/week02/saema_player_age_histogram.png",
         width = 900, height = 600, res = 120)
dev.off()




# 7. HISTOGRAM: MINUTES PLAYED


hist(
 players$minutes_played,
 main = "Distribution of Minutes Played",
 xlab = "Minutes Played",
 ylab = "Number of Players",
 col = "lightgreen",
 border = "white"
)
dev.copy(png, "outputs/week02/saema_minutes_played_histogram.png",
         width = 900, height = 600, res = 120)
dev.off()




# 8. BOXPLOT: MINUTES PLAYED BY POSITION


boxplot(
 minutes_played ~ position,
 data = players,
 main = "Minutes Played by Position",
 xlab = "Playing Position",
 ylab = "Minutes Played",
 col = "lightblue"
)
dev.copy(png, "outputs/week02/saema_minutes_by_position_boxplot.png",
         width = 900, height = 600, res = 120)
dev.off()




# 9. SCATTERPLOT: AGE AND MINUTES PLAYED


plot(
 players$age,
 players$minutes_played,
 main = "Age vs Minutes Played",
 xlab = "Age (years)",
 ylab = "Minutes Played",
 pch = 19,
 col = "steelblue"
)


# Add a linear trend line
abline(
  lm(minutes_played ~ age, data = players),
 col = "red",
 lwd = 2
)
dev.copy(png, "outputs/week02/saema_age_vs_minutes_scatterplot.png",
         width = 900, height = 600, res = 120)
dev.off()




# 10. EXPLORE THE MATCH DATA


# Summary of match variables
summary(matches)


# Number of home and away matches
table(matches$home_away)


# Average goals scored and conceded at home and away
aggregate(
  cbind(goals_scored, goals_conceded) ~ home_away,
 data = matches,
 FUN = mean
)


# Histogram of goals scored
hist(
 matches$goals_scored,
 main = "Goals Scored by Ashford United",
 xlab = "Goals Scored",
 ylab = "Number of Matches",
 col = "lightblue"
)
dev.copy(png, "outputs/week02/saema_goals_scored_histogram.png",
         width = 900, height = 600, res = 120)
dev.off()




# 11. NORMAL LINEAR REGRESSION


# Research question:
# How are age, training load, previous injuries,
# and playing position associated with minutes played?


model <- lm(
 minutes_played ~ age + training_load +
 prev_injuries + position,
 data = players
)


# Full regression results
summary(model)




# 12. CONFIDENCE INTERVALS FOR COEFFICIENTS


confint(model)




# 13. DIAGNOSTIC PLOTS


# Check linear regression assumptions
par(mfrow = c(2, 2))
plot(model)
dev.copy(png, "outputs/week02/saema_regression_diagnostic_plots.png",
         width = 900, height = 600, res = 120)
dev.off()


# Return to one plot per screen
par(mfrow = c(1, 1))




source("code/setup.R")
