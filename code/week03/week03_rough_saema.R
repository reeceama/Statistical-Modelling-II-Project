# ============================================================
# WEEK 03 — INTRODUCTION TO GLMs
# Rough exploratory work: Saema
# Keep everything; move good work into week03_final.R.
# Save outputs to outputs/week03/ with your name in the file name.
# ============================================================

# 1. LOAD REQUIRED LIBRARIES

library(ggplot2)
library(dplyr)
library(tidyr)


# 2. LOAD THE DATASETS

players <- read.csv("data/league_players.csv")
matches <- read.csv("data/ashford_matches.csv")

# Create the output folder if it does not already exist.

dir.create("outputs/week03",
           recursive = TRUE,
           showWarnings = FALSE)


# 3. PREPARE THE DATA

players <- players %>%
  mutate(
    team = as.factor(team),
    position = as.factor(position),
    training_load = ordered(training_load, levels = 1:5)
  )

# Convert injury status safely to 0/1.
# Supports numeric/logical values and common labels.
# If the labels are different, the script stops rather than
# silently calculating an incorrect injury rate.

injury_values <- tolower(trimws(as.character(players$injured)))

if (is.numeric(players$injured) || is.logical(players$injured)) {
  players$injured_binary <- as.integer(players$injured)
} else if (all(is.na(injury_values) |
               injury_values %in% c("0", "1", "true", "false",
                                     "yes", "no"))) {
  players$injured_binary <- dplyr::case_when(
    injury_values %in% c("1", "true", "yes") ~ 1L,
    injury_values %in% c("0", "false", "no") ~ 0L,
    TRUE ~ NA_integer_
  )
} else {
  stop("Unrecognised injured labels. Check with table(players$injured, useNA = 'ifany') before continuing.")
}

if (any(!is.na(players$injured_binary) &
        !players$injured_binary %in% c(0L, 1L))) {
  stop("The injured variable must contain only 0/1 or TRUE/FALSE values.")
}

matches <- matches %>%
  mutate(
    home_away = factor(home_away, levels = c("Away", "Home"))
  )


# 4. EXPLORE THE DATA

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


# 5. CHECK FOR MISSING VALUES

colSums(is.na(players))
colSums(is.na(matches))


# 6. GROUPING PLAYERS BY TEAM

# Summarise player outcomes by team.

team_summary <- players %>%
  group_by(team) %>%
  summarise(
    n_players = n(),
    injured_count = sum(injured_binary, na.rm = TRUE),
    injury_rate = mean(injured_binary, na.rm = TRUE),
    mean_minutes = mean(minutes_played, na.rm = TRUE),
    sd_minutes = sd(minutes_played, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(desc(injury_rate))

# Display team summary
print(team_summary)

# Save team summary
write.csv(
  team_summary,
  "outputs/week03/saema_team_summary.csv",
  row.names = FALSE
)


# 7. INJURY RATE BY TEAM

p1 <- ggplot(
  team_summary,
  aes(x = reorder(team, injury_rate), y = injury_rate)
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Injury Rate by Team",
    x = "Team",
    y = "Proportion Injured"
  )

print(p1)

# Save plot
ggsave(
  "outputs/week03/saema_injury_rate_by_team.png",
  plot = p1,
  width = 9,
  height = 6,
  dpi = 300
)


# 8. MEAN MINUTES PLAYED BY TEAM

p2 <- ggplot(
  team_summary,
  aes(x = reorder(team, mean_minutes), y = mean_minutes)
) +
  geom_col() +
  coord_flip() +
  labs(
    title = "Mean Minutes Played by Team",
    x = "Team",
    y = "Mean Minutes Played"
  )

print(p2)

# Save plot
ggsave(
  "outputs/week03/saema_mean_minutes_by_team.png",
  plot = p2,
  width = 9,
  height = 6,
  dpi = 300
)


# 9. MINUTES PLAYED WITHIN EACH TEAM

p3 <- ggplot(
  players,
  aes(x = team, y = minutes_played)
) +
  geom_boxplot() +
  coord_flip() +
  labs(
    title = "Minutes Played Within Each Team",
    x = "Team",
    y = "Minutes Played"
  )

print(p3)

# Save plot
ggsave(
  "outputs/week03/saema_minutes_by_team_boxplot.png",
  plot = p3,
  width = 9,
  height = 6,
  dpi = 300
)


# 10. FINAL CHECKS

# Display team summary
print(team_summary)

# Check saved output files
list.files("outputs/week03")


# 11. LOAD PROJECT SETUP

source("code/setup.R")
