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
