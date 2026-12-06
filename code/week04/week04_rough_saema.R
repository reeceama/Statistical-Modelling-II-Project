# Week 04 — Binomial regression
# Rough exploratory work: Saema
# Keep everything; move good work into week04_final.R.
# Save outputs to outputs/week04/ with your name in the file name.

source("code/setup.R")

library(ggplot2)
library(dplyr)
library(tidyr)

# Run this script with the project root as the working directory.
# The project root should contain the data/, code/, and outputs/ folders.

# Create the Week 04 output folder if it does not already exist.
dir.create("outputs/week04", recursive = TRUE, showWarnings = FALSE)

players <- read.csv("data/league_players.csv")
matches <- read.csv("data/ashford_matches.csv")

players <- players %>%
  mutate(
    team = factor(team),
    position = factor(position),
    training_load = ordered(training_load, levels = 1:5)
  )

# Ensure the binomial response is coded as 0/1.
injury_values <- tolower(trimws(as.character(players$injured)))

if (all(is.na(injury_values) |
        injury_values %in% c("0", "1", "true", "false", "yes", "no"))) {
  players$injured <- dplyr::case_when(
    injury_values %in% c("1", "true", "yes") ~ 1L,
    injury_values %in% c("0", "false", "no") ~ 0L,
    TRUE ~ NA_integer_
  )
} else {
  stop(
    "Unrecognised values in injured. Check with ",
    "table(players$injured, useNA = 'ifany') before continuing."
  )
}

if (any(!is.na(players$injured) &
        !players$injured %in% c(0L, 1L))) {
  stop("The injured variable must contain only 0/1 values.")
}

matches <- matches %>%
  mutate(home_away = factor(home_away, levels = c("Away", "Home")))

# WEEK 04 — Section 5: Fitted injury probabilities
# Aim: plot predicted injury risk across training load and position.
# This section fits a working full logistic model so the plot can be produced.
# If the group supplies a selected Week 4 model, replace `injury_model`
# with that agreed model and use the same predictor names.

injury_model <- glm(
  injured ~ age + training_load + prev_injuries + bmi + position,
  family = binomial(link = "logit"),
  data = players
)

summary(injury_model)

# Prediction grid: vary training load and position, holding other numeric
# predictors at their sample means.
new_data <- expand.grid(
  training_load = levels(players$training_load),
  position = levels(players$position),
  age = mean(players$age, na.rm = TRUE),
  prev_injuries = mean(players$prev_injuries, na.rm = TRUE),
  bmi = mean(players$bmi, na.rm = TRUE)
)

new_data$training_load <- ordered(
  new_data$training_load,
  levels = levels(players$training_load)
)

new_data$position <- factor(
  new_data$position,
  levels = levels(players$position)
)

# Calculate fitted probabilities and approximate 95% confidence intervals
# on the logit scale, then transform them back to probabilities.
pred <- predict(
  injury_model,
  newdata = new_data,
  type = "link",
  se.fit = TRUE
)

new_data$linear_predictor <- as.numeric(pred$fit)
new_data$se <- as.numeric(pred$se.fit)
new_data$probability <- plogis(new_data$linear_predictor)
new_data$lower_95 <- plogis(
  new_data$linear_predictor - 1.96 * new_data$se
)
new_data$upper_95 <- plogis(
  new_data$linear_predictor + 1.96 * new_data$se
)

print(new_data)

# Save the prediction table for the group report.
write.csv(
  new_data,
  "outputs/week04/saema_fitted_injury_probabilities.csv",
  row.names = FALSE
)

# Plot fitted injury probabilities.
injury_probability_plot <- ggplot(
  new_data,
  aes(
    x = training_load,
    y = probability,
    colour = position,
    group = position
  )
) +
  geom_line() +
  geom_point(size = 2) +
  geom_errorbar(
    aes(ymin = lower_95, ymax = upper_95),
    width = 0.12
  ) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    title = "Predicted injury probability by training load and position",
    x = "Training load",
    y = "Predicted probability of injury",
    colour = "Position"
  )

print(injury_probability_plot)

# Save the plot using Saema's name.
ggsave(
  filename = "outputs/week04/saema_predicted_injury_probability_by_training_load_position.png",
  plot = injury_probability_plot,
  width = 9,
  height = 6,
  dpi = 300
)
# Report point:
# Describe how fitted risk changes with training load and whether the pattern
# differs by position. These are model-based predictions, not raw injury rates.


