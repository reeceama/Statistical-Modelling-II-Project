
# ============================================================
# WEEK 04 — Binomial regression
# Rough exploratory work: Saema
# Keep everything; move good work into week04_final.R.
# Save outputs to outputs/week04/ with your name in the file name.
# ============================================================


# 1. LOAD SETUP

source("code/setup.R")


# 2. LOAD REQUIRED LIBRARIES

library(ggplot2)
library(dplyr)
library(tidyr)


# Run this script with the project root as the working directory.


# 3. CREATE OUTPUT FOLDER

dir.create(
  "outputs/week04",
  recursive = TRUE,
  showWarnings = FALSE
)


# 4. PREPARE THE DATA

# Keep position as a categorical variable.
# Training load must remain numeric.

player_data$position <- factor(player_data$position)


# Ensure the binomial response is coded as 0/1.

injury_values <- tolower(
  trimws(as.character(player_data$injured))
)

if (all(is.na(injury_values) |
        injury_values %in% c("0", "1", "true", "false", "yes", "no"))) {

  player_data$injured <- dplyr::case_when(
    injury_values %in% c("1", "true", "yes") ~ 1L,
    injury_values %in% c("0", "false", "no") ~ 0L,
    TRUE ~ NA_integer_
  )

} else {

  stop(
    "Unrecognised values in injured. Check with ",
    "table(player_data$injured, useNA = 'ifany') before continuing."
  )
}


if (any(!is.na(player_data$injured) &
        !player_data$injured %in% c(0L, 1L))) {

  stop("The injured variable must contain only 0/1 values.")

}


# 5. FITTED INJURY PROBABILITIES

# Aim: plot predicted injury risk across training load and position.
# This section fits a working full logistic model so the plot can be produced.
# If the group supplies a selected Week 4 model, replace injury_model
# with that agreed model and use the same predictor names.


injury_model <- glm(
  injured ~ age + training_load + prev_injuries + bmi + position,
  family = binomial(link = "logit"),
  data = player_data
)


# Display regression results

summary(injury_model)


# 6. CREATE PREDICTION GRID

# Vary training load and position, holding other numeric
# predictors at their sample means.
# Training load remains numeric.

new_data <- expand.grid(
  training_load = sort(unique(
    player_data$training_load[!is.na(player_data$training_load)]
  )),
  position = levels(player_data$position),
  age = mean(player_data$age, na.rm = TRUE),
  prev_injuries = mean(player_data$prev_injuries, na.rm = TRUE),
  bmi = mean(player_data$bmi, na.rm = TRUE)
)


# Ensure position is a factor with the same levels as the original data.

new_data$position <- factor(
  new_data$position,
  levels = levels(player_data$position)
)


# 7. CALCULATE FITTED PROBABILITIES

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

new_data$probability <- plogis(
  new_data$linear_predictor
)

new_data$lower_95 <- plogis(
  new_data$linear_predictor - 1.96 * new_data$se
)

new_data$upper_95 <- plogis(
  new_data$linear_predictor + 1.96 * new_data$se
)


# Display prediction table

print(new_data)


# 8. SAVE PREDICTION TABLE

write.csv(
  new_data,
  "outputs/week04/saema_fitted_injury_probabilities.csv",
  row.names = FALSE
)


# 9. PLOT FITTED INJURY PROBABILITIES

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


# Display plot

print(injury_probability_plot)


# 10. SAVE PLOT

ggsave(
  filename = "outputs/week04/saema_predicted_injury_probability_by_training_load_position.png",
  plot = injury_probability_plot,
  width = 9,
  height = 6,
  dpi = 300
)


# 11. REPORT POINT

# Describe how fitted risk changes with training load and whether the pattern
# differs by position. These are model-based predictions, not raw injury rates.



