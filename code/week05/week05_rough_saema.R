# Week 05 — Residuals and diagnostics
# Rough exploratory work: Saema
# Keep everything; move good work into week05_final.R.
# Save outputs to outputs/week05/ with your name in the file name.


source("code/setup.R")

library(ggplot2)
library(dplyr)
library(tidyr)

# Run this script with the project root as the working directory.
# The project root should contain the data/, code/, and outputs/ folders.

# Create the Week 05 output folder if it does not already exist.
dir.create("outputs/week05", recursive = TRUE, showWarnings = FALSE)

players <- read.csv("data/league_players.csv")
matches <- read.csv("data/ashford_matches.csv")

players <- players %>%
  mutate(
    team = factor(team),
    position = factor(position),
    training_load = ordered(training_load, levels = 1:5),
    injured = as.integer(injured)
  )

matches <- matches %>%
  mutate(home_away = factor(home_away, levels = c("Away", "Home")))

# WEEK 05 — Section 1: Linear-model residual diagnostics
# Aim: produce diagnostic plots for the Week 2 final linear model.
# IMPORTANT: use exactly the formula selected by the group in Week 2.
# The formula below is a working version; edit it if your group's final model differs.

linear_final <- lm(
  minutes_played ~ age + training_load + prev_injuries + bmi + position,
  data = players
)

summary(linear_final)

# Standard four diagnostic plots.
# Save the four-panel diagnostic figure as a PNG.
png(
  filename = "outputs/week05/saema_linear_model_four_diagnostic_plots.png",
  width = 1800,
  height = 1400,
  res = 200
)
par(mfrow = c(2, 2))
plot(linear_final)
par(mfrow = c(1, 1))
dev.off()

# Separate residual-versus-fitted plot.
diagnostics <- data.frame(
  fitted = fitted(linear_final),
  residual = residuals(linear_final),
  standardised_residual = rstandard(linear_final)
)

residual_plot <- ggplot(diagnostics, aes(x = fitted, y = residual)) +
  geom_point(alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(se = FALSE) +
  labs(
    title = "Residuals versus fitted values",
    x = "Fitted minutes played",
    y = "Residual"
  )

print(residual_plot)

ggsave(
  filename = "outputs/week05/saema_residuals_vs_fitted.png",
  plot = residual_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# Normal Q-Q plot.
qq_plot <- ggplot(diagnostics, aes(sample = standardised_residual)) +
  stat_qq() +
  stat_qq_line() +
  labs(title = "Normal Q-Q plot of standardised residuals")

print(qq_plot)

ggsave(
  filename = "outputs/week05/saema_normal_qq_plot.png",
  plot = qq_plot,
  width = 8,
  height = 6,
  dpi = 300
)

# Flag unusually large standardised residuals for investigation.
large_residual_rows <- which(
  abs(diagnostics$standardised_residual) > 3
)

print(large_residual_rows)

# Save the flagged row numbers and residual values for review.
flagged_residuals <- diagnostics[large_residual_rows, , drop = FALSE]
flagged_residuals$row_number <- large_residual_rows

write.csv(
  flagged_residuals,
  "outputs/week05/saema_large_standardised_residuals.csv",
  row.names = FALSE
)

# Save the complete diagnostic data as well.
write.csv(
  diagnostics,
  "outputs/week05/saema_residual_diagnostics_data.csv",
  row.names = FALSE
)

# Report point:
# Look for curvature (possible non-linearity), a funnel shape (non-constant
# variance), departures from the Q-Q line (non-normal residuals), and
# observations with unusually large residuals. Explain what the plots show;
# do not claim assumptions hold automatically.




