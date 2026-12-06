# ============================================================
# WEEK 05 — Residuals and diagnostics
# Rough exploratory work: Saema
# Keep everything; move good work into week05_final.R.
# Save outputs to outputs/week05/ with your name in the file name.
# ============================================================


# 1. LOAD SETUP

source("code/setup.R")


# 2. LOAD REQUIRED LIBRARIES

library(ggplot2)
library(dplyr)
library(tidyr)


# 3. CREATE OUTPUT FOLDER

dir.create(
  "outputs/week05",
  recursive = TRUE,
  showWarnings = FALSE
)


# 4. LINEAR-MODEL RESIDUAL DIAGNOSTICS

# Aim: produce diagnostic plots for the Week 2 final linear model.
# Use exactly the formula selected by the group in Week 2.
# Training load remains numeric.

linear_final <- lm(
  minutes_played ~ age + training_load + prev_injuries + position,
  data = player_data
)


# Display regression results

summary(linear_final)


# 5. FOUR STANDARD DIAGNOSTIC PLOTS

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


# 6. RESIDUAL-VERSUS-FITTED PLOT

diagnostics <- data.frame(
  fitted = fitted(linear_final),
  residual = residuals(linear_final),
  standardised_residual = rstandard(linear_final)
)


residual_plot <- ggplot(
  diagnostics,
  aes(x = fitted, y = residual)
) +
  geom_point(alpha = 0.6) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed"
  ) +
  geom_smooth(se = FALSE) +
  labs(
    title = "Residuals versus fitted values",
    x = "Fitted minutes played",
    y = "Residual"
  )


# Display plot

print(residual_plot)


# Save plot

ggsave(
  filename = "outputs/week05/saema_residuals_vs_fitted.png",
  plot = residual_plot,
  width = 8,
  height = 6,
  dpi = 300
)


# 7. NORMAL Q-Q PLOT

qq_plot <- ggplot(
  diagnostics,
  aes(sample = standardised_residual)
) +
  stat_qq() +
  stat_qq_line() +
  labs(
    title = "Normal Q-Q plot of standardised residuals"
  )


# Display plot

print(qq_plot)


# Save plot

ggsave(
  filename = "outputs/week05/saema_normal_qq_plot.png",
  plot = qq_plot,
  width = 8,
  height = 6,
  dpi = 300
)


# 8. IDENTIFY LARGE STANDARDISED RESIDUALS

# Flag unusually large standardised residuals for investigation.

large_residual_rows <- which(
  abs(diagnostics$standardised_residual) > 3
)


# Display flagged row numbers

print(large_residual_rows)


# 9. SAVE FLAGGED RESIDUALS

flagged_residuals <- diagnostics[
  large_residual_rows,
  ,
  drop = FALSE
]

flagged_residuals$row_number <- large_residual_rows


write.csv(
  flagged_residuals,
  "outputs/week05/saema_large_standardised_residuals.csv",
  row.names = FALSE
)


# 10. SAVE COMPLETE DIAGNOSTIC DATA

write.csv(
  diagnostics,
  "outputs/week05/saema_residual_diagnostics_data.csv",
  row.names = FALSE
)


# 11. REPORT POINT

# Look for curvature (possible non-linearity), a funnel shape
# (non-constant variance), departures from the Q-Q line
# (non-normal residuals), and observations with unusually
# large residuals.
#
# Explain what the plots show; do not claim assumptions
# hold automatically.




