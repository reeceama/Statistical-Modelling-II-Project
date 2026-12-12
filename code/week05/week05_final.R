# Week 05 — Residuals and diagnostics
# Shared final code. Add good work from your rough work file at the bottom under:
# # ---- Name: what it does ----

source("code/setup.R")
library(ggplot2)

# Every output from this file is saved in outputs/week05/final, separate from the rough work outputs.
dir.create("outputs/week05/final", showWarnings = FALSE, recursive = TRUE)

# The two models checked this week: the final minutes played model from week 2 and the final injury model from week 4.
linear_model <- lm(minutes_played ~ training_load + position, data = player_data)
logistic_model <- glm(injured ~ age + training_load + prev_injuries, data = player_data, family = binomial(link = "logit"))


# ---- Saema: 1. residual plots for the minutes played model ----

# ----- 1.1 Standard diagnostic plots -----

# The four standard lm plots: residuals vs fitted, normal Q-Q, scale-location and residuals vs leverage.
png("outputs/week05/final/saema_linear_model_four_diagnostic_plots.png", width = 1800, height = 1400, res = 200)
par(mfrow = c(2, 2))
plot(linear_model)
dev.off()


# ----- 1.2 Residuals vs fitted -----

diagnostics <- data.frame(
  fitted = fitted(linear_model),
  residual = residuals(linear_model),
  standardised_residual = rstandard(linear_model)
)
write.csv(diagnostics, "outputs/week05/final/saema_residual_diagnostics_data.csv", row.names = FALSE)

# The fitted values form 20 vertical bands, one for each position at each training load level.
# The smooth line stays close to 0, so there's no sign of curvature, and the spread is similar across fitted values.
# Residual SDs by position range from 522 (GK) to 643 (MID), the mild unequal variance found in week 2.
residual_plot <- ggplot(diagnostics, aes(x = fitted, y = residual)) +
  geom_point(alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  geom_smooth(se = FALSE) +
  labs(title = "Residuals versus fitted values", x = "Fitted minutes played", y = "Residual")
ggsave("outputs/week05/final/saema_residuals_vs_fitted.png", residual_plot, width = 8, height = 6, dpi = 300)


# ----- 1.3 Normal Q-Q plot -----

# The points follow the line closely, so the residuals are close to normal (Shapiro-Wilk p = 0.51).
qq_plot <- ggplot(diagnostics, aes(sample = standardised_residual)) +
  stat_qq() +
  stat_qq_line() +
  labs(title = "Normal Q-Q plot of standardised residuals")
ggsave("outputs/week05/final/saema_normal_qq_plot.png", qq_plot, width = 8, height = 6, dpi = 300)


# ----- 1.4 Large standardised residuals -----

# 25 players (4%) have standardised residuals beyond ±2, about the 5% expected, and none are beyond ±3,
# so the saved table of residuals beyond ±3 is empty. The largest are -2.86 and 2.59.
sum(abs(diagnostics$standardised_residual) > 2)
large_residual_rows <- which(abs(diagnostics$standardised_residual) > 3)
large_residual_rows
flagged_residuals <- data.frame(row_number = large_residual_rows, diagnostics[large_residual_rows, ])
write.csv(flagged_residuals, "outputs/week05/final/saema_large_standardised_residuals.csv", row.names = FALSE)
