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




# ---- Sufia: 2. residuals for the injury model ----

# ----- 2.1 Deviance and Pearson residuals -----

# Fitted injury probabilities range from 3% to 69%, with a median of 15%.
fitted_p <- fitted(logistic_model)
summary(fitted_p)

# The sum of squared deviance residuals is the residual deviance (539.3), and of Pearson residuals the Pearson statistic (656.0).
# 26 deviance and 50 Pearson residuals are beyond ±2.
dev_res <- residuals(logistic_model, type = "deviance")
pear_res <- residuals(logistic_model, type = "pearson")
sum(dev_res^2)
sum(pear_res^2)
sum(abs(dev_res) > 2)
sum(abs(pear_res) > 2)

# The residuals form two bands, injured players above and uninjured below, which is normal for a binary response.
# The large positive residuals are injured players the model gave a low risk to.
png("outputs/week05/final/sufia_logistic_residuals.png", width = 1100, height = 550, res = 120)
par(mfrow = c(1, 2))
plot(fitted_p, dev_res, col = ifelse(player_data$injured == 1, "red", "grey40"), pch = 16, cex = 0.7,
     xlab = "Fitted probability of injury", ylab = "Deviance residual", main = "Deviance residuals")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2))
plot(fitted_p, pear_res, col = ifelse(player_data$injured == 1, "red", "grey40"), pch = 16, cex = 0.7,
     xlab = "Fitted probability of injury", ylab = "Pearson residual", main = "Pearson residuals")
abline(h = c(-2, 0, 2), lty = c(2, 1, 2))
legend("topright", legend = c("Injured", "Not injured"), col = c("red", "grey40"), pch = 16, cex = 0.7, bty = "n")
dev.off()


# ----- 2.2 Binned residual plot -----

# Single 0/1 residuals are hard to read, so players are put into 20 bins of 31 by fitted risk,
# and each bin's average residual (observed minus fitted) is plotted with a band of ±2 standard errors.
# About 95% of bins should fall inside the band if the model fits.
raw_res <- player_data$injured - fitted_p
bin <- cut(rank(fitted_p, ties.method = "first"), breaks = 20, labels = FALSE)
binned <- data.frame(
  n = as.numeric(tapply(raw_res, bin, length)),
  mean_fitted = as.numeric(tapply(fitted_p, bin, mean)),
  observed = as.numeric(tapply(player_data$injured, bin, mean)),
  mean_resid = as.numeric(tapply(raw_res, bin, mean))
)
binned$se_band <- 2 * sqrt(as.numeric(tapply(fitted_p * (1 - fitted_p), bin, sum))) / binned$n
round(binned, 3)
write.csv(round(binned, 3), "outputs/week05/final/sufia_binned_residuals.csv", row.names = FALSE)

# 1 of the 20 bins is outside the band, about the 1 expected by chance. It's the lowest risk bin,
# where 13% were injured against 4.5% predicted, the same underprediction found in week 4.
sum(abs(binned$mean_resid) > binned$se_band)

png("outputs/week05/final/sufia_binned_residual_plot.png", width = 900, height = 600, res = 120)
plot(binned$mean_fitted, binned$mean_resid, pch = 16, ylim = range(c(-binned$se_band, binned$se_band, binned$mean_resid)),
     xlab = "Average fitted probability (bin)", ylab = "Average residual (bin)", main = "Binned residual plot: injury model")
lines(binned$mean_fitted, binned$se_band, lty = 2, col = "grey40")
lines(binned$mean_fitted, -binned$se_band, lty = 2, col = "grey40")
abline(h = 0)
dev.off()


# ----- 2.3 Binned residuals by predictor -----

# The same idea against each predictor, in 10 bins. A pattern here would suggest the predictor needs a different form.
# 1 of 10 bins is outside the band for age and for training load, and none for previous injuries, so no predictor shows a clear pattern.
binned_by <- function(x, label) {
  b <- cut(rank(x, ties.method = "first"), breaks = 10, labels = FALSE)
  mx <- tapply(x, b, mean)
  mr <- tapply(raw_res, b, mean)
  band <- 2 * sqrt(tapply(fitted_p * (1 - fitted_p), b, sum)) / tapply(raw_res, b, length)
  plot(mx, mr, pch = 16, ylim = range(c(-band, band, mr)), xlab = label, ylab = "Average residual", main = label)
  lines(mx, band, lty = 2, col = "grey40")
  lines(mx, -band, lty = 2, col = "grey40")
  abline(h = 0)
  sum(abs(mr) > band)
}
png("outputs/week05/final/sufia_binned_residuals_by_predictor.png", width = 1200, height = 450, res = 120)
par(mfrow = c(1, 3))
outside <- c(age = binned_by(player_data$age, "Age"),
             training_load = binned_by(player_data$training_load, "Training load"),
             prev_injuries = binned_by(player_data$prev_injuries, "Previous injuries"))
dev.off()
outside


# ----- 2.4 Grouped goodness of fit -----

# Observed and expected injuries in 10 groups of 62 players by fitted risk, as in week 4.
# The statistic is 17.3 on 8 df (p = 0.027). Week 4 found p = 0.061 with groups cut at quantiles of fitted risk,
# so the result depends on how players are grouped. Week 10 checks this at several numbers of groups.
# Both groupings show the model underpredicting in the lowest risk group (8 injuries against 3.2 expected) and the highest (34 against 28.8).
dec <- cut(rank(fitted_p, ties.method = "first"), breaks = 10, labels = FALSE)
hl_table <- data.frame(
  n = as.numeric(tapply(player_data$injured, dec, length)),
  observed = as.numeric(tapply(player_data$injured, dec, sum)),
  expected = as.numeric(tapply(fitted_p, dec, sum))
)
round(hl_table, 2)
hl_stat <- sum((hl_table$observed - hl_table$expected)^2 / (hl_table$expected * (1 - hl_table$expected / hl_table$n)))
hl_stat
pchisq(hl_stat, df = 8, lower.tail = FALSE)


# ---- Summer: 3. leverage and Cook's distance ----

# Leverage measures how unusual a player's predictor values are, and Cook's distance how much the fitted model
# changes if that player is removed. The cut-offs 2p/n for leverage and 4/n for Cook's distance are screening
# guides for players to look at, not rules for removing them.
n_players <- nrow(player_data)

# ----- 3.1 Injury model -----

logistic_leverage <- hatvalues(logistic_model)
logistic_cooks <- cooks.distance(logistic_model)
summary(logistic_leverage)
summary(logistic_cooks)

# 54 players have leverage above 2p/n and 51 have Cook's distance above 4/n.
sum(logistic_leverage > 2 * length(coef(logistic_model)) / n_players)
sum(logistic_cooks > 4 / n_players)

logistic_influence <- data.frame(player_row = 1:n_players, leverage = logistic_leverage, cooks_distance = logistic_cooks)
head(logistic_influence[order(-logistic_influence$cooks_distance), ], 5)
write.csv(logistic_influence, "outputs/week05/final/summer_logistic_influence.csv", row.names = FALSE)


# ----- 3.2 Minutes played model -----

linear_leverage <- hatvalues(linear_model)
linear_cooks <- cooks.distance(linear_model)
summary(linear_leverage)
summary(linear_cooks)

# 62 players have leverage above 2p/n and 28 have Cook's distance above 4/n.
sum(linear_leverage > 2 * length(coef(linear_model)) / n_players)
sum(linear_cooks > 4 / n_players)

linear_influence <- data.frame(player_row = 1:n_players, leverage = linear_leverage, cooks_distance = linear_cooks)
head(linear_influence[order(-linear_influence$cooks_distance), ], 5)
write.csv(linear_influence, "outputs/week05/final/summer_linear_influence.csv", row.names = FALSE)


# ----- 3.3 Cook's distance plots -----

png("outputs/week05/final/summer_logistic_cooks.png", width = 1200, height = 800, res = 120)
plot(logistic_cooks, type = "h", col = "steelblue", main = "Cook's Distance - Logistic Regression",
     xlab = "Observation Index", ylab = "Cook's Distance")
abline(h = 4 / n_players, col = "red", lty = 2)
dev.off()

png("outputs/week05/final/summer_linear_cooks.png", width = 1200, height = 800, res = 120)
plot(linear_cooks, type = "h", col = "steelblue", main = "Cook's Distance - Linear Regression",
     xlab = "Observation Index", ylab = "Cook's Distance")
abline(h = 4 / n_players, col = "red", lty = 2)
dev.off()

# The five most influential players are rows 531, 43, 297, 466 and 40 in the minutes model,
# and rows 238, 281, 546, 169 and 101 in the injury model, with no overlap.
# The models have different responses and predictors, so different players influence them.
# Section 4 looks at who these players are, and section 5 checks whether removing them changes the conclusions.
