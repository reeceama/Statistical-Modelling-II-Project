# Week 05 — Residuals and diagnostics
#
# 1. Residual plots for the week 2 minutes played model: residuals vs fitted, normal Q-Q, large residuals, and unequal variance across positions.
# 2. Residuals for the week 4 injury model: deviance and Pearson residuals, binned residual plots and grouped fit.
# 3. Influence: leverage and Cook's distance for both models.
# 4. Unusual observations: the 8-0 match and its effect on the goals scored model, and the most influential players in each model.
# 5. Sensitivity: both models refitted without the influential players, and whether the conclusions change.
# The overall conclusion at the end summarises the findings.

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

# The points follow the line closely, so the residuals are close to normal (Shapiro-Wilk p = 0.512).
shapiro.test(diagnostics$residual)
qq_plot <- ggplot(diagnostics, aes(sample = standardised_residual)) +
  stat_qq() +
  stat_qq_line() +
  labs(title = "Normal Q-Q plot of standardised residuals")
ggsave("outputs/week05/final/saema_normal_qq_plot.png", qq_plot, width = 8, height = 6, dpi = 300)


# ----- 1.4 Large standardised residuals -----

# 25 players (4.03%) have standardised residuals beyond ±2, about the 5% expected, and none are beyond ±3,
# so the saved table of residuals beyond ±3 is empty. The largest are -2.86 and 2.59.
range(diagnostics$standardised_residual)
sum(abs(diagnostics$standardised_residual) > 2)
large_residual_rows <- which(abs(diagnostics$standardised_residual) > 3)
large_residual_rows
flagged_residuals <- data.frame(row_number = large_residual_rows, diagnostics[large_residual_rows, ])
write.csv(flagged_residuals, "outputs/week05/final/saema_large_standardised_residuals.csv", row.names = FALSE)


# ----- 1.5 Unequal variance across positions -----

# Bartlett's test compares the residual variance in the four positions.
# p = 0.171, so the differences in spread are not significant.
residual_sd_by_position <- tapply(diagnostics$residual, player_data$position, sd)
round(residual_sd_by_position)
bartlett.test(diagnostics$residual ~ player_data$position)

# As a check, the model is refitted by weighted least squares, weighting each player by 1 / (residual variance of their position).
# The estimates barely move (training load 144 to 141) and every term stays significant (p < 0.001),
# so the unequal variance does not change the conclusions and the unweighted model is kept.
position_weights <- 1 / tapply(diagnostics$residual, player_data$position, var)[as.character(player_data$position)]
weighted_model <- update(linear_model, weights = position_weights)
weighted_comparison <- data.frame(
  term = names(coef(linear_model)),
  unweighted_estimate = coef(linear_model),
  unweighted_se = coef(summary(linear_model))[, "Std. Error"],
  weighted_estimate = coef(weighted_model),
  weighted_se = coef(summary(weighted_model))[, "Std. Error"]
)
weighted_comparison[, -1] <- round(weighted_comparison[, -1], 2)
weighted_comparison
write.csv(weighted_comparison, "outputs/week05/final/saema_weighted_comparison.csv", row.names = FALSE)


# ---- Sufia: 2. residuals for the injury model ----

# ----- 2.1 Deviance and Pearson residuals -----

# Fitted injury probabilities range from 3.03% to 69.1%, with a median of 15.4%.
fitted_p <- fitted(logistic_model)
summary(fitted_p)

# The sum of squared deviance residuals is the residual deviance (539), and of Pearson residuals the Pearson statistic (656).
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
# where 12.9% were injured against 4.47% predicted, the same underprediction found in week 4.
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
# The statistic is 17.3 on 8 df (p = 0.0272). Week 4 found p = 0.0609 with groups cut at quantiles of fitted risk,
# so the result depends on how players are grouped. Week 10 checks this at several numbers of groups.
# Both groupings show the model underpredicting in the lowest risk group (8 injuries against 3.23 expected) and the highest (34 against 28.8).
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


# ---- Reece: 4. unusual observations ----

# ----- 4.1 The 8-0 match -----

# The number of matches with each number of goals scored by Ashford.
table(match_data$goals_scored)

# The 8-0 game, played at home, was against the bottom ranked team (24).
big_win <- which(match_data$goals_scored == 8)
match_data[big_win, ]

# The mean and variance of goals scored per game (1.30, 1.99).
c(mean = mean(match_data$goals_scored), variance = var(match_data$goals_scored))

# The mean and variance without the big win (1.16, 0.998).
# The mean changes a small amount when removing the 8-0 result, while the variance falls by roughly half.
c(mean = mean(match_data$goals_scored[-big_win]), variance = var(match_data$goals_scored[-big_win]))

# The Poisson model for goals scored from week 6, refitted without the 8-0 match to see how much it drives the results.
goals_model <- glm(goals_scored ~ home_away + opponent_rank, data = match_data, family = poisson(link = "log"))
goals_model_no_big_win <- update(goals_model, data = match_data[-big_win, ])

# Rate ratios with and without the 8-0 match, with likelihood ratio test p-values for each term.
# The home rate ratio falls from 2.00 to 1.71 (p = 0.00914 to 0.0576) and the opponent rank rate ratio from 1.06 to 1.03 (p = 0.00405 to 0.102).
# Both effects keep their direction but are no longer significant at 5%, so the goals scored results lean heavily on this one match.
# The match is a real result, not a data error, so it stays in the models, and this refit is reported alongside them as a sensitivity check.
big_win_comparison <- data.frame(
  term = c("home_awayHome", "opponent_rank"),
  rate_ratio_all = exp(coef(goals_model))[-1],
  p_all = drop1(goals_model, test = "Chisq")[-1, "Pr(>Chi)"],
  rate_ratio_without_8_0 = exp(coef(goals_model_no_big_win))[-1],
  p_without_8_0 = drop1(goals_model_no_big_win, test = "Chisq")[-1, "Pr(>Chi)"]
)
big_win_comparison[, -1] <- round(big_win_comparison[, -1], 3)
big_win_comparison
write.csv(big_win_comparison, "outputs/week05/final/reece_goals_without_8_0.csv", row.names = FALSE)


# ----- 4.2 Unusual players in the minutes played model -----

# Standardised residuals: 25 players beyond ±2 and none beyond ±3.
minutes_resid <- rstandard(linear_model)

# The most influential player: an Ulverton FC goalkeeper who played 1705 minutes (predicted 3420).
player_data[which.max(linear_cooks), ]

# Players with Cook's distance above 4/n, from largest to smallest, with the minutes the model predicted for them.
top_minutes <- order(-linear_cooks)[1:sum(linear_cooks > 4 / n_players)]
top_minutes_table <- data.frame(
  team = player_data$team[top_minutes],
  position = player_data$position[top_minutes],
  training_load = player_data$training_load[top_minutes],
  minutes_played = player_data$minutes_played[top_minutes],
  predicted = round(fitted(linear_model)[top_minutes]),
  residual = round(minutes_resid[top_minutes], 2),
  cooks = round(linear_cooks[top_minutes], 4)
)
top_minutes_table
write.csv(top_minutes_table, "outputs/week05/final/reece_mins_influential.csv")


# ----- 4.3 Unusual players in the injury model -----

# Players with Cook's distance above 4/n, with their predicted chance of injury. None are seriously influential, as every Cook's distance is far below 1.
# 48 of the 51 were injured despite a low predicted chance and the other 3 weren't despite a high one, so these are players the model can't explain, not errors in the data.
top_injury <- order(-logistic_cooks)[1:sum(logistic_cooks > 4 / n_players)]
top_injury_table <- data.frame(
  team = player_data$team[top_injury],
  age = player_data$age[top_injury],
  training_load = player_data$training_load[top_injury],
  prev_injuries = player_data$prev_injuries[top_injury],
  injured = player_data$injured[top_injury],
  predicted = round(fitted(logistic_model)[top_injury], 3),
  cooks = round(logistic_cooks[top_injury], 4)
)
top_injury_table
table(top_injury_table$injured)
write.csv(top_injury_table, "outputs/week05/final/reece_injury_influential.csv")

# None of the unusual observations are data errors, so all are kept in the data.
# The 8-0 match is far above Ashford's usual score, and removing it halves the variance of goals scored (1.99 to 0.998).
# Removing it also makes the home and opponent rank effects on goals scored borderline (p = 0.0576 and 0.102), so the goals results should be read with caution.
# No player is seriously influential in either model, as the largest Cook's distances are only 0.0277 and 0.0255.
# The players that stand out are mostly backup goalkeepers and players at the 3960 minute cap in the minutes model, and unexpected injuries in the injury model.


# ---- Sabrina: 5. sensitivity to the influential players ----

# ----- 5.1 Refit without the flagged players -----

# Both models are refitted without the players above the 4/n Cook's distance cut-off in section 3,
# keeping the same predictors so any change comes from removing those players.
linear_refit <- update(linear_model, data = player_data[linear_cooks <= 4 / n_players, ])
logistic_refit <- update(logistic_model, data = player_data[logistic_cooks <= 4 / n_players, ])
c(linear = nobs(linear_refit), logistic = nobs(logistic_refit))


# ----- 5.2 Compare the estimates -----

# Estimates, 95% Wald CIs and p-values before and after, and whether any effect changes direction or significance.
# Logistic results are given as odds ratios.
compare_models <- function(original, refitted, odds_ratio = FALSE) {
  crit <- function(m) if (inherits(m, "glm")) qnorm(0.975) else qt(0.975, df.residual(m))
  o <- coef(summary(original))
  r <- coef(summary(refitted))
  out <- data.frame(
    term = rownames(o),
    original_estimate = o[, 1], original_lower_95 = o[, 1] - crit(original) * o[, 2],
    original_upper_95 = o[, 1] + crit(original) * o[, 2], original_p_value = o[, 4],
    refitted_estimate = r[, 1], refitted_lower_95 = r[, 1] - crit(refitted) * r[, 2],
    refitted_upper_95 = r[, 1] + crit(refitted) * r[, 2], refitted_p_value = r[, 4],
    direction_changed = sign(o[, 1]) != sign(r[, 1]),
    significance_changed = (o[, 4] < 0.05) != (r[, 4] < 0.05),
    row.names = NULL
  )
  if (odds_ratio) {
    cols <- grep("estimate|lower|upper", names(out))
    out[cols] <- exp(out[cols])
  }
  out$percentage_change <- 100 * (out$refitted_estimate - out$original_estimate) / abs(out$original_estimate)
  out
}

# Minutes played: no effect changes direction or significance. The training load effect falls from 144 to 115 minutes
# per level (95% CI 69.7 to 160), and the position effects grow by 7.72 to 18.1%.
linear_comparison <- compare_models(linear_model, linear_refit)
linear_comparison
write.csv(linear_comparison, "outputs/week05/final/sabrina_linear_sensitivity.csv", row.names = FALSE)

# Injury: no effect changes direction or significance, but the odds ratios grow a lot:
# age 1.11 to 1.27, training load 1.38 to 2.49, and previous injuries 1.67 to 2.75.
# 48 of the 51 removed players were unexpected injuries, so removing them leaves mostly the injuries the model already explains.
logistic_comparison <- compare_models(logistic_model, logistic_refit, odds_ratio = TRUE)
logistic_comparison
write.csv(logistic_comparison, "outputs/week05/final/sabrina_logistic_sensitivity.csv", row.names = FALSE)


# ----- 5.3 Fit summaries -----

# Minutes played: R^2 rises from 0.280 to 0.327 and the residual SE falls from 604 to 547 minutes.
# Injury: the injury rate falls from 18.5% to 11.8%, and the residual deviance from 539 to 289.
# The models are fitted to different data, so these numbers describe the change rather than show one model is better.
data.frame(
  model = c("Original", "Without flagged players"),
  observations = c(nobs(linear_model), nobs(linear_refit)),
  r_squared = c(summary(linear_model)$r.squared, summary(linear_refit)$r.squared),
  residual_standard_error = c(sigma(linear_model), sigma(linear_refit))
)
data.frame(
  model = c("Original", "Without flagged players"),
  observations = c(nobs(logistic_model), nobs(logistic_refit)),
  observed_injury_rate = c(mean(logistic_model$y), mean(logistic_refit$y)),
  residual_deviance = c(deviance(logistic_model), deviance(logistic_refit))
)


# ----- 5.4 Plot of the estimates before and after -----

# Each predictor's estimate and 95% CI in the original model (blue) and the refitted model (red), intercepts left out.
plot_sensitivity <- function(results, title, x_label, reference) {
  results <- results[results$term != "(Intercept)", ]
  labels <- sub("^position", "Position: ", results$term)
  labels[labels == "training_load"] <- "Training load"
  labels[labels == "prev_injuries"] <- "Previous injuries"
  labels[labels == "age"] <- "Age"
  y <- rev(seq_len(nrow(results)))
  x_limits <- range(results[, c("original_lower_95", "original_upper_95", "refitted_lower_95", "refitted_upper_95")], reference)
  plot(results$original_estimate, y + 0.12, xlim = x_limits, ylim = c(0.5, nrow(results) + 0.5), yaxt = "n",
       pch = 16, col = "steelblue", main = title, xlab = x_label, ylab = "", cex.main = 1.1, cex.lab = 0.9, cex.axis = 0.9)
  axis(2, at = y, labels = labels, las = 1, cex.axis = 0.85)
  abline(v = reference, col = "grey50", lty = 2)
  segments(results$original_lower_95, y + 0.12, results$original_upper_95, y + 0.12, col = "steelblue", lwd = 2)
  points(results$refitted_estimate, y - 0.12, pch = 17, col = "firebrick")
  segments(results$refitted_lower_95, y - 0.12, results$refitted_upper_95, y - 0.12, col = "firebrick", lwd = 2)
}

png("outputs/week05/final/sabrina_sensitivity_comparison.png", width = 2000, height = 900, res = 120)
layout(matrix(c(1, 2, 3, 3), nrow = 2, byrow = TRUE), heights = c(5, 0.7))
par(mar = c(5, 8, 4, 2))
plot_sensitivity(linear_comparison, "Linear model sensitivity", "Estimated effect on minutes played", reference = 0)
plot_sensitivity(logistic_comparison, "Logistic model sensitivity", "Odds ratio for injury", reference = 1)
par(mar = c(0, 0, 0, 0))
plot.new()
legend("center", legend = c("Original model", "Refitted model"), col = c("steelblue", "firebrick"),
       pch = c(16, 17), lwd = 2, horiz = TRUE, bty = "n")
dev.off()

# The minutes played model is robust: the same effects, with sizes changing by up to 20.0%.
# The injury model keeps the same directions and significance, but its odds ratios are sensitive to the removed players.
# The removed players are genuine outcomes, not errors, so the original models are kept as the main analyses.


# ---- Overall conclusion ----

# The minutes played model from week 2 is adequate: no curvature, close to normal residuals (Shapiro-Wilk p = 0.512),
# mildly unequal spread by position (SD 522 to 643, Bartlett p = 0.171) that a weighted refit shows doesn't change the conclusions,
# and no player with a standardised residual beyond ±3.
# The injury model from week 4 shows no clear pattern in binned residuals, but underpredicts injury in the lowest and highest risk groups,
# and the grouped fit test is borderline (p = 0.0272 here, 0.0609 in week 4, depending on the grouping).
# No player is seriously influential in either model (largest Cook's distances 0.0277 and 0.0255), and none are data errors.
# Removing the flagged players leaves the minutes model's conclusions unchanged, while the injury odds ratios grow but keep their direction and significance.
# The 8-0 match halves the variance of goals scored when removed (1.99 to 0.998). Without it, the home and opponent rank effects on goals scored
# fall to 1.71 and 1.03 and become borderline (p = 0.0576 and 0.102), so it's kept but reported as a sensitivity check.
# All players and matches are kept.
