# Week 08 — Contingency tables I
# Shared final code. Add good work from your rough work file at the bottom under:
# # ---- Name (15 Oct): what it does ----
# Save outputs to outputs/week08/

source("code/setup.R")
library(dplyr)
library(ggplot2)

# Every output from this file is saved in outputs/week08/final, separate from the rough work outputs.
dir.create("outputs/week08/final", showWarnings = FALSE, recursive = TRUE)


# ---- Saema: 1. match results by home and away ----

# ----- 1.1 Win, draw or loss -----

# Each match result comes from the score. Results are ordered loss, draw, win.
match_data <- match_data |>
  mutate(
    result = case_when(
      goals_scored > goals_conceded ~ "Win",
      goals_scored == goals_conceded ~ "Draw",
      goals_scored < goals_conceded ~ "Loss"
    ),
    result = factor(result, levels = c("Loss", "Draw", "Win"))
  )

# Results at home and away. Ashford won 15 of 23 home matches but only 7 of 23 away, and lost 10 away against 3 at home.
result_table <- table(match_data$home_away, match_data$result)
addmargins(result_table)
write.csv(as.data.frame.matrix(result_table), "outputs/week08/final/saema_match_result_counts_table.csv")

# Within each venue, the proportion of losses, draws and wins. Ashford win 65.2% of home matches and 30.4% of away matches,
# and lose 43.5% away against 13.0% at home. Draws are similar (21.7% home, 26.1% away).
result_row_props <- prop.table(result_table, margin = 1)
round(result_row_props, 3)
write.csv(round(as.data.frame.matrix(result_row_props), 3), "outputs/week08/final/saema_match_result_row_proportions.csv")


# ----- 1.2 Testing home/away against result -----

# H0: the result doesn't depend on whether the match is home or away.
# X^2 = 6.77 on 2 df (p = 0.0339), so there's evidence that the result depends on whether Ashford play at home.
chi_result <- chisq.test(result_table, correct = FALSE)
chi_result

# Expected counts if the result didn't depend on venue. The smallest is 5.50, so every cell is at least 5,
# but with only 46 matches the test is still approximate.
round(chi_result$expected, 2)
write.csv(round(as.data.frame.matrix(chi_result$expected), 2), "outputs/week08/final/saema_match_result_expected_counts.csv")

# Standardised residuals. Away losses (+2.29) and home wins (+2.36) are above what independence predicts,
# and home losses and away wins below it by the same amount. Draws are close to expected (±0.350).
round(chi_result$stdres, 2)
write.csv(round(as.data.frame.matrix(chi_result$stdres), 2), "outputs/week08/final/saema_match_result_standardized_residuals.csv")

# Fisher's exact test doesn't rely on large expected counts. It gives p = 0.0291, so it agrees with the chi-squared test.
fisher_result <- fisher.test(result_table)
fisher_result


# ----- 1.3 Plot -----

# Stacked bars of the result proportions at home and away.
result_plot <- ggplot(match_data, aes(x = home_away, fill = result)) +
  geom_bar(position = "fill") +
  labs(title = "Match result proportions by venue", x = "Venue", y = "Proportion of matches", fill = "Result")
result_plot
ggsave("outputs/week08/final/saema_match_result_proportions_by_venue.png", result_plot, width = 7, height = 5, dpi = 300)

# Ashford win far more often at home, and the association is significant by both tests (p = 0.0339 and 0.0291).
# This matches the home advantage in the week 6 Poisson models for goals scored and conceded.


# ---- Reece: 2. position and injury ----

# ----- 2.1 Table and proportions -----

# The number of players injured (1) and not injured (0) in each position.
position_injured <- table(player_data$position, player_data$injured)
position_injured

# The proportion injured in each position: GK 27.4%, DEF 15.7%, FWD 18.4% and MID 18.9%.
round(prop.table(position_injured, 1), 3)


# ----- 2.2 Chi-squared test -----

# Tests whether the chance of injury depends on position.
# X^2 = 4.38 on 3 df (p = 0.223), so there's no evidence that position and injury are linked.
position_test <- chisq.test(position_injured)
position_test

# The counts expected if position had no effect. The smallest is 11.5, so all are above 5 and the test is valid.
round(position_test$expected, 1)


# ----- 2.3 Standardised residuals -----

# Standardised residuals show which positions have more or fewer injuries than expected. None are beyond ±2.
# Goalkeepers come closest (+1.89 injured), with more injuries than expected, and defenders have fewer (-1.32).
round(position_test$stdres, 2)

# Saves the counts, proportion injured, expected injuries and residuals in one table.
position_table <- data.frame(
  not_injured = position_injured[, "0"],
  injured = position_injured[, "1"],
  prop_injured = round(prop.table(position_injured, 1)[, "1"], 3),
  expected_injured = round(position_test$expected[, "1"], 1),
  std_residual = round(position_test$stdres[, "1"], 2)
)
position_table
write.csv(position_table, "outputs/week08/final/reece_position_injury.csv")


# ----- 2.4 Plot -----

# The proportion injured in each position with exact 95% CIs and the number of players, drawn the same way as the training load plot.
# The dashed line is the overall rate (18.5%). Every CI crosses it, which matches the test (p = 0.223).
mean(player_data$injured == 1)
position_summary <- data.frame(
  position = factor(rownames(position_injured), levels = rownames(position_injured)),
  injured = position_injured[, "1"],
  total = rowSums(position_injured)
)
position_summary$injury_rate <- position_summary$injured / position_summary$total
position_ci <- t(sapply(seq_len(nrow(position_summary)), function(i) {
  binom.test(position_summary$injured[i], position_summary$total[i])$conf.int
}))
position_summary$lower_95 <- position_ci[, 1]
position_summary$upper_95 <- position_ci[, 2]
position_summary

position_plot <- ggplot(position_summary, aes(x = position, y = injury_rate)) +
  geom_hline(yintercept = mean(player_data$injured == 1), linetype = "dashed", colour = "grey50") +
  geom_errorbar(aes(ymin = lower_95, ymax = upper_95), width = 0.15, colour = "steelblue", linewidth = 0.8) +
  geom_point(colour = "steelblue", size = 3) +
  geom_text(aes(y = upper_95 + 0.025, label = paste0("n = ", total)), size = 3.5) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, max(position_summary$upper_95) + 0.07)) +
  labs(
    title = "Injury proportions by position",
    subtitle = "Observed proportions with 95% confidence intervals",
    x = "Position",
    y = "Proportion of injured players",
    caption = "Dashed line: overall injury proportion"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
position_plot
ggsave("outputs/week08/final/reece_position_injury.png", position_plot, width = 8, height = 6, dpi = 300)


# ----- 2.5 Checking against the week 4 model -----

# Adds position to the final injury model from week 4, to see whether it helps once age, training load and previous injuries are accounted for.
injury_model <- glm(injured ~ age + training_load + prev_injuries, data = player_data, family = binomial)
injury_position <- update(injury_model, . ~ . + position)

# Position doesn't improve the fit (p = 0.433) and raises the AIC (551 vs 547), so it was right to leave it out.
anova(injury_model, injury_position, test = "Chisq")
AIC(injury_model, injury_position)

# Goalkeepers have the highest injury rate (27.4%), but there's no evidence that injury depends on position (p = 0.223).
# Adding position to the week 4 model doesn't help either (p = 0.433), so both methods agree that position can be left out.
