# Week 08 — Contingency tables I
# Rough exploratory work: Reece
# Keep everything; move good work into week08_final.R.
# Save outputs to outputs/week08/ with your name in the file name.

source("code/setup.R")


# ----- 1. Position and injury -----

# The number of players injured (1) and not injured (0) in each position.
position_injured <- table(player_data$position, player_data$injured)
position_injured

# The proportion injured in each position: GK 27%, DEF 16%, FWD 18%, MID 19%.
round(prop.table(position_injured, 1), 3)


# ----- 2. Chi-squared test -----

# Tests whether the chance of injury depends on position.
# X² = 4.38 on 3 df (p = 0.22), so there's no evidence that position and injury are linked.
position_test <- chisq.test(position_injured)
position_test

# The counts we'd expect if position had no effect. The smallest is 11.5, so all are above 5 and the test is valid.
round(position_test$expected, 1)


# ----- 3. Standardised residuals -----

# Shows which positions have more or fewer injuries than expected. None are beyond ±2.
# Goalkeepers come closest (+1.89 injured), with more injuries than expected, and defenders have fewer (−1.32).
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
write.csv(position_table, "outputs/week08/reece_position_injury.csv")


# ----- 4. Plot -----

# Bar chart of the proportion injured in each position, with a dashed line at the overall rate (18.5%).
png("outputs/week08/reece_position_injury.png", width = 800, height = 600, res = 120)
barplot(
  prop.table(position_injured, 1)[, "1"],
  ylim = c(0, 0.35),
  main = "Proportion of players injured by position",
  xlab = "Position",
  ylab = "Proportion injured"
)
abline(h = mean(player_data$injured == 1), lty = 2)
dev.off()


# ----- 5. Checking against the week 4 model -----

# Adds position to the final injury model, to see whether it helps once age, training load and previous injuries are accounted for.
injury_model <- glm(
  injured ~ age + training_load + prev_injuries,
  data = player_data,
  family = binomial
)
injury_position <- update(injury_model, . ~ . + position)

# Position doesn't improve the fit (p = 0.43) and raises the AIC (550.5 vs 547.3), so it was right to leave it out.
anova(injury_model, injury_position, test = "Chisq")
AIC(injury_model, injury_position)


# ----- 6. Conclusion -----

# Goalkeepers have the highest injury rate (27%), but there's no evidence that injury depends on position (p = 0.22).
# Adding position to the week 4 model doesn't help either (p = 0.43), so both methods agree that position can be left out.


# ----- 7. Plot with confidence intervals -----

# The same proportions with exact 95% CIs and the number of players in each position.
# Every CI crosses the overall rate (18.5%), which matches the test (p = 0.223). Goalkeepers' 27.4% comes from only 62 players.
library(ggplot2)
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
ggsave("outputs/week08/reece_position_injury_ci.png", position_plot, width = 8, height = 6, dpi = 300)


# ----- 8. Summary across the week's tables -----

# The five chi-squared tests from this week side by side, with the expected count check and the largest standardised residual.
# The tables are rebuilt here the same way as in the other sections, so this file runs on its own.
match_result <- factor(
  ifelse(match_data$goals_scored > match_data$goals_conceded, "Win",
         ifelse(match_data$goals_scored == match_data$goals_conceded, "Draw", "Loss")),
  levels = c("Loss", "Draw", "Win")
)
all_tests <- list(
  "Home/away x result" = chisq.test(table(match_data$home_away, match_result), correct = FALSE),
  "Position x injured" = position_test,
  "Training load x injured" = chisq.test(table(player_data$training_load, player_data$injured), correct = FALSE),
  "Team x injured" = chisq.test(table(player_data$team, player_data$injured)),
  "Previous injuries x injured" = chisq.test(table(player_data$prev_injuries, player_data$injured))
)
across_tables <- data.frame(
  table = names(all_tests),
  statistic = sapply(all_tests, function(t) as.numeric(t$statistic)),
  df = sapply(all_tests, function(t) as.numeric(t$parameter)),
  p_value = sapply(all_tests, function(t) t$p.value),
  cells = sapply(all_tests, function(t) length(t$expected)),
  expected_below_5 = sapply(all_tests, function(t) sum(t$expected < 5)),
  smallest_expected = sapply(all_tests, function(t) min(t$expected)),
  largest_abs_residual = sapply(all_tests, function(t) max(abs(t$stdres))),
  row.names = NULL
)
across_tables
write.csv(across_tables, "outputs/week08/reece_tests_across_tables.csv", row.names = FALSE)

# Three tables show an association: home/away x result (p = 0.0339), training load (p = 0.00718) and previous injuries (p = 4.11 x 10^-7).
# Position (p = 0.223) and team (p = 0.310) don't.
# Match results and position have no expected count below 5. Training load and previous injuries each have 1 of 10, within the usual guideline,
# and team has 15 of 48, so its simulated p-value is the one to rely on.
# The largest residuals are in the previous injuries table (4.70) and for Grantwick FC (3.54).
