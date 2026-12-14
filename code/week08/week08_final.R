# Week 08 — Contingency tables I
#
# 1. Match results: win, draw or loss, and whether the result depends on home or away.
# 2. Position and injury: table, proportions, chi-squared test, and a check against the week 4 injury model.
# 3. Training load and injury: table, chi-squared test, strength of association and trend across load levels.
# 4. Team and injury: table and test, allowing for small expected counts.
# 5. Previous injuries and injury: table, chi-squared test, trend and standardised residuals.
# A summary of expected counts and residuals across all five tables, and the overall conclusion, are at the end.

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


# ---- Sabrina: 3. training load and injury ----

# ----- 3.1 Table and injury rates -----

# Training load has five ordered levels, and injury status is 0 (not injured) or 1 (injured).
load_table <- table(
  Training_Load = factor(player_data$training_load, levels = 1:5),
  Injury_Status = factor(player_data$injured, levels = c(0, 1), labels = c("Not injured", "Injured"))
)
addmargins(load_table)

# Injury rates at each load level, with exact binomial 95% CIs, which suit the small group at load 1.
# The injury rate is 15.0% at load 1, 11.3% at load 2, 15.9% at load 3, 25.9% at load 4 and 25.7% at load 5.
# Only 20 players have load 1, so its CI is wide (3.21% to 37.9%).
training_summary <- data.frame(
  training_load = 1:5,
  not_injured = as.numeric(load_table[, "Not injured"]),
  injured = as.numeric(load_table[, "Injured"]),
  total = as.numeric(rowSums(load_table))
)
training_summary$injury_rate <- training_summary$injured / training_summary$total
load_ci <- t(sapply(seq_len(nrow(training_summary)), function(i) {
  binom.test(training_summary$injured[i], training_summary$total[i])$conf.int
}))
training_summary$lower_95 <- load_ci[, 1]
training_summary$upper_95 <- load_ci[, 2]
signif(training_summary, 3)


# ----- 3.2 Chi-squared test -----

# H0: training load and injury are independent.
# X^2 = 14.0 on 4 df (p = 0.00718), so there's evidence that injury and training load are associated.
load_chisq <- chisq.test(load_table, correct = FALSE)
load_chisq

# A common guideline is that no expected count is below 1 and at most 20% are below 5.
# 1 of the 10 expected counts is below 5 (3.71 injured at load 1), which is 10.0%, and none are below 1, so the guideline is met.
round(load_chisq$expected, 2)
c(below_5 = sum(load_chisq$expected < 5), below_1 = sum(load_chisq$expected < 1),
  percent_below_5 = 100 * mean(load_chisq$expected < 5))

# A simulated p-value as a check that doesn't rely on the chi-squared approximation.
# The simulated p-value is 0.00830, close to the chi-squared p-value.
set.seed(6134)
load_chisq_sim <- chisq.test(load_table, simulate.p.value = TRUE, B = 10000)
load_chisq_sim


# ----- 3.3 Residuals and strength of association -----

# Adjusted standardised residuals show which load levels have more or fewer injuries than expected.
# Values beyond about ±2 are worth a look, but they're exploratory rather than separate tests.
# Load 2 has fewer injuries than expected (-2.43) and load 4 more (+2.77). The other levels are within ±2.
round(load_chisq$stdres, 2)
training_summary$expected_injured <- load_chisq$expected[, "Injured"]
training_summary$adjusted_injury_residual <- load_chisq$stdres[, "Injured"]
round(training_summary, 3)
write.csv(round(training_summary, 3), "outputs/week08/final/sabrina_training_injury_summary.csv", row.names = FALSE)

# Cramér's V measures the strength of association, from 0 (none) to 1 (perfect).
# V = 0.150, so the association is weak even though it's significant.
cramers_v <- sqrt(as.numeric(load_chisq$statistic) / (sum(load_table) * min(nrow(load_table) - 1, ncol(load_table) - 1)))
cramers_v


# ----- 3.4 Trend across load levels -----

# The chi-squared test picks up any association. The Cochran-Armitage trend test uses the order of the load levels
# to test for a steady rise or fall in the injury rate.
# The trend test gives X^2 = 11.4 on 1 df (p = 0.000739). The injury rate rises with training load overall,
# though not at every step, as load 2 is lower than load 1 and load 5 is about the same as load 4.
load_trend <- prop.trend.test(x = training_summary$injured, n = training_summary$total, score = training_summary$training_load)
load_trend

association_results <- data.frame(
  test = c("Pearson chi-squared test", "Monte Carlo chi-squared test", "Cochran-Armitage trend test"),
  statistic = c(as.numeric(load_chisq$statistic), as.numeric(load_chisq_sim$statistic), as.numeric(load_trend$statistic)),
  degrees_of_freedom = c(as.numeric(load_chisq$parameter), NA, as.numeric(load_trend$parameter)),
  p_value = c(load_chisq$p.value, load_chisq_sim$p.value, load_trend$p.value),
  cramers_v = c(cramers_v, NA, NA)
)
association_results
write.csv(association_results, "outputs/week08/final/sabrina_association_tests.csv", row.names = FALSE)


# ----- 3.5 Plot -----

# Injury rates with exact 95% CIs and the number of players at each level. The dashed line is the overall rate.
overall_injury_rate <- sum(training_summary$injured) / sum(training_summary$total)
training_injury_plot <- ggplot(training_summary, aes(x = training_load, y = injury_rate)) +
  geom_hline(yintercept = overall_injury_rate, linetype = "dashed", colour = "grey50") +
  geom_line(colour = "steelblue", linewidth = 0.8) +
  geom_errorbar(aes(ymin = lower_95, ymax = upper_95), width = 0.12, colour = "steelblue", linewidth = 0.8) +
  geom_point(colour = "steelblue", size = 3) +
  geom_text(aes(y = upper_95 + 0.025, label = paste0("n = ", total)), size = 3.5) +
  scale_x_continuous(breaks = 1:5) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, max(training_summary$upper_95) + 0.07)) +
  labs(
    title = "Injury proportions by training load",
    subtitle = "Observed proportions with 95% confidence intervals",
    x = "Training load",
    y = "Proportion of injured players",
    caption = "Dashed line: overall injury proportion"
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
training_injury_plot
ggsave("outputs/week08/final/sabrina_training_injury.png", training_injury_plot, width = 8, height = 6, dpi = 300)

# Injury is associated with training load (p = 0.00718), with a rising trend (p = 0.000739), but the association is weak (V = 0.150).
# This is the unadjusted version of the training load effect in the week 4 model, which also allows for age and previous injuries.
# Players in the same team may not be independent, which both tests assume. Association isn't causation.


# ---- Sufia: 4. team and injury ----

# ----- 4.1 Table and proportions -----

team_injured <- table(player_data$team, player_data$injured)
colnames(team_injured) <- c("Not injured", "Injured")
team_injured

# Injury proportions by team, from lowest to highest. They range from 8.33% (Moorfield FC and Penwick Rangers) to 44.4% (Grantwick FC).
team_props <- round(prop.table(team_injured, 1), 3)
team_props[order(team_props[, "Injured"]), ]
range(prop.table(team_injured, 1)[, "Injured"])
write.csv(as.data.frame.matrix(team_props), "outputs/week08/final/sufia_team_injury_proportions.csv")


# ----- 4.2 Chi-squared test and small expected counts -----

# Team x injured is a 24 x 2 table. X^2 = 25.8 on 23 df (p = 0.310), so there's no evidence that injury rates differ by team.
team_test <- chisq.test(team_injured)
team_test

# 15 of the 48 expected counts are below 5 (the smallest is 4.45), so the chi-squared approximation is rough.
round(team_test$expected, 2)
sum(team_test$expected < 5)
min(team_test$expected)

# A simulated p-value doesn't rely on the approximation, and gives the same answer (p = 0.310).
set.seed(6134)
chisq.test(team_injured, simulate.p.value = TRUE, B = 10000)


# ----- 4.3 Standardised residuals -----

# Only Grantwick FC stands out, with 12 of 27 players injured and a standardised residual of 3.54.
# With 24 teams, one residual beyond ±2 is about what chance would give.
team_stdres <- round(team_test$stdres[, "Injured"], 2)
sort(team_stdres)
team_stdres[abs(team_stdres) > 2]
write.csv(data.frame(team = names(team_stdres), std_residual_injured = team_stdres),
          "outputs/week08/final/sufia_team_std_residuals.csv", row.names = FALSE)

sorted_res <- sort(team_stdres)
png("outputs/week08/final/sufia_team_std_residuals.png", width = 900, height = 900, res = 120)
par(mar = c(5, 9, 3, 1))
bar_pos <- barplot(sorted_res, horiz = TRUE, names.arg = NA, xlim = c(-2.5, 4),
                   main = "Standardised residuals (injured) by team", xlab = "Standardised residual")
mtext(names(sorted_res), side = 2, at = bar_pos, las = 1, line = 0.5, cex = 0.65)
abline(v = c(-2, 2), lty = 2)
dev.off()

# There's no evidence that injury rates differ between teams (p = 0.310), which matches week 3.
# The team effect on injury is checked again with a random intercept in week 11.


# ---- Summer: 5. previous injuries and injury ----

# ----- 5.1 Table and injury rates -----

# Are players with more previous injuries more likely to be injured this season?
injury_table <- table(Previous_Injuries = player_data$prev_injuries, Injured = player_data$injured)
injury_table

# Injury rates rise with each previous injury: 10.8% with none, 19.3% with one, 27.7% with two, 38.5% with three and 42.9% with four.
injury_proportions <- prop.table(injury_table, margin = 1)
round(injury_proportions * 100, 2)


# ----- 5.2 Chi-squared test -----

# X^2 = 35.3 on 4 df (p = 4.11 x 10^-7), so there's strong evidence that previous injuries and injury are associated.
chi_prev <- chisq.test(injury_table)
chi_prev

# 1 of the 10 expected counts is below 5 (3.90 injured with four previous injuries), so a simulated p-value is used as a check.
round(chi_prev$expected, 2)
sum(chi_prev$expected < 5)

# With 10,000 simulations the p-value is 0.000100, the smallest possible, so the conclusion is the same.
set.seed(6134)
chi_prev_simulated <- chisq.test(injury_table, simulate.p.value = TRUE, B = 10000)
chi_prev_simulated


# ----- 5.3 Trend test -----

# The injury rate rises steadily with the number of previous injuries: X^2 = 35.1 on 1 df (p = 3.15 x 10^-9).
# Almost all of the chi-squared statistic (35.1 of 35.3) is the linear trend.
prev_trend <- prop.trend.test(
  x = injury_table[, "1"],
  n = rowSums(injury_table),
  score = as.numeric(rownames(injury_table))
)
prev_trend


# ----- 5.4 Standardised residuals -----

# Players with no previous injuries have far fewer injuries than expected (-4.70),
# and those with two, three and four have more (+2.47, +3.31 and +2.92). One previous injury is close to expected (+0.300).
round(chi_prev$stdres, 2)


# ----- 5.5 Saving the results -----

injury_summary <- data.frame(
  Previous_Injuries = rownames(injury_table),
  Not_Injured = as.integer(injury_table[, "0"]),
  Injured = as.integer(injury_table[, "1"]),
  Injury_Rate_Percent = round(injury_proportions[, "1"] * 100, 2)
)
injury_summary
write.csv(injury_summary, "outputs/week08/final/summer_injury_table.csv", row.names = FALSE)
write.csv(round(as.data.frame.matrix(chi_prev$expected), 2), "outputs/week08/final/summer_expected_counts.csv")
write.csv(round(as.data.frame.matrix(chi_prev$stdres), 2), "outputs/week08/final/summer_standardised_residuals.csv")


test_summary <- data.frame(
  Test = c("Pearson chi-squared", "Trend test", "Simulated chi-squared"),
  Statistic = c(as.numeric(chi_prev$statistic), as.numeric(prev_trend$statistic), as.numeric(chi_prev_simulated$statistic)),
  P_Value = c(chi_prev$p.value, prev_trend$p.value, chi_prev_simulated$p.value)
)
test_summary
write.csv(test_summary, "outputs/week08/final/summer_test_results.csv", row.names = FALSE)

# Previous injuries are strongly associated with injury (p = 4.11 x 10^-7), with a clear rising trend.
# This agrees with week 4, where previous injuries had the largest effect in the injury model. Association isn't causation.


# ---- Summary across the week's tables ----

# The five tests side by side, with the expected count check and the largest standardised residual in each table.
# Three tables show an association: home/away x result (p = 0.0339), training load (p = 0.00718) and previous injuries (p = 4.11 x 10^-7).
# Position (p = 0.223) and team (p = 0.310) don't.
# The match results and position tables have no expected count below 5. Training load and previous injuries each have 1 of 10,
# which is within the usual guideline, and team has 15 of 48, so its simulated p-value is the one to rely on.
# The largest residuals are in the previous injuries table (4.70) and for Grantwick FC (3.54).
all_tests <- list(
  "Home/away x result" = chi_result,
  "Position x injured" = position_test,
  "Training load x injured" = load_chisq,
  "Team x injured" = team_test,
  "Previous injuries x injured" = chi_prev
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
write.csv(across_tables, "outputs/week08/final/reece_tests_across_tables.csv", row.names = FALSE)


# ---- Overall conclusion ----

# Ashford's results depend on venue: they win 65.2% of home matches against 30.4% away (p = 0.0339, Fisher p = 0.0291).
# For players, injury is associated with previous injuries (p = 4.11 x 10^-7) and training load (p = 0.00718),
# and both show a rising trend (p = 3.15 x 10^-9 and 0.000739). Injury rates rise from 10.8% with no previous injuries
# to 42.9% with four, and from 11.3-15.9% at loads 1 to 3 to 25.7-25.9% at loads 4 and 5.
# Injury isn't associated with position (p = 0.223) or team (p = 0.310). Adding position to the week 4 model doesn't help (p = 0.433),
# and only one team, Grantwick FC, stands out.
# These tables don't adjust for other variables, which the week 4 model and the week 9 three-way tables do.
