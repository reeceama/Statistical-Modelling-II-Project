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