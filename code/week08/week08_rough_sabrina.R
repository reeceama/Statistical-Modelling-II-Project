
# Week 08 - Contingency tables I
# Rough exploratory work: Sabrina
# Section 2: Association between training load and injury

source("code/setup.R")

library(dplyr)
library(ggplot2)

dir.create(
  "outputs/week08",
  recursive = TRUE,
  showWarnings = FALSE
)


# ----- 1. Create a contingency table -----

# Training load has five ordered levels.
# Injury status is binary:
# 0 = not injured, 1 = injured.

injury_table <- table(
  Training_Load = factor(
    player_data$training_load,
    levels = 1:5
  ),
  Injury_Status = factor(
    player_data$injured,
    levels = c(0, 1),
    labels = c("Not injured", "Injured")
  )
)

print(injury_table)

# Display the table with marginal totals.

addmargins(injury_table)

# Calculate row percentages to compare injury
# proportions across training load levels.

injury_percentages <- 100 * prop.table(
  injury_table,
  margin = 1
)

print(round(injury_percentages, 2))


# ----- 2. Summarise injury proportions -----

# Calculate the number of players and the observed
# injury proportion at each training load level.

training_summary <- data.frame(
  training_load = 1:5,
  not_injured = as.numeric(
    injury_table[, "Not injured"]
  ),
  injured = as.numeric(
    injury_table[, "Injured"]
  ),
  total = as.numeric(rowSums(injury_table))
)

training_summary$injury_rate <-
  training_summary$injured /
  training_summary$total

training_summary$injury_percentage <-
  100 * training_summary$injury_rate

# Calculate exact binomial 95% confidence intervals.
# These are suitable even for the smaller sample
# at training load level 1.

injury_ci <- t(sapply(
  seq_len(nrow(training_summary)),
  function(i) {
    binom.test(
      training_summary$injured[i],
      training_summary$total[i]
    )$conf.int
  }
))

training_summary$lower_95 <- injury_ci[, 1]
training_summary$upper_95 <- injury_ci[, 2]

print(training_summary)

write.csv(
  training_summary,
  "outputs/week08/sabrina_training_injury_summary.csv",
  row.names = FALSE
)


# ----- 3. Pearson chi-squared test -----

# H0: Training load and injury status are independent.
# H1: Training load and injury status are associated.

injury_chisq <- chisq.test(
  injury_table,
  correct = FALSE
)

print(injury_chisq)

# Examine expected frequencies under independence.

print(round(injury_chisq$expected, 2))

expected_below_5 <- sum(
  injury_chisq$expected < 5
)

expected_below_1 <- sum(
  injury_chisq$expected < 1
)

percentage_below_5 <- 100 * mean(
  injury_chisq$expected < 5
)

cat(
  "Expected frequencies below 5:",
  expected_below_5, "\n"
)

cat(
  "Expected frequencies below 1:",
  expected_below_1, "\n"
)

cat(
  "Percentage of expected frequencies below 5:",
  percentage_below_5, "%\n"
)

# A common guideline is that no expected count
# should be below 1 and no more than 20% of
# expected counts should be below 5.

chisq_assumptions_met <-
  expected_below_1 == 0 &&
  percentage_below_5 <= 20

cat(
  "Expected frequency guideline satisfied:",
  chisq_assumptions_met, "\n"
)


# ----- 4. Examine contributions to association -----

# Pearson residuals indicate which cells contain
# more or fewer observations than expected
# under independence.

print(round(injury_chisq$residuals, 3))

# Adjusted standardised residuals account for
# the marginal row and column proportions.

print(round(injury_chisq$stdres, 3))

# Positive residuals indicate more observations
# than expected, while negative residuals
# indicate fewer observations than expected.
#
# Absolute adjusted residuals above approximately
# 2 highlight cells worth investigating.
# These are exploratory comparisons rather than
# separate formal hypothesis tests.

training_summary$expected_injured <-
  injury_chisq$expected[, "Injured"]

training_summary$adjusted_injury_residual <-
  injury_chisq$stdres[, "Injured"]

print(training_summary)


# ----- 5. Measure the strength of association -----

# Cramer's V measures the strength of association
# between two categorical variables.
#
# Values range from 0 (no association) to 1
# (perfect association).

cramers_v <- sqrt(
  as.numeric(injury_chisq$statistic) /
    (
      sum(injury_table) *
        min(
          nrow(injury_table) - 1,
          ncol(injury_table) - 1
        )
    )
)

cat("Cramer's V:", cramers_v, "\n")


# ----- 6. Test for an ordered trend -----

# Training load is ordered from 1 to 5.
# The chi-squared test detects any association,
# but does not specifically test for a trend.
#
# The Cochran-Armitage trend test investigates
# a linear trend in injury proportions across
# the ordered training load scores.
#
# H0: No linear trend in injury proportions.
# H1: A linear trend in injury proportions.

injury_trend <- prop.trend.test(
  x = training_summary$injured,
  n = training_summary$total,
  score = training_summary$training_load
)

print(injury_trend)

# The test is two-sided.
# Determine the direction of the trend separately.

overall_injury_rate <-
  sum(training_summary$injured) /
  sum(training_summary$total)

trend_direction <- sum(
  training_summary$training_load *
    (
      training_summary$injured -
        training_summary$total *
        overall_injury_rate
    )
)

cat(
  "Direction of trend:",
  ifelse(
    trend_direction > 0,
    "Increasing",
    ifelse(
      trend_direction < 0,
      "Decreasing",
      "Neither"
    )
  ),
  "\n"
)


# ----- 7. Save statistical test results -----

association_results <- data.frame(
  test = c(
    "Pearson chi-squared test",
    "Cochran-Armitage trend test"
  ),
  statistic = c(
    as.numeric(injury_chisq$statistic),
    as.numeric(injury_trend$statistic)
  ),
  degrees_of_freedom = c(
    as.numeric(injury_chisq$parameter),
    as.numeric(injury_trend$parameter)
  ),
  p_value = c(
    injury_chisq$p.value,
    injury_trend$p.value
  ),
  cramers_v = c(
    cramers_v,
    NA_real_
  )
)

print(association_results)

write.csv(
  association_results,
  "outputs/week08/sabrina_association_tests.csv",
  row.names = FALSE
)

# Save the updated summary including expected
# injury counts and adjusted residuals.

write.csv(
  training_summary,
  "outputs/week08/sabrina_training_injury_summary.csv",
  row.names = FALSE
)


# ----- 8. Plot injury proportions -----

# Display observed injury proportions with
# exact binomial 95% confidence intervals.
#
# Include sample sizes because the number of
# players differs across training load levels.

training_injury_plot <- ggplot(
  training_summary,
  aes(
    x = training_load,
    y = injury_rate
  )
) +
  geom_hline(
    yintercept = overall_injury_rate,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_line(
    colour = "steelblue",
    linewidth = 0.8
  ) +
  geom_errorbar(
    aes(
      ymin = lower_95,
      ymax = upper_95
    ),
    width = 0.12,
    colour = "steelblue",
    linewidth = 0.8
  ) +
  geom_point(
    colour = "steelblue",
    size = 3
  ) +
  geom_text(
    aes(
      y = upper_95 + 0.025,
      label = paste0("n = ", total)
    ),
    size = 3.5
  ) +
  scale_x_continuous(
    breaks = 1:5
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(
      0,
      max(training_summary$upper_95) + 0.07
    )
  ) +
  labs(
    title = "Injury proportions by training load",
    subtitle = "Observed proportions with 95% confidence intervals",
    x = "Training load",
    y = "Proportion of injured players",
    caption = "Dashed line: overall injury proportion"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )

print(training_injury_plot)

ggsave(
  "outputs/week08/sabrina_training_injury.png",
  plot = training_injury_plot,
  width = 8,
  height = 6,
  dpi = 300
)


# ----- 9. Methodological conclusions -----

# The contingency table provides a descriptive
# comparison of injury status across training
# load levels.

# The Pearson chi-squared test investigates
# whether the two variables are associated.

# The trend test uses the ordering of training
# load to investigate a systematic trend in
# injury proportions.

# Cramer's V provides information about the
# strength of association rather than relying
# solely on statistical significance.

# The confidence intervals illustrate uncertainty
# in the observed injury proportions, particularly
# for training load levels with fewer players.

# Both tests assume independent observations.
# Players from the same team may have correlated
# injury outcomes, which is a potential limitation.

# This analysis examines the marginal association
# between training load and injury without
# adjusting for other explanatory variables.

# Age and previous injuries may also be associated
# with injury risk, as investigated in Week 4.

# An observed association does not establish
# that training load causes injuries.


# ----- 10. Display final results -----

cat("\n----- WEEK 8 CONTINGENCY TABLES -----\n")

cat("\nObserved contingency table:\n")
print(addmargins(injury_table))

cat("\nInjury percentages by training load:\n")
print(round(injury_percentages, 2))

cat("\nExpected frequencies:\n")
print(round(injury_chisq$expected, 2))

cat("\nAdjusted standardised residuals:\n")
print(round(injury_chisq$stdres, 3))

cat("\nStatistical test results:\n")
print(association_results, digits = 5)

cat("\nTraining load summary:\n")
print(training_summary, digits = 4)

cat("\nOverall injury percentage:\n")
print(100 * overall_injury_rate)

cat("\nAll Week 8 outputs have been saved.\n")
# ----- 11. Additional association test -----

# One expected frequency is below 5.
# Although the usual expected frequency guidelines
# are satisfied, a Monte Carlo test is used to
# check the robustness of the chi-squared result.

set.seed(123)

injury_chisq_sim <- chisq.test(
  injury_table,
  simulate.p.value = TRUE,
  B = 100000
)

print(injury_chisq_sim)
# ----- 12. Interpretation of results -----

# Of the 620 players, 115 were injured,
# giving an overall injury proportion of 18.55%.

# Injury proportions by training load:
# Level 1: 15.00%
# Level 2: 11.28%
# Level 3: 15.90%
# Level 4: 25.95%
# Level 5: 25.71%

# The Pearson chi-squared test produced a statistic
# of 14.037 on 4 degrees of freedom (p = 0.00718).
#
# We reject the null hypothesis of independence
# at the 5% significance level, providing evidence
# of an association between training load and injury.

# Only one of the ten expected frequencies was
# below 5, and none were below 1.
#
# The usual expected frequency guidelines are
# therefore satisfied.

# The Monte Carlo test using 100,000 simulations
# produced a similar p-value of 0.00727,
# supporting the original chi-squared conclusion.

# Cramer's V is 0.1505, suggesting a relatively
# weak association despite statistical significance.

# The adjusted standardised residuals indicate
# fewer injuries than expected at training load 2
# (-2.434) and more injuries than expected at
# training load 4 (+2.773).

# The Cochran-Armitage trend test produced a
# statistic of 11.389 on 1 degree of freedom
# (p = 0.000739).
#
# This provides evidence of an overall increasing
# trend in injury proportions across training load
# levels, although the observed proportions are
# not strictly increasing.

# The graph supports this finding, with higher
# injury proportions at training load levels 4 and 5.

# Training load level 1 has a particularly wide
# confidence interval due to its small sample
# size of 20 players.

# These findings are consistent with the positive
# association between training load and injury
# identified in the earlier logistic regression.

# However, this analysis does not adjust for age
# or previous injuries, and potential dependence
# between players within teams is not accounted for.

# Therefore, the results provide evidence of an
# association rather than a causal relationship.
association_results <- rbind(
  association_results,
  data.frame(
    test = "Monte Carlo chi-squared test",
    statistic = as.numeric(injury_chisq_sim$statistic),
    degrees_of_freedom = NA_real_,
    p_value = injury_chisq_sim$p.value,
    cramers_v = NA_real_
  )
)

write.csv(
  association_results,
  "outputs/week08/sabrina_association_tests.csv",
  row.names = FALSE
)