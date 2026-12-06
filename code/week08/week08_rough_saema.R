# ============================================================
# WEEK 08 — Contingency tables I
# Rough exploratory work: Saema
# Keep everything; move good work into week08_final.R.
# Save outputs to outputs/week08/ with your name in the file name.
# ============================================================


# 1. LOAD SETUP

source("code/setup.R")


# 2. LOAD REQUIRED LIBRARIES

library(ggplot2)
library(dplyr)
library(tidyr)


# 3. CREATE OUTPUT FOLDER

dir.create(
  "outputs/week08",
  recursive = TRUE,
  showWarnings = FALSE
)


# 4. MATCH RESULTS AND HOME/AWAY ASSOCIATION

# Aim: derive win/draw/loss and test home_away x result.

# Create a result variable using match scores.

match_data <- match_data %>%
  mutate(
    result = case_when(
      goals_scored > goals_conceded ~ "Win",
      goals_scored == goals_conceded ~ "Draw",
      goals_scored < goals_conceded ~ "Loss"
    ),
    result = factor(
      result,
      levels = c("Loss", "Draw", "Win")
    )
  )


# 5. CONTINGENCY TABLE: COUNTS

result_table <- table(
  match_data$home_away,
  match_data$result
)

print(result_table)


# 6. ROW PROPORTIONS

# Within each venue, proportions of losses, draws and wins.

result_row_props <- prop.table(
  result_table,
  margin = 1
)

print(result_row_props)


# 7. CHI-SQUARED TEST

# Expected counts and standardised residuals.

chi_result <- chisq.test(
  result_table,
  correct = FALSE
)

print(chi_result)

print(chi_result$expected)

print(chi_result$stdres)


# 8. FISHER'S EXACT TEST

# If expected counts are too small, report Fisher's exact
# test as an alternative for this 2 x 3 table.

fisher_result <- fisher.test(result_table)

print(fisher_result)


# 9. STACKED PROPORTIONAL BAR CHART

result_plot <- ggplot(
  match_data,
  aes(
    x = home_away,
    fill = result
  )
) +
  geom_bar(position = "fill") +
  labs(
    title = "Match result proportions by venue",
    x = "Venue",
    y = "Proportion of matches",
    fill = "Result"
  )


# Display plot

print(result_plot)


# 10. SAVE PLOT

ggsave(
  filename = "outputs/week08/saema_match_result_proportions_by_venue.png",
  plot = result_plot,
  width = 7,
  height = 5,
  dpi = 300
)


# 11. SAVE CONTINGENCY TABLES AND EXPECTED COUNTS


# Save observed counts.

write.csv(
  as.data.frame.matrix(result_table),
  "outputs/week08/saema_match_result_counts_table.csv",
  row.names = TRUE
)


# Save row proportions.

write.csv(
  as.data.frame.matrix(result_row_props),
  "outputs/week08/saema_match_result_row_proportions.csv",
  row.names = TRUE
)


# Save expected counts.

write.csv(
  as.data.frame.matrix(chi_result$expected),
  "outputs/week08/saema_match_result_expected_counts.csv",
  row.names = TRUE
)


# Save standardised residuals.

write.csv(
  as.data.frame.matrix(chi_result$stdres),
  "outputs/week08/saema_match_result_standardized_residuals.csv",
  row.names = TRUE
)


# 12. SAVE HYPOTHESIS TEST SUMMARIES AS A TEXT FILE

sink(
  "outputs/week08/saema_match_result_hypothesis_tests.txt"
)

cat("CONTINGENCY TABLE: OBSERVED COUNTS\n")
print(result_table)

cat("\nCONTINGENCY TABLE: ROW PROPORTIONS\n")
print(result_row_props)

cat("\nPEARSON'S CHI-SQUARED TEST\n")
print(chi_result)

cat("\nEXPECTED COUNTS\n")
print(chi_result$expected)

cat("\nSTANDARDIZED RESIDUALS\n")
print(chi_result$stdres)

cat("\nFISHER'S EXACT TEST (2 x 3)\n")
print(fisher_result)

sink()


# 13. REPORT POINT

# Describe the home and away result proportions.
# State the test statistic, degrees of freedom and p-value.
# Comment on expected counts.
#
# There are only 46 matches, so interpret the test
# with appropriate caution.

