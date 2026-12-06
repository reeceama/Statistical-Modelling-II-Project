# Week 08 — Contingency tables I
# Rough exploratory work: Saema
# Keep everything; move good work into week08_final.R.
# Save outputs to outputs/week08/ with your name in the file name.


source("code/setup.R")

library(ggplot2)
library(dplyr)
library(tidyr)

# Run this script with the project root as the working directory.
# The project root should contain the data/, code/, and outputs/ folders.

# Create the Week 08 output folder if it does not already exist.
dir.create("outputs/week08", recursive = TRUE, showWarnings = FALSE)

players <- read.csv("data/league_players.csv")
matches <- read.csv("data/ashford_matches.csv")

players <- players %>%
  mutate(
    team = factor(team),
    position = factor(position),
    training_load = ordered(training_load, levels = 1:5),
    injured = as.integer(injured)
  )

matches <- matches %>%
  mutate(home_away = factor(home_away, levels = c("Away", "Home")))

# WEEK 08 — Section 3: Match results and home/away association
# Aim: derive win/draw/loss and test home_away x result.

matches <- matches %>%
  mutate(
    result = case_when(
      goals_scored > goals_conceded ~ "Win",
      goals_scored == goals_conceded ~ "Draw",
      goals_scored < goals_conceded ~ "Loss"
    ),
    result = factor(result, levels = c("Loss", "Draw", "Win"))
  )

# Contingency table: counts.
result_table <- table(matches$home_away, matches$result)
print(result_table)

# Row proportions: within each venue, proportions of losses, draws and wins.
result_row_props <- prop.table(result_table, margin = 1)
print(result_row_props)

# Chi-squared test, expected counts, and standardized residuals.
chi_result <- chisq.test(result_table, correct = FALSE)
print(chi_result)
print(chi_result$expected)
print(chi_result$stdres)

# If expected counts are too small, report Fisher's exact test as an
# alternative for this 2 x 3 table.
fisher_result <- fisher.test(result_table)
print(fisher_result)

# Stacked proportional bar chart.
result_plot <- ggplot(matches, aes(x = home_away, fill = result)) +
  geom_bar(position = "fill") +
  labs(
    title = "Match result proportions by venue",
    x = "Venue",
    y = "Proportion of matches",
    fill = "Result"
  )

print(result_plot)

# Save plot to the Week 08 output folder.
ggsave(
  filename = "outputs/week08/saema_match_result_proportions_by_venue.png",
  plot = result_plot,
  width = 7,
  height = 5,
  dpi = 300
)

# Save contingency tables and expected counts for the group to review.
write.csv(
  as.data.frame.matrix(result_table),
  "outputs/week08/saema_match_result_counts_table.csv",
  row.names = TRUE
)

write.csv(
  as.data.frame.matrix(result_row_props),
  "outputs/week08/saema_match_result_row_proportions.csv",
  row.names = TRUE
)

write.csv(
  as.data.frame.matrix(chi_result$expected),
  "outputs/week08/saema_match_result_expected_counts.csv",
  row.names = TRUE
)

write.csv(
  as.data.frame.matrix(chi_result$stdres),
  "outputs/week08/saema_match_result_standardized_residuals.csv",
  row.names = TRUE
)

# Save hypothesis test summaries as a text file.
sink("outputs/week08/saema_match_result_hypothesis_tests.txt")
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

# Report point:
# Describe the home and away result proportions, state the test statistic,
# degrees of freedom and p-value, and comment on expected counts. There are
# only 46 matches, so interpret the test with appropriate caution.

