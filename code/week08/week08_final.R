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
