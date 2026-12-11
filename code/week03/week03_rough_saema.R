# ============================================================
# WEEK 03 — INTRODUCTION TO GLMs
# Rough exploratory work: Saema (Section 4: Goals — counts)
# Keep everything; move good work into week03_final.R.
# Save outputs to outputs/week03/ with your name in the file name.
# ============================================================


# 1. SETUP & LIBRARIES

source("code/setup.R")

library(ggplot2)
library(dplyr)
library(tidyr)

dir.create("outputs/week03",
           recursive = TRUE,
           showWarnings = FALSE)


# 2. EXPLORE GOALS DATA

# Inspect the count variables in match_data
dim(match_data)
names(match_data)
str(match_data[, c("goals_scored", "goals_conceded")])
summary(match_data[, c("goals_scored", "goals_conceded")])

# Check for missing values
colSums(is.na(match_data[, c("goals_scored", "goals_conceded")]))

# Frequency tables of goal counts
table(match_data$goals_scored)
table(match_data$goals_conceded)


# 3. MEAN VS VARIANCE COMPARISON (EQUIDISPERSION CHECK)

# Poisson regression assumes mean == variance (dispersion ratio ~ 1).
goals_summary <- data.frame(
  outcome = c("goals_scored", "goals_conceded"),
  n_matches = c(
    sum(!is.na(match_data$goals_scored)),
    sum(!is.na(match_data$goals_conceded))
  ),
  min = c(
    min(match_data$goals_scored, na.rm = TRUE),
    min(match_data$goals_conceded, na.rm = TRUE)
  ),
  max = c(
    max(match_data$goals_scored, na.rm = TRUE),
    max(match_data$goals_conceded, na.rm = TRUE)
  ),
  mean = c(
    mean(match_data$goals_scored, na.rm = TRUE),
    mean(match_data$goals_conceded, na.rm = TRUE)
  ),
  variance = c(
    var(match_data$goals_scored, na.rm = TRUE),
    var(match_data$goals_conceded, na.rm = TRUE)
  )
) %>%
  mutate(
    var_to_mean_ratio = round(variance / mean, 3),
    mean = round(mean, 3),
    variance = round(variance, 3)
  )

print(goals_summary)

write.csv(
  goals_summary,
  "outputs/week03/saema_goals_mean_variance.csv",
  row.names = FALSE
)


# 4. OBSERVED COUNTS VS THEORETICAL POISSON DISTRIBUTION

# Compare empirical goal frequencies against Poisson(lambda = sample mean)
build_poisson_df <- function(x, label) {
  x <- x[!is.na(x)]
  k_vals <- 0:max(x)
  obs_prop <- as.numeric(table(factor(x, levels = k_vals))) / length(x)
  pois_prob <- dpois(k_vals, lambda = mean(x))
  
  data.frame(
    outcome = label,
    goals = k_vals,
    observed = obs_prop,
    poisson_expected = pois_prob
  )
}

dist_df <- bind_rows(
  build_poisson_df(match_data$goals_scored, "Goals Scored"),
  build_poisson_df(match_data$goals_conceded, "Goals Conceded")
)

p1 <- ggplot(dist_df, aes(x = goals)) +
  geom_col(aes(y = observed), fill = "#4C78A8", alpha = 0.8, width = 0.7) +
  geom_line(aes(y = poisson_expected), color = "#E45756", linewidth = 1) +
  geom_point(aes(y = poisson_expected), color = "#E45756", size = 2.5) +
  facet_wrap(~ outcome, scales = "free_x") +
  scale_x_continuous(breaks = 0:10) +
  labs(
    title = "Observed Goal Distributions vs. Theoretical Poisson Fit",
    subtitle = "Bars = observed proportion of matches | Red line = Poisson(lambda = sample mean)",
    x = "Number of Goals",
    y = "Proportion of Matches"
  ) +
  theme_minimal()

print(p1)

ggsave(
  "outputs/week03/saema_goals_poisson_fit.png",
  plot = p1,
  width = 9,
  height = 5.5,
  dpi = 300
)


# 5. NULL POISSON GLMs (INTERCEPT-ONLY CHECK)

# Fit null Poisson GLMs with log link to verify exp(intercept) == sample mean
m_scored_null <- glm(goals_scored ~ 1, family = poisson(link = "log"), data = match_data)
m_conceded_null <- glm(goals_conceded ~ 1, family = poisson(link = "log"), data = match_data)

summary(m_scored_null)
summary(m_conceded_null)

# Confirm back-transformed intercept equals sample mean
exp(coef(m_scored_null))
exp(coef(m_conceded_null))


# 6. SUMMARY NOTES FOR REPORT & DECISION-NOTES.MD

# - Why Poisson suits goals_scored and goals_conceded:
#   1. Both outcomes are discrete, non-negative integer counts (0, 1, 2, ...).
#   2. A normal linear model (lm) is unsuitable because counts are bounded at zero,
#      right-skewed, and have variance that scales with the mean.
#   3. The canonical log link ensures predicted goal rates exp(X * beta) are always > 0.
# - Mean vs. Variance check:
#   Check the printed goals_summary table (var_to_mean_ratio):
#   - Ratio ~ 1 supports standard Poisson equidispersion.
#   - Ratio noticeably > 1 indicates overdispersion (to test formally in Week 06).


# 7. CHECK SAVED OUTPUTS

list.files("outputs/week03")
