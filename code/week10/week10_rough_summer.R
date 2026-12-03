# Week 10 — Specialised models
# Rough exploratory work: Summer
# Keep everything; move good work into week10_final.R.
# Save outputs to outputs/week10/ with your name in the file name.

source("code/setup.R")
# SECTION 1 - Explore playing time and injury

# Research question:
# Is playing time associated with injury
# status after accounting for other predictors?

# Check that the dataset loaded
head(player_data)
dim(player_data)
str(player_data)

# Examine playing time
summary(player_data$minutes_played)

# Examine injury status
table(player_data$injured)

# Check missing values
colSums(is.na(player_data))

# Prepare data for the models
week10_data <- player_data[
  complete.cases(
    player_data[, c(
      "injured",
      "age",
      "training_load",
      "prev_injuries",
      "minutes_played"
    )]
  ),
]

# Express playing time in thousands of minutes
# This makes coefficients easier to interpret
week10_data$minutes_1000 <-
  week10_data$minutes_played / 1000

# Confirm the data
summary(week10_data$minutes_1000)
dim(week10_data)

# SECTION 2 - Baseline logistic regression model

# Use Summer's provisional Week 4 model
# without minutes played

baseline_model <- glm(
  injured ~ age + training_load + prev_injuries,
  data = week10_data,
  family = binomial(link = "logit")
)

# Display the model results
summary(baseline_model)

# Check model AIC
AIC(baseline_model)

# SECTION 3 - Logistic model with playing time

# Add minutes played as an explanatory variable

exposure_model <- glm(
  injured ~ age + training_load +
    prev_injuries + minutes_1000,
  data = week10_data,
  family = binomial(link = "logit")
)

# Display the new model
summary(exposure_model)

# Check model AIC
AIC(exposure_model)

# SECTION 4 - Compare the two models

# Compare AIC values
AIC(
  baseline_model,
  exposure_model
)

# Likelihood ratio test
# Does adding minutes played improve model fit?

anova(
  baseline_model,
  exposure_model,
  test = "Chisq"
)

# Calculate odds ratio for minutes played
minutes_or <- exp(
  coef(exposure_model)["minutes_1000"]
)

# Display the odds ratio
minutes_or

# Calculate an approximate 95% confidence interval
minutes_se <- sqrt(
  vcov(exposure_model)[
    "minutes_1000", "minutes_1000"
  ]
)

minutes_ci <- exp(
  coef(exposure_model)["minutes_1000"] +
    c(-1, 1) * qnorm(0.975) * minutes_se
)

# Display the confidence interval
minutes_ci

# SECTION 5 - Interpretation of Week 10 results

# This analysis investigated whether minutes played
# improves a logistic regression model of injury.

# The baseline model included:
# age, training_load and prev_injuries.

# The exposure model also included minutes_1000.

# The baseline model had an AIC of 547.27.

# The exposure model had an AIC of 548.97.

# The baseline model therefore had the lower AIC.

# The likelihood ratio test gave a
# p-value of approximately 0.5853.

# This is greater than the 5% significance level.

# There is insufficient evidence that adding
# minutes played improves the model fit.

# The odds ratio for an additional 1000 minutes
# played was approximately 1.091.

# The approximate 95% confidence interval
# was 0.799 to 1.489.

# Since the confidence interval includes 1,
# there is insufficient evidence of an
# association after adjusting for the
# other variables in this model.

# The results do not prove that playing time
# has no association with injury status.

# Total minutes played may also be affected
# by injury, so causation cannot be established.

# The analysis uses a provisional logistic model
# and should be checked against the group's
# agreed Week 4 model.

# SECTION 6 - Save Week 10 results

# Create the output folder
dir.create(
  "outputs/week10",
  recursive = TRUE,
  showWarnings = FALSE
)

# Create a model comparison table
model_comparison <- data.frame(
  Model = c("Baseline", "With minutes played"),
  AIC = c(
    AIC(baseline_model),
    AIC(exposure_model)
  ),
  Residual_Deviance = c(
    deviance(baseline_model),
    deviance(exposure_model)
  ),
  Residual_Df = c(
    df.residual(baseline_model),
    df.residual(exposure_model)
  )
)

# Display model comparison
print(model_comparison)

# Save model comparison
write.csv(
  model_comparison,
  "outputs/week10/summer_model_comparison.csv",
  row.names = FALSE
)


# Create a table of the minutes effect
minutes_results <- data.frame(
  Predictor = "Minutes played (per 1000)",
  Odds_Ratio = as.numeric(minutes_or),
  CI_Lower = minutes_ci[1],
  CI_Upper = minutes_ci[2],
  P_Value = summary(exposure_model)$coefficients[
    "minutes_1000", "Pr(>|z|)"
  ]
)

# Display results
print(minutes_results)

# Save odds ratio results
write.csv(
  minutes_results,
  "outputs/week10/summer_minutes_effect.csv",
  row.names = FALSE
)


