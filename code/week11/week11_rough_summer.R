# Week 11 — Generalised linear mixed models
# Rough exploratory work: Summer
# Keep everything; move good work into week11_final.R.
# Save outputs to outputs/week11/ with your name in the file name.

source("code/setup.R")
# SECTION 1 - Prepare the player dataset

# Research question:
# Does playing time vary between football teams
# after accounting for training load and position?

# Load the mixed-effects package
library(lme4)

# Check that the player dataset loaded
head(player_data)
dim(player_data)
str(player_data)

# Check the teams
table(player_data$team)

# Check the number of teams
nlevels(factor(player_data$team))

# Examine minutes played
summary(player_data$minutes_played)

# Check for missing values
colSums(is.na(player_data))

# Keep complete observations for modelling
week11_data <- player_data[
  complete.cases(
    player_data[, c(
      "minutes_played",
      "training_load",
      "position",
      "team"
    )]
  ),
]

# Ensure team and position are factors
week11_data$team <- factor(week11_data$team)
week11_data$position <- factor(week11_data$position)

# Check the prepared dataset
dim(week11_data)
nlevels(week11_data$team)

# SECTION 2 - Fit the Week 2 linear model

# Use the group's agreed Week 2 model
# without a random team intercept

linear_model_w11 <- lm(
  minutes_played ~ training_load + position,
  data = week11_data
)

# Display the model results
summary(linear_model_w11)

# Check the AIC
AIC(linear_model_w11)

# SECTION 3 - Random team intercept model

# Fit a linear mixed-effects model
# with a random intercept for each team

mixed_model_w11 <- lmer(
  minutes_played ~ training_load + position +
    (1 | team),
  data = week11_data,
  REML = FALSE
)

# Display the mixed-effects model
summary(mixed_model_w11)

# Examine the random-effects variance
VarCorr(mixed_model_w11)

# Check whether the model has a singular fit
isSingular(mixed_model_w11)

# Display the AIC
AIC(mixed_model_w11)

# SECTION 4 - Examine team-level variance

# Extract the estimated between-team variance
team_variance <- as.numeric(
  VarCorr(mixed_model_w11)$team[1, 1]
)

# Calculate residual variance
residual_variance <- sigma(mixed_model_w11)^2

# Display both variance estimates
team_variance
residual_variance

# Calculate the intraclass correlation
# coefficient (ICC)

icc <- team_variance /
  (team_variance + residual_variance)

# Display the ICC
icc

# Compare AIC values for the two models
AIC(
  linear_model_w11,
  mixed_model_w11
)

# SECTION 5 - Interpretation of Week 11 results

# This analysis investigated whether playing time
# varies between football teams after accounting
# for training load and playing position.

# The dataset included 620 players from 24 teams.

# An ordinary linear regression model was fitted
# using training_load and position.

# A linear mixed-effects model was then fitted
# with a random intercept for team.

# The estimated between-team variance was
# approximately 6373.214 minutes squared.

# The residual variance was approximately
# 356058.9 minutes squared.

# The intraclass correlation coefficient
# was approximately 0.01758 (1.76%).

# This suggests that only a small proportion
# of the remaining variation in playing time
# is attributable to differences between teams.

# The ordinary linear model had an AIC
# of approximately 9707.756.

# The mixed-effects model had an AIC
# of approximately 9707.969.

# The AIC values were very similar.

# Therefore, adding a random team intercept
# did not meaningfully improve model fit
# according to AIC.

# The mixed-effects model was not singular.

# However, this does not establish that
# the random team intercept is necessary.

# These results are exploratory and should
# be checked against the group's agreed
# Week 2 linear regression specification.

# SECTION 6 - Save Week 11 results

# Create the Week 11 output folder
dir.create(
  "outputs/week11",
  recursive = TRUE,
  showWarnings = FALSE
)

# Create model comparison table
model_comparison_w11 <- data.frame(
  Model = c(
    "Ordinary linear regression",
    "Random intercept mixed model"
  ),
  AIC = c(
    AIC(linear_model_w11),
    AIC(mixed_model_w11)
  )
)

# Display comparison
print(model_comparison_w11)

# Save the model comparison
write.csv(
  model_comparison_w11,
  "outputs/week11/summer_model_comparison.csv",
  row.names = FALSE
)


# Create variance and ICC summary
variance_results_w11 <- data.frame(
  Team_Variance = team_variance,
  Residual_Variance = residual_variance,
  Team_SD = sqrt(team_variance),
  Residual_SD = sqrt(residual_variance),
  ICC = icc,
  ICC_Percent = icc * 100
)

# Display variance results
print(variance_results_w11)

# Save variance results
write.csv(
  variance_results_w11,
  "outputs/week11/summer_variance_icc.csv",
  row.names = FALSE
)

