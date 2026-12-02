# Week 09 — Contingency tables II
# Rough exploratory work: Summer
# Keep everything; move good work into week09_final.R.
# Save outputs to outputs/week09/ with your name in the file name.

source("code/setup.R")

# SECTION 1 - Prepare variables

# Research question:
# How are playing position, training load
# and injury status associated?

# Check that the player dataset is loaded
head(player_data)
dim(player_data)
str(player_data)

# Check playing positions
table(player_data$position)

# Check training load
table(player_data$training_load)

# Check injury status
table(player_data$injured)

# Keep complete observations
week09_data <- player_data[
  complete.cases(
    player_data[, c(
      "position", "training_load", "injured"
    )]
  ),
  c("position", "training_load", "injured")
]

# Convert position to a categorical variable
week09_data$position <- factor(
  week09_data$position
)

# Convert training load into numeric scores
training_scores <- as.numeric(
  as.character(week09_data$training_load)
)

# Check that training load scores are 1 to 5
stopifnot(all(training_scores %in% 1:5))

# Create three provisional training load bands
# Low = 1-2, Medium = 3, High = 4-5
week09_data$load_band <- cut(
  training_scores,
  breaks = c(0, 2, 3, 5),
  labels = c("Low", "Medium", "High")
)

# Convert injury status to a factor
week09_data$injured <- factor(
  week09_data$injured,
  levels = c(0, 1),
  labels = c("Not injured", "Injured")
)

# Check the prepared categories
table(week09_data$load_band)
table(week09_data$injured)

# SECTION 2 - Three-way contingency table

# Create a table for:
# Position x Training Load Band x Injured

three_way_table <- xtabs(
  ~ position + load_band + injured,
  data = week09_data
)

# Display the three-way table
print(three_way_table)

# Display a more readable version
ftable(three_way_table)

# Check the total number of observations
sum(three_way_table)

# Count cells containing zero observations
sum(three_way_table == 0)

# Convert the table into a data frame
# for log-linear modelling
table_data <- as.data.frame(
  three_way_table
)

# Display the first rows
head(table_data)

# SECTION 3 - Fit log-linear models

# Model 1: Mutual independence
# Includes only main effects
model_independence <- glm(
  Freq ~ position + load_band + injured,
  data = table_data,
  family = poisson(link = "log")
)

# Display model results
summary(model_independence)


# Model 2: All two-way associations
# Allows pairwise relationships
model_two_way <- glm(
  Freq ~ (position + load_band + injured)^2,
  data = table_data,
  family = poisson(link = "log")
)

# Display model results
summary(model_two_way)


# Model 3: Saturated model
# Includes the three-way interaction
model_saturated <- glm(
  Freq ~ position * load_band * injured,
  data = table_data,
  family = poisson(link = "log")
)

# Summarise model fits
model_summary <- data.frame(
  Model = c(
    "Independence",
    "All two-way associations",
    "Saturated"
  ),
  Residual_Deviance = c(
    deviance(model_independence),
    deviance(model_two_way),
    deviance(model_saturated)
  ),
  Residual_Df = c(
    df.residual(model_independence),
    df.residual(model_two_way),
    df.residual(model_saturated)
  )
)

print(model_summary)


# SECTION 4 - Preliminary model fit checks

# Check the independence model's fit
pchisq(
  deviance(model_independence),
  df = df.residual(model_independence),
  lower.tail = FALSE
)

# Check the two-way model's fit
pchisq(
  deviance(model_two_way),
  df = df.residual(model_two_way),
  lower.tail = FALSE
)

# Compare two-way and saturated models
# to assess the three-way interaction
anova(
  model_two_way,
  model_saturated,
  test = "Chisq"
)

# Check the expected counts
# under the two-way model
fitted_counts <- fitted(model_two_way)

# Number of fitted counts below 5
sum(fitted_counts < 5)

# Smallest fitted count
min(fitted_counts)

# SECTION 5 - Interpretation of log-linear models

# A three-way contingency table was created
# using playing position, training load band
# and current injury status.

# The analysis included 620 players.

# No cells in the observed table had zero counts.

# Three Poisson log-linear models were fitted:
# 1. Independence model
# 2. All two-way associations
# 3. Saturated model

# The independence model had:
# Residual deviance = 33.7684
# Residual degrees of freedom = 17
# Approximate p-value = 0.00899

# This suggests that mutual independence
# does not adequately describe the data.

# The two-way association model had:
# Residual deviance = 4.9676
# Residual degrees of freedom = 6
# Approximate p-value = 0.548

# There was no significant evidence
# of lack of fit for the two-way model.

# The three-way interaction test gave
# an approximate p-value of 0.548.

# Adding a three-way interaction did not
# significantly improve the model fit.

# The simpler two-way model therefore
# appears reasonable for further analysis.

# However, three fitted cell counts were
# below 5, with the smallest around 2.085.

# The chi-squared approximations should
# therefore be interpreted cautiously.

# These results indicate statistical
# associations, not causal relationships.

# Training load bands should be confirmed
# with the group before final reporting.

# SECTION 6 - Save Week 9 results

# Create the output folder
dir.create(
  "outputs/week09",
  recursive = TRUE,
  showWarnings = FALSE
)

# Save the three-way contingency table
write.csv(
  table_data,
  "outputs/week09/summer_three_way_table.csv",
  row.names = FALSE
)

# Save the log-linear model comparison
write.csv(
  model_summary,
  "outputs/week09/summer_loglinear_models.csv",
  row.names = FALSE
)

# Compare observed and fitted frequencies
observed_fitted <- data.frame(
  table_data,
  Fitted_Two_Way = round(
    fitted(model_two_way), 2
  )
)

# Display the comparison
print(observed_fitted)

# Save the observed and fitted frequencies
write.csv(
  observed_fitted,
  "outputs/week09/summer_observed_fitted.csv",
  row.names = FALSE
)
