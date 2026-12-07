
# Week 09 - Contingency tables II
# Rough exploratory work: Sabrina
# Section 3: Link log-linear and logistic regression models

source("code/setup.R")

library(dplyr)
library(tidyr)
library(ggplot2)

dir.create(
  "outputs/week09",
  recursive = TRUE,
  showWarnings = FALSE
)


# ----- 1. Prepare the data -----

# Use the same explanatory variables as the
# Week 4 logistic regression model.

week09_data <- player_data[, c(
  "age",
  "training_load",
  "prev_injuries",
  "injured"
)]

week09_data <- na.omit(week09_data)

stopifnot(
  all(week09_data$injured %in% c(0, 1))
)

print(summary(week09_data))

cat(
  "Number of players:",
  nrow(week09_data), "\n"
)


# ----- 2. Recreate the Week 8 contingency table -----

# Examine the marginal association between
# training load and injury status.

training_table <- table(
  Training_Load = week09_data$training_load,
  Injured = week09_data$injured
)

print(training_table)

training_counts <- as.data.frame(training_table)

names(training_counts) <- c(
  "training_load",
  "injured",
  "count"
)

training_counts$training_load <- as.numeric(
  as.character(training_counts$training_load)
)

training_counts$injured <- as.numeric(
  as.character(training_counts$injured)
)

print(training_counts)


# ----- 3. Log-linear model of independence -----

# Under independence, expected cell counts
# depend on training load and injury status,
# but there is no interaction between them.

loglinear_independence <- glm(
  count ~ factor(training_load) + injured,
  family = poisson(link = "log"),
  data = training_counts
)

print(summary(loglinear_independence))


# ----- 4. Log-linear model with an association -----

# Include an interaction between injury status
# and the numerical training load score.
#
# This allows the log odds of injury to change
# linearly with training load.
#
# Training load is included as a factor in the
# main effect to account for the different
# numbers of players at each load level.

loglinear_training <- glm(
  count ~ factor(training_load) +
    injured + injured:training_load,
  family = poisson(link = "log"),
  data = training_counts
)

print(summary(loglinear_training))

# Compare the independence and association
# models using a likelihood ratio test.

training_lrt <- anova(
  loglinear_independence,
  loglinear_training,
  test = "Chisq"
)

print(training_lrt)


# ----- 5. Corresponding logistic regression -----

# Fit a logistic regression using training load
# as the only explanatory variable.
#
# This is an unadjusted model, corresponding
# to the marginal association studied in Week 8.

logistic_training <- glm(
  injured ~ training_load,
  family = binomial(link = "logit"),
  data = week09_data
)

print(summary(logistic_training))

# Compare the training load coefficients.

training_comparison <- data.frame(
  model = c(
    "Logistic regression",
    "Poisson log-linear model"
  ),
  coefficient = c(
    unname(coef(logistic_training)["training_load"]),
    unname(coef(loglinear_training)[
      "injured:training_load"
    ])
  )
)

training_comparison$odds_ratio <-
  exp(training_comparison$coefficient)

print(training_comparison)

# Both models should estimate the same change
# in log odds for a one-unit increase in
# training load.


# ----- 6. Refit the Week 4 logistic model -----

# The original Week 4 model adjusts for age,
# training load and previous injuries.

week04_logistic <- glm(
  injured ~ age + training_load + prev_injuries,
  family = binomial(link = "logit"),
  data = week09_data
)

print(summary(week04_logistic))

print(exp(coef(week04_logistic)))


# ----- 7. Construct grouped injury counts -----

# Group players with identical values of age,
# training load and previous injuries.
#
# Each combination of explanatory variables
# defines a covariate profile.

profile_counts <- week09_data %>%
  group_by(age, training_load, prev_injuries) %>%
  summarise(
    total = n(),
    injured_count = sum(injured),
    not_injured_count = sum(injured == 0),
    .groups = "drop"
  ) %>%
  mutate(
    profile = factor(row_number())
  )

print(head(profile_counts))

cat(
  "Number of observed covariate profiles:",
  nrow(profile_counts), "\n"
)

# Create two rows for each observed profile:
# one for injured and one for non-injured players.
#
# Retain zero counts so that both possible
# injury outcomes are represented.

profile_long <- profile_counts %>%
  pivot_longer(
    cols = c(not_injured_count, injured_count),
    names_to = "injury_status",
    values_to = "count"
  ) %>%
  mutate(
    injured = ifelse(
      injury_status == "injured_count",
      1, 0
    )
  )

print(head(profile_long))

stopifnot(
  sum(profile_long$count) == nrow(week09_data)
)


# ----- 8. Fit the equivalent log-linear model -----

# Include a separate baseline effect for each
# observed combination of explanatory variables.
#
# This accounts for the distribution of the
# explanatory variables without imposing
# restrictions on their joint frequencies.
#
# Interactions with injury status represent
# the effects on the log odds of injury.

week09_loglinear <- glm(
  count ~ profile + injured +
    injured:age +
    injured:training_load +
    injured:prev_injuries,
  family = poisson(link = "log"),
  data = profile_long,
  control = glm.control(maxit = 100)
)

cat(
  "Log-linear model converged:",
  week09_loglinear$converged, "\n"
)

# For a given covariate profile, let mu1 and mu0
# denote the expected injured and non-injured
# counts respectively.
#
# The log odds of injury are:
#
# log(mu1 / mu0) = log(mu1) - log(mu0)
#
# The profile-specific baseline cancels out,
# leaving the same linear predictor as the
# Week 4 logistic regression model.


# ----- 9. Compare coefficients and odds ratios -----

logistic_terms <- c(
  "(Intercept)",
  "age",
  "training_load",
  "prev_injuries"
)

loglinear_terms <- c(
  "injured",
  "injured:age",
  "injured:training_load",
  "injured:prev_injuries"
)

logistic_estimates <- unname(
  coef(week04_logistic)[logistic_terms]
)

loglinear_estimates <- unname(
  coef(week09_loglinear)[loglinear_terms]
)

logistic_se <- unname(
  sqrt(diag(vcov(week04_logistic)))[
    logistic_terms
  ]
)

loglinear_se <- unname(
  sqrt(diag(vcov(week09_loglinear)))[
    loglinear_terms
  ]
)

coefficient_comparison <- data.frame(
  term = logistic_terms,
  logistic_coefficient = logistic_estimates,
  loglinear_coefficient = loglinear_estimates,
  logistic_standard_error = logistic_se,
  loglinear_standard_error = loglinear_se,
  logistic_odds_ratio = exp(logistic_estimates),
  loglinear_odds_ratio = exp(loglinear_estimates)
)

coefficient_comparison$absolute_difference <-
  abs(
    coefficient_comparison$logistic_coefficient -
      coefficient_comparison$loglinear_coefficient
  )

print(coefficient_comparison, digits = 6)

# Small numerical differences may occur because
# the models use different fitting algorithms.

max_coefficient_difference <- max(
  coefficient_comparison$absolute_difference
)

cat(
  "Maximum coefficient difference:",
  max_coefficient_difference, "\n"
)


# ----- 10. Compare fitted injury probabilities -----

# Convert the fitted log-linear expected counts
# into conditional injury probabilities.
#
# P(injured) = mu1 / (mu0 + mu1)

profile_long$fitted_count <- fitted(
  week09_loglinear
)

probability_comparison <- profile_long %>%
  group_by(
    profile,
    age,
    training_load,
    prev_injuries
  ) %>%
  summarise(
    observed_total = sum(count),
    fitted_total = sum(fitted_count),
    loglinear_probability =
      sum(fitted_count[injured == 1]) /
      sum(fitted_count),
    .groups = "drop"
  )

probability_comparison$logistic_probability <-
  predict(
    week04_logistic,
    newdata = probability_comparison,
    type = "response"
  )

probability_comparison$absolute_difference <-
  abs(
    probability_comparison$logistic_probability -
      probability_comparison$loglinear_probability
  )

print(head(probability_comparison))

max_probability_difference <- max(
  probability_comparison$absolute_difference
)

cat(
  "Maximum fitted probability difference:",
  max_probability_difference, "\n"
)

# Check whether the two models agree within
# a small numerical tolerance.

equivalence_summary <- data.frame(
  observations = nrow(week09_data),
  covariate_profiles = nrow(profile_counts),
  loglinear_converged = week09_loglinear$converged,
  maximum_coefficient_difference =
    max_coefficient_difference,
  maximum_probability_difference =
    max_probability_difference,
  coefficients_agree =
    max_coefficient_difference < 0.0001,
  probabilities_agree =
    max_probability_difference < 0.0001
)

print(equivalence_summary)


# ----- 11. Compare marginal and adjusted effects -----

# Compare the unadjusted training load association
# with the association after adjusting for age
# and previous injuries.

training_effect_comparison <- data.frame(
  model = c(
    "Unadjusted logistic",
    "Unadjusted log-linear",
    "Adjusted logistic (Week 4)",
    "Adjusted log-linear"
  ),
  coefficient = c(
    unname(coef(logistic_training)[
      "training_load"
    ]),
    unname(coef(loglinear_training)[
      "injured:training_load"
    ]),
    unname(coef(week04_logistic)[
      "training_load"
    ]),
    unname(coef(week09_loglinear)[
      "injured:training_load"
    ])
  )
)

training_effect_comparison$odds_ratio <-
  exp(training_effect_comparison$coefficient)

print(training_effect_comparison, digits = 6)

# The unadjusted and adjusted odds ratios need
# not be identical because they describe
# different associations.
#
# The adjusted model holds age and previous
# injuries constant, whereas the unadjusted
# model does not.
#
# Differences may also reflect the
# non-collapsibility of odds ratios.


# ----- 12. Plot fitted probability comparison -----

# If the models are equivalent, their fitted
# injury probabilities should lie on the
# diagonal reference line.

probability_plot <- ggplot(
  probability_comparison,
  aes(
    x = logistic_probability,
    y = loglinear_probability
  )
) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    colour = "grey40",
    linewidth = 0.8
  ) +
  geom_point(
    aes(size = observed_total),
    colour = "steelblue",
    alpha = 0.65
  ) +
  scale_x_continuous(
    labels = scales::label_percent(),
    limits = c(0, 1)
  ) +
  scale_y_continuous(
    labels = scales::label_percent(),
    limits = c(0, 1)
  ) +
  coord_equal() +
  labs(
    title = "Logistic and log-linear model comparison",
    subtitle = "Fitted injury probabilities by covariate profile",
    x = "Logistic regression probability",
    y = "Log-linear model probability",
    size = "Players per profile",
    caption = "Dashed line represents identical fitted probabilities"
  ) +
  theme_minimal(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold"),
    panel.grid.minor = element_blank(),
    legend.position = "bottom"
  )

print(probability_plot)

ggsave(
  "outputs/week09/sabrina_model_equivalence.png",
  plot = probability_plot,
  width = 8,
  height = 7,
  dpi = 300
)


# ----- 13. Save comparison tables -----

write.csv(
  coefficient_comparison,
  "outputs/week09/sabrina_coefficient_comparison.csv",
  row.names = FALSE
)

write.csv(
  probability_comparison,
  "outputs/week09/sabrina_probability_comparison.csv",
  row.names = FALSE
)

write.csv(
  training_effect_comparison,
  "outputs/week09/sabrina_training_effect_comparison.csv",
  row.names = FALSE
)

write.csv(
  equivalence_summary,
  "outputs/week09/sabrina_equivalence_summary.csv",
  row.names = FALSE
)


# ----- 14. Methodological conclusions -----

# Logistic regression models the conditional
# probability of injury, whereas log-linear
# modelling describes expected cell counts.

# With an unrestricted baseline for each
# observed covariate profile, the injury
# interaction coefficients in the log-linear
# model correspond to the logistic coefficients.

# Exponentiating these coefficients gives
# the corresponding injury odds ratios.

# The numerical comparison checks whether
# both approaches produce equivalent
# coefficient estimates and fitted probabilities.

# Age and previous injuries have been retained
# in their original numerical form to preserve
# the specification of the Week 4 model.

# Categorising these variables would change
# the model and could result in information loss.

# The log-linear model contains many nuisance
# parameters because each observed covariate
# profile has its own baseline effect.

# Logistic regression is therefore more direct
# and convenient when injury status is the
# response of primary interest.

# Log-linear models are useful when examining
# joint associations in contingency tables
# without specifying a single response variable.

# The equivalence between the fitted models
# does not establish that either model is
# necessarily a good fit to the data.

# Both approaches assume independent observations.
# Potential dependence between players within
# teams remains a limitation.

# The estimated associations should not be
# interpreted as causal relationships.


# ----- 15. Display final results -----

cat("\n----- WEEK 9 LOG-LINEAR MODELS -----\n")

cat("\nTraining load likelihood ratio test:\n")
print(training_lrt)

cat("\nUnadjusted model comparison:\n")
print(training_comparison, digits = 6)

cat("\nAdjusted coefficient comparison:\n")
print(coefficient_comparison, digits = 6)

cat("\nMarginal and adjusted training effects:\n")
print(training_effect_comparison, digits = 6)

cat("\nModel equivalence summary:\n")
print(equivalence_summary, digits = 6)

cat("\nAll Week 9 outputs have been saved.\n")
# ----- 16. Interpretation of results -----

# The analysis included 620 players grouped into
# 224 unique covariate profiles based on age,
# training load and previous injuries.

# The adjusted Poisson log-linear model
# converged successfully.

# The maximum absolute difference between the
# logistic and log-linear coefficients was
# approximately 4.44e-15.

# The maximum absolute difference between their
# fitted injury probabilities was approximately
# 5.00e-16.

# These differences are effectively zero and
# arise from numerical rounding.

# This demonstrates the equivalence between
# the Week 4 logistic regression model and the
# appropriately specified Poisson log-linear model.

# Both unadjusted models produced a training
# load coefficient of 0.351318 and an odds
# ratio of 1.42094.

# Before adjustment, a one-unit increase in
# training load is associated with a 42.09%
# increase in the odds of injury.

# Both adjusted models produced a training
# load coefficient of 0.320054 and an odds
# ratio of 1.37720.

# After controlling for age and previous
# injuries, a one-unit increase in training
# load is associated with a 37.72% increase
# in the odds of injury.

# The positive association remains after
# adjustment, although its magnitude decreases.

# Differences between marginal and conditional
# odds ratios may reflect adjustment for other
# predictors and the non-collapsibility of
# odds ratios.

# The fitted probability plot shows that all
# points lie on the diagonal reference line,
# supporting the numerical equivalence of
# the two modelling approaches.

# The log-linear model requires a separate
# baseline parameter for each covariate profile.

# Logistic regression is therefore more
# convenient when injury status is the
# response of primary interest.

# Log-linear modelling remains useful for
# investigating joint associations between
# variables in contingency tables.

# Overall, the analysis establishes a direct
# connection between the Week 8 contingency
# table analysis and the Week 4 logistic
# regression model.

# Model equivalence does not establish
# goodness of fit or a causal relationship.