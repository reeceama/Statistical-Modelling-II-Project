
# Week 03 - Introduction to GLMs
# Rough exploratory work: Sabrina
# Binary response: injured
# Justification of the binomial GLM and logit link

source("code/setup.R")


# ----- 1. Explore the binary response -----

# The response variable injured records whether or not
# a player experienced an injury during the season.

str(player_data$injured)
table(player_data$injured, useNA = "ifany")

# Convert the injury response to 0 and 1.
# 0 represents no injury and 1 represents injury.

injury_data <- player_data

injury_labels <- tolower(trimws(
  as.character(injury_data$injured)
))

injury_data$injured_binary <- ifelse(
  injury_labels %in% c("1", "yes", "true", "injured"), 1,
  ifelse(
    injury_labels %in% c("0", "no", "false", "not injured"),
    0, NA_real_
  )
)

# Check that all non-missing responses were recognised.

if (any(!is.na(injury_data$injured) &
        is.na(injury_data$injured_binary))) {
  stop("Check the coding of the injured variable.")
}

# Exclude observations with missing injury status.

injury_data <- injury_data[
  !is.na(injury_data$injured_binary), 
]

# Overall number and proportion of injured players.

n_players <- nrow(injury_data)
n_injured <- sum(injury_data$injured_binary)
injury_rate <- mean(injury_data$injured_binary)

cat("Number of players:", n_players, "\n")
cat("Number injured:", n_injured, "\n")
cat("Number not injured:", n_players - n_injured, "\n")
cat("Overall injury rate:", round(100 * injury_rate, 2), "%\n")

# Exact 95% confidence interval for the overall injury rate.

overall_ci <- binom.test(n_injured, n_players)$conf.int

print(overall_ci)


# ----- 2. Justification of the binomial GLM -----

# Each player has a binary response, Yi = 0 or 1.
# Therefore, Yi follows a Bernoulli distribution with
# injury probability pi, which is a binomial distribution
# with one trial.
#
# Yi ~ Binomial(1, pi)
#
# E(Yi) = pi
# Var(Yi) = pi * (1 - pi)
#
# Unlike normal linear regression, the variance depends
# on the mean and is not assumed to be constant.
#
# A normal linear model could also produce predicted
# probabilities outside the interval [0, 1].
# A binomial GLM avoids this problem.


# ----- 3. Justification of the logit link -----

# The canonical link for the binomial distribution is
# the logit link:
#
# log(pi / (1 - pi)) = eta_i
#
# where eta_i is the linear predictor:
#
# eta_i = beta_0 + beta_1*x_1 + ... + beta_p*x_p
#
# The inverse logit transformation is:
#
# pi = exp(eta_i) / (1 + exp(eta_i))
#
# This ensures fitted probabilities lie between 0 and 1
# while allowing the linear predictor to take any real value.
#
# Regression coefficients represent changes in log odds.
# Exponentiating a coefficient gives an odds ratio.
#
# These properties make logistic regression suitable
# for modelling the probability of player injury.


# ----- 4. Injury rates across key predictors -----

# Calculate the number of players, number injured,
# observed injury rate and 95% confidence interval
# for each predictor group.

rate_summary <- function(variable, variable_name) {
  
  valid <- !is.na(variable)
  
  groups <- split(
    injury_data$injured_binary[valid],
    variable[valid],
    drop = TRUE
  )
  
  results <- lapply(names(groups), function(group) {
    
    y <- groups[[group]]
    
    total <- length(y)
    injured <- sum(y)
    rate <- mean(y)
    
    ci <- binom.test(injured, total)$conf.int
    
    data.frame(
      predictor = variable_name,
      group = group,
      players = total,
      injured = injured,
      injury_rate = rate,
      lower_ci = ci[1],
      upper_ci = ci[2]
    )
  })
  
  do.call(rbind, results)
}


# ----- 4.1 Training load -----

# Investigate whether injury rates change as training
# load increases from level 1 to level 5.

training_rates <- rate_summary(
  injury_data$training_load,
  "Training load"
)

print(training_rates)


# ----- 4.2 Previous injuries -----

# Players with a history of injury may have a different
# probability of experiencing another injury.

previous_rates <- rate_summary(
  injury_data$prev_injuries,
  "Previous injuries"
)

print(previous_rates)


# ----- 4.3 Playing position -----

# Different playing positions may involve different
# physical demands and injury risks.

position_rates <- rate_summary(
  injury_data$position,
  "Position"
)

print(position_rates)


# ----- 4.4 Age groups -----

# Group age into intervals to compare injury rates
# without producing a separate estimate for every age.

injury_data$age_group <- cut(
  injury_data$age,
  breaks = c(-Inf, 20, 25, 30, Inf),
  labels = c("Under 20", "20-24", "25-29", "30+"),
  right = FALSE
)

age_rates <- rate_summary(
  injury_data$age_group,
  "Age group"
)

print(age_rates)


# ----- 5. Plot observed injury rates -----

# Error bars show exact 95% binomial confidence intervals.
# Wider intervals indicate greater uncertainty, often
# because fewer players are present in a group.
#
# The dashed horizontal line shows the overall injury rate.

plot_injury_rates <- function(results, title, x_label) {
  
  centres <- barplot(
    100 * results$injury_rate,
    names.arg = results$group,
    col = "steelblue",
    border = NA,
    ylim = c(0, 100),
    main = title,
    xlab = x_label,
    ylab = "Injury rate (%)",
    cex.names = 0.85
  )
  
  # Add 95% confidence intervals.
  
  arrows(
    x0 = centres,
    y0 = 100 * results$lower_ci,
    x1 = centres,
    y1 = 100 * results$upper_ci,
    angle = 90,
    code = 3,
    length = 0.05
  )
  
  # Add the overall injury rate for comparison.
  
  abline(
    h = 100 * injury_rate,
    col = "red",
    lty = 2
  )
  
  # Display the sample size for each group.
  
  text(
    centres,
    rep(4, length(centres)),
    labels = paste0("n=", results$players),
    cex = 0.7
  )
}


# ----- 5.1 Training load and previous injuries -----

png(
  "outputs/week03/sabrina_injury_training_history.png",
  width = 1200, height = 650, res = 120
)

par(mfrow = c(1, 2))

plot_injury_rates(
  training_rates,
  "Injury rate by training load",
  "Training load"
)

plot_injury_rates(
  previous_rates,
  "Injury rate by previous injuries",
  "Previous injuries"
)

dev.off()


# ----- 5.2 Position and age -----

png(
  "outputs/week03/sabrina_injury_position_age.png",
  width = 1200, height = 650, res = 120
)

par(mfrow = c(1, 2))

plot_injury_rates(
  position_rates,
  "Injury rate by position",
  "Playing position"
)

plot_injury_rates(
  age_rates,
  "Injury rate by age group",
  "Age group"
)

dev.off()


# ----- 6. Illustrative binomial GLM -----

# Fit a simple logistic regression using training load
# to demonstrate the binomial family and logit link.
#
# This is an introductory model rather than the final
# injury model, which will be developed in Week 4.

injury_glm <- glm(
  injured_binary ~ training_load,
  family = binomial(link = "logit"),
  data = injury_data
)

summary(injury_glm)

# Exponentiate the coefficients to obtain odds ratios.

odds_ratios <- exp(coef(injury_glm))

print(odds_ratios)

# Check the range of fitted injury probabilities.

probability_range <- range(fitted(injury_glm))

print(probability_range)

# All fitted probabilities should lie between 0 and 1,
# demonstrating the suitability of the inverse logit link.


# ----- 7. Save injury rate summary -----

overall_summary <- data.frame(
  predictor = "Overall",
  group = "All players",
  players = n_players,
  injured = n_injured,
  injury_rate = injury_rate,
  lower_ci = overall_ci[1],
  upper_ci = overall_ci[2]
)

injury_summary <- rbind(
  overall_summary,
  training_rates,
  previous_rates,
  position_rates,
  age_rates
)

# Express injury rates and confidence intervals
# as percentages for easier interpretation.

injury_summary$injury_rate_pct <-
  round(100 * injury_summary$injury_rate, 2)

injury_summary$lower_ci_pct <-
  round(100 * injury_summary$lower_ci, 2)

injury_summary$upper_ci_pct <-
  round(100 * injury_summary$upper_ci, 2)

write.csv(
  injury_summary,
  "outputs/week03/sabrina_injury_rate_summary.csv",
  row.names = FALSE
)


# ----- 8. Overall methodological conclusions -----

# The binary nature of injured supports using a binomial
# GLM with the canonical logit link.
#
# Observed injury rates provide an initial indication
# of how injury probability varies across predictors.
#
# These comparisons are unadjusted and do not account
# for the effects of other explanatory variables.
# Differences in observed injury rates do not establish
# causal relationships.
#
# A multiple logistic regression model in Week 4 can
# investigate these associations while adjusting for
# other relevant predictors.
#
# Players are grouped within teams, so independence
# may require further consideration in later analyses.


# ----- 9. Display results -----

cat("\n----- WEEK 3 INJURY ANALYSIS -----\n")

cat("\nOverall injury rate:",
    round(100 * injury_rate, 2), "%\n")

cat("\nInjury rates by predictor:\n")

print(
  injury_summary[, c(
    "predictor", "group", "players", "injured",
    "injury_rate_pct", "lower_ci_pct", "upper_ci_pct"
  )],
  row.names = FALSE
)

cat("\nIllustrative logistic regression:\n")

print(summary(injury_glm))

cat("\nOdds ratios:\n")

print(odds_ratios)

cat("\nRange of fitted probabilities:\n")

print(probability_range)

cat("\nAll Week 3 outputs have been saved.\n")

# ----- 10. Interpretation of results -----

# Training load:
# Observed injury rates generally increase at higher
# training loads, suggesting a positive association
# between training intensity and injury risk.
# Some groups have wider confidence intervals due
# to smaller sample sizes.

# Previous injuries:
# Injury rates increase with the number of previous
# injuries, suggesting that injury history may be
# an important predictor of future injury.

# Playing position:
# Goalkeepers have the highest observed injury rate.
# However, the confidence intervals overlap across
# positions, so the differences should be interpreted
# cautiously.

# Age:
# Players aged 30 and above have the highest observed
# injury rate. Injury rates generally increase across
# the age groups, suggesting that age may be relevant
# when modelling injury probability.

# Illustrative binomial GLM:
# The training load coefficient is 0.3513 with
# p = 0.00083, providing evidence of a positive
# association between training load and injury.
#
# The odds ratio is exp(0.3513) = 1.421, meaning
# that each one-level increase in training load
# is associated with approximately 42.1% higher
# odds of injury.
#
# The approximate 95% Wald confidence interval
# for the odds ratio is 1.16 to 1.75.
#
# Fitted injury probabilities range from 9.18%
# to 29.18%, demonstrating how the inverse logit
# link keeps predicted probabilities within (0, 1).
#
# Adding training load reduces the deviance from
# 594.71 to 583.27 compared with the null model.

# Overall conclusion:
# The binomial distribution and canonical logit
# link are appropriate for the binary injury response.
# The exploratory plots suggest that training load,
# previous injuries, age and position are worth
# considering in the multiple logistic regression
# model in Week 4.
#
# These findings are unadjusted associations and
# do not establish causation. The confidence intervals
# and standard errors also assume independent players,
# which may be affected by grouping within teams.
