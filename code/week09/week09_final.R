# Week 09 — Contingency tables II
#
# 1. Three-way table: position x training load band x injured, and the first log-linear models.
# 2. Log-linear model selection: which two-way associations can be removed.
# 3. Link to logistic regression: the log-linear model gives the same estimates as the week 4 logistic model.
# 4. Conditional odds ratios: position and injury within each training load level.
# 5. Match data: home/away x opponent strength band x result.
# The overall conclusion is at the end.

source("code/setup.R")
library(dplyr)
library(tidyr)
library(ggplot2)

# Every output from this file is saved in outputs/week09/final, separate from the rough work outputs.
dir.create("outputs/week09/final", showWarnings = FALSE, recursive = TRUE)


# ---- Summer: 1. three-way table and first log-linear models ----

# ----- 1.1 Preparing the variables -----

# Training load is grouped into three bands: Low (1-2), Medium (3) and High (4-5).
loglin_data <- player_data[, c("position", "training_load", "injured")]
loglin_data$position <- factor(loglin_data$position)
loglin_data$load_band <- cut(loglin_data$training_load, breaks = c(0, 2, 3, 5), labels = c("Low", "Medium", "High"))
loglin_data$injured <- factor(loglin_data$injured, levels = c(0, 1), labels = c("Not injured", "Injured"))
table(loglin_data$load_band)
table(loglin_data$injured)
# 153 players are in the low band, 239 in medium and 228 in high. 115 of the 620 players were injured.

# ----- 1.2 The three-way table -----

three_way_table <- xtabs(~ position + load_band + injured, data = loglin_data)
ftable(three_way_table)
sum(three_way_table)
sum(three_way_table == 0)
# The table has 24 cells covering all 620 players, and none is empty.

# One row per cell with the count in Freq, which is the form a log-linear model needs.
table_data <- as.data.frame(three_way_table)
write.csv(table_data, "outputs/week09/final/summer_three_way_table.csv", row.names = FALSE)

# ----- 1.3 Independence, all two-way associations and saturated models -----

model_independence <- glm(Freq ~ position + load_band + injured, data = table_data, family = poisson)
model_two_way <- glm(Freq ~ (position + load_band + injured)^2, data = table_data, family = poisson)
model_saturated <- glm(Freq ~ position * load_band * injured, data = table_data, family = poisson)

model_summary <- data.frame(
  Model = c("Independence", "All two-way associations", "Saturated"),
  Residual_Deviance = c(deviance(model_independence), deviance(model_two_way), deviance(model_saturated)),
  Residual_Df = c(df.residual(model_independence), df.residual(model_two_way), df.residual(model_saturated))
)
model_summary$P_Value <- pchisq(model_summary$Residual_Deviance, model_summary$Residual_Df, lower.tail = FALSE)
model_summary
write.csv(model_summary, "outputs/week09/final/summer_loglinear_models.csv", row.names = FALSE)
# Mutual independence doesn't fit (deviance 33.8 on 17 df, p = 0.00899), so at least one pair of variables is associated.
# All two-way associations fits well (deviance 4.97 on 6 df, p = 0.548).

# ----- 1.4 The three-way interaction and small fitted counts -----

anova(model_two_way, model_saturated, test = "Chisq")
sum(fitted(model_two_way) < 5)
min(fitted(model_two_way))

observed_fitted <- data.frame(table_data, Fitted_Two_Way = round(fitted(model_two_way), 2))
observed_fitted
write.csv(observed_fitted, "outputs/week09/final/summer_observed_fitted.csv", row.names = FALSE)
# The three-way interaction isn't needed (p = 0.548), so the link between any two variables is the same at every level of the third.
# Three fitted counts are below 5 (the smallest is 2.09), so these p-values are approximate.


# ---- Reece: 2. log-linear model selection ----

# ----- 2.1 Which associations can be removed? -----

# Starts from the all two-way model in section 1 and removes each two-way association in turn.
drop1(model_two_way, test = "Chisq")
# Training load x injury can't be removed (p = 0.00187). Position x injury can (p = 0.410).
# Position x training load is borderline (p = 0.0913).

# ----- 2.2 The reduced model -----

# Removes position x injury and keeps the other two associations.
# Position x training load stays because injury is the response, so the model keeps the full position x load table.
reduced_model <- glm(Freq ~ position * load_band + load_band * injured, data = table_data, family = poisson)
deviance(reduced_model)
df.residual(reduced_model)
pchisq(deviance(reduced_model), df.residual(reduced_model), lower.tail = FALSE)
sum(fitted(reduced_model) < 5)
min(fitted(reduced_model))
# The reduced model fits well: deviance 7.85 on 9 df (p = 0.549). Three fitted counts are below 5 (the smallest is 1.41).

# ----- 2.3 Comparing the models -----

anova(reduced_model, model_two_way, test = "Chisq")
AIC(reduced_model, model_two_way)

loglin_models <- list(reduced = reduced_model, all_two_way = model_two_way)
model_comparison <- data.frame(
  deviance = sapply(loglin_models, deviance),
  df = sapply(loglin_models, df.residual),
  p_value = sapply(loglin_models, function(m) pchisq(deviance(m), df.residual(m), lower.tail = FALSE)),
  AIC = sapply(loglin_models, AIC)
)
model_comparison
write.csv(model_comparison, "outputs/week09/final/reece_loglinear_selection.csv")
# Removing position x injury doesn't worsen the fit (p = 0.410), and the AIC falls from 153 to 150.
# So injury is associated with training load but not with position once training load is allowed for, which agrees with week 8.



# ---- Sabrina: 3. link between log-linear and logistic models ----

# ----- 3.1 Training load and injury: one predictor -----

# The week 8 training load x injured table as counts.
profile_data <- player_data[, c("age", "training_load", "prev_injuries", "injured")]
training_counts <- as.data.frame(table(training_load = profile_data$training_load, injured = profile_data$injured))
names(training_counts)[3] <- "count"
training_counts$training_load <- as.numeric(as.character(training_counts$training_load))
training_counts$injured <- as.numeric(as.character(training_counts$injured))

# Independence, then a linear training load x injured association.
loglinear_independence <- glm(count ~ factor(training_load) + injured, family = poisson, data = training_counts)
loglinear_training <- glm(count ~ factor(training_load) + injured + injured:training_load, family = poisson, data = training_counts)
training_lrt <- anova(loglinear_independence, loglinear_training, test = "Chisq")
training_lrt

# The matching logistic regression gives the same training load coefficient.
logistic_training <- glm(injured ~ training_load, family = binomial, data = profile_data)
training_comparison <- data.frame(
  model = c("Logistic regression", "Poisson log-linear model"),
  coefficient = c(coef(logistic_training)["training_load"], coef(loglinear_training)["injured:training_load"])
)
training_comparison$odds_ratio <- exp(training_comparison$coefficient)
training_comparison
# Training load is associated with injury (likelihood ratio p = 0.000717).
# Both models give a coefficient of 0.351, an odds ratio of 1.42 per training load level.

# ----- 3.2 The week 4 model as a log-linear model -----

week04_logistic <- glm(injured ~ age + training_load + prev_injuries, family = binomial, data = profile_data)

# Players with the same age, training load and previous injuries form one covariate profile.
profile_counts <- profile_data |>
  group_by(age, training_load, prev_injuries) |>
  summarise(injured_count = sum(injured), not_injured_count = sum(injured == 0), .groups = "drop") |>
  mutate(profile = factor(row_number()))
nrow(profile_counts)

# Two rows per profile, one for injured and one for not injured.
profile_long <- profile_counts |>
  pivot_longer(cols = c(not_injured_count, injured_count), names_to = "injury_status", values_to = "count") |>
  mutate(injured = ifelse(injury_status == "injured_count", 1, 0))

# Each profile has its own baseline, so the injured terms give the log odds of injury.
week09_loglinear <- glm(
  count ~ profile + injured + injured:age + injured:training_load + injured:prev_injuries,
  family = poisson, data = profile_long, control = glm.control(maxit = 100)
)
week09_loglinear$converged
# The 620 players form 224 covariate profiles, and the model converges.

# ----- 3.3 Comparing coefficients and fitted probabilities -----

logistic_terms <- c("(Intercept)", "age", "training_load", "prev_injuries")
loglinear_terms <- c("injured", "injured:age", "injured:training_load", "injured:prev_injuries")
coefficient_comparison <- data.frame(
  term = logistic_terms,
  logistic_coefficient = unname(coef(week04_logistic)[logistic_terms]),
  loglinear_coefficient = unname(coef(week09_loglinear)[loglinear_terms]),
  logistic_standard_error = unname(sqrt(diag(vcov(week04_logistic)))[logistic_terms]),
  loglinear_standard_error = unname(sqrt(diag(vcov(week09_loglinear)))[loglinear_terms])
)
coefficient_comparison$logistic_odds_ratio <- exp(coefficient_comparison$logistic_coefficient)
coefficient_comparison$loglinear_odds_ratio <- exp(coefficient_comparison$loglinear_coefficient)
coefficient_comparison$absolute_difference <- abs(coefficient_comparison$logistic_coefficient - coefficient_comparison$loglinear_coefficient)
coefficient_comparison
max(coefficient_comparison$absolute_difference)
write.csv(coefficient_comparison, "outputs/week09/final/sabrina_coefficient_comparison.csv", row.names = FALSE)

profile_long$fitted_count <- fitted(week09_loglinear)
probability_comparison <- profile_long |>
  group_by(profile, age, training_load, prev_injuries) |>
  summarise(observed_total = sum(count), loglinear_probability = sum(fitted_count[injured == 1]) / sum(fitted_count), .groups = "drop")
probability_comparison$logistic_probability <- predict(week04_logistic, newdata = probability_comparison, type = "response")
max(abs(probability_comparison$logistic_probability - probability_comparison$loglinear_probability))
# The coefficients and standard errors match the week 4 model, and the largest differences (8.88 x 10^-16 for coefficients,
# 6.11 x 10^-16 for fitted probabilities) are rounding error. So the two models are the same model written two ways.

probability_plot <- ggplot(probability_comparison, aes(x = logistic_probability, y = loglinear_probability)) +
  geom_abline(intercept = 0, slope = 1, linetype = "dashed", colour = "grey40") +
  geom_point(aes(size = observed_total), colour = "steelblue", alpha = 0.65) +
  scale_x_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
  scale_y_continuous(labels = scales::label_percent(), limits = c(0, 1)) +
  coord_equal() +
  labs(
    title = "Logistic and log-linear model comparison",
    subtitle = "Fitted injury probabilities by covariate profile",
    x = "Logistic regression probability", y = "Log-linear model probability",
    size = "Players per profile", caption = "Dashed line represents identical fitted probabilities"
  ) +
  theme_minimal(base_size = 12) +
  theme(legend.position = "bottom")
ggsave("outputs/week09/final/sabrina_model_equivalence.png", plot = probability_plot, width = 8, height = 7, dpi = 300)

# ----- 3.4 Unadjusted and adjusted training load effects -----

training_effect_comparison <- data.frame(
  model = c("Unadjusted logistic", "Unadjusted log-linear", "Adjusted logistic (week 4)", "Adjusted log-linear"),
  coefficient = c(
    coef(logistic_training)["training_load"], coef(loglinear_training)["injured:training_load"],
    coef(week04_logistic)["training_load"], coef(week09_loglinear)["injured:training_load"]
  )
)
training_effect_comparison$odds_ratio <- exp(training_effect_comparison$coefficient)
training_effect_comparison
write.csv(training_effect_comparison, "outputs/week09/final/sabrina_training_effect_comparison.csv", row.names = FALSE)
# The odds ratio per training load level falls from 1.42 unadjusted to 1.38 after allowing for age and previous injuries,
# so most of the training load association remains after adjustment.


# ---- Saema: 4. conditional odds ratios for position at each training load level ----

# ----- 4.1 Injury rates by position within each training load level -----

# Goalkeepers are the reference position, as set in setup.R.
conditional_data <- player_data

conditional_summary <- conditional_data |>
  group_by(training_load, position) |>
  summarise(n = n(), injured_n = sum(injured), injury_rate = mean(injured), .groups = "drop")
conditional_summary
write.csv(as.data.frame(conditional_summary), "outputs/week09/final/saema_conditional_injury_summary.csv", row.names = FALSE)
# Some groups are small: at training load 1 there are only 2 to 7 players per position.

conditional_plot <- ggplot(conditional_summary, aes(x = position, y = injury_rate, colour = factor(training_load), group = training_load)) +
  geom_point(size = 2) +
  geom_line() +
  labs(title = "Injury rate by position within training-load levels", x = "Position", y = "Observed injury proportion", colour = "Training load")
ggsave("outputs/week09/final/saema_injury_rate_by_position_training_load.png", plot = conditional_plot, width = 7, height = 5, dpi = 300)


# ----- 4.2 A logistic model within each training load level -----

# Profile 95% CIs, as in the earlier weeks. At load 1 none of the 7 midfielders was injured, so that model
# can't be fitted properly: R warns that fitted probabilities are 0 or 1, and the midfielder estimate has no usable interval.
conditional_odds_ratios <- bind_rows(lapply(sort(unique(conditional_data$training_load)), function(lev) {
  mod <- glm(injured ~ position, family = binomial, data = filter(conditional_data, training_load == lev))
  or <- exp(cbind(coef(mod), suppressMessages(confint(mod))))
  data.frame(training_load = lev, term = rownames(or), OR = or[, 1], CI_lower_2.5 = or[, 2], CI_upper_97.5 = or[, 3], row.names = NULL)
}))
conditional_odds_ratios
write.csv(conditional_odds_ratios, "outputs/week09/final/saema_conditional_odds_ratios.csv", row.names = FALSE)
# Every 95% CI includes 1, so at no training load level does any position differ clearly from goalkeepers.
# At load 1 there are only 2 goalkeepers, so the load 1 intervals are very wide.
# The load 1 midfielder estimate is effectively 0 with no usable interval, so it shouldn't be interpreted.
# This agrees with section 2: position isn't associated with injury once training load is allowed for.



# ---- Sufia: 5. match data: home/away x opponent strength band x result ----

# ----- 5.1 The three-way table -----

match_data$result <- factor(
  ifelse(match_data$goals_scored > match_data$goals_conceded, "Win",
         ifelse(match_data$goals_scored == match_data$goals_conceded, "Draw", "Loss")),
  levels = c("Loss", "Draw", "Win")
)
# Ashford are rank 9, so the bands are Top (1-8), Middle (10-16) and Bottom (17-24).
match_data$strength <- cut(match_data$opponent_rank, breaks = c(0, 8, 16, 24), labels = c("Top", "Middle", "Bottom"))
table(match_data$opponent_rank, match_data$strength)

match_three_way <- table(match_data$home_away, match_data$strength, match_data$result, dnn = c("home_away", "strength", "result"))
ftable(match_three_way)
write.csv(as.data.frame(match_three_way), "outputs/week09/final/sufia_match_three_way_table.csv", row.names = FALSE)

# ----- 5.2 Two-way margins -----

margin.table(match_three_way, c(1, 3))
margin.table(match_three_way, c(2, 3))
margin.table(match_three_way, c(1, 2))
round(prop.table(margin.table(match_three_way, c(1, 3)), 1), 3)
round(prop.table(margin.table(match_three_way, c(2, 3)), 1), 3)
chisq.test(margin.table(match_three_way, c(1, 3)))
chisq.test(margin.table(match_three_way, c(2, 3)))
# Ashford win 65.2% of home matches against 30.4% away (p = 0.0339).
# They win 37.5% against top-band opponents, 42.9% against middle and 62.5% against bottom, but this isn't clear on its own
# (p = 0.128). R warns that this table has small expected counts, so that p-value is approximate.

# ----- 5.3 Log-linear models -----

# Home/away x strength is fixed by the fixtures, so it stays in every model.
match_counts <- as.data.frame(match_three_way)
m_indep <- glm(Freq ~ home_away + strength + result, family = poisson, data = match_counts)
m_hs <- glm(Freq ~ home_away * strength + result, family = poisson, data = match_counts)
m_hs_hr <- glm(Freq ~ home_away * strength + home_away * result, family = poisson, data = match_counts)
m_hs_sr <- glm(Freq ~ home_away * strength + strength * result, family = poisson, data = match_counts)
m_all2 <- glm(Freq ~ (home_away + strength + result)^2, family = poisson, data = match_counts)
m_sat <- glm(Freq ~ home_away * strength * result, family = poisson, data = match_counts)

match_models <- list(m_indep, m_hs, m_hs_hr, m_hs_sr, m_all2, m_sat)
match_fits <- data.frame(
  model = c("H + S + R", "HS + R", "HS + HR", "HS + SR", "HS + HR + SR", "HSR (saturated)"),
  deviance = sapply(match_models, deviance),
  df = sapply(match_models, df.residual)
)
match_fits$p_value <- pchisq(match_fits$deviance, match_fits$df, lower.tail = FALSE)
match_fits
write.csv(match_fits, "outputs/week09/final/sufia_loglinear_models.csv", row.names = FALSE)

anova(m_hs, m_hs_hr, test = "Chisq")
anova(m_hs_hr, m_all2, test = "Chisq")
anova(m_all2, m_sat, test = "Chisq")
min(fitted(m_hs_hr))
# Adding home/away x result improves the fit (p = 0.0295), and HS + HR fits well (deviance 9.45 on 8 df, p = 0.306).
# Adding strength x result doesn't clearly improve it (p = 0.0926), and the three-way interaction isn't needed (p = 0.831).
# With 46 matches many cells hold 0 to 2 matches (the smallest fitted count is 0.913), so these tests have low power.

# ----- 5.4 Plot -----

result_cols <- c("firebrick", "grey70", "forestgreen")
png("outputs/week09/final/sufia_results_by_venue_strength.png", width = 1100, height = 550, res = 120)
par(mfrow = c(1, 2))
barplot(t(prop.table(margin.table(match_three_way, c(1, 3)), 1)), beside = TRUE, col = result_cols,
        legend.text = TRUE, args.legend = list(x = "topleft", bty = "n", cex = 0.8),
        main = "Result by home/away", ylab = "Proportion of matches", ylim = c(0, 0.8))
barplot(t(prop.table(margin.table(match_three_way, c(2, 3)), 1)), beside = TRUE, col = result_cols,
        legend.text = TRUE, args.legend = list(x = "top", bty = "n", cex = 0.8),
        main = "Result by opponent strength", ylab = "Proportion of matches", ylim = c(0, 0.8))
dev.off()


# ---- Overall conclusion ----

# For players, injury is associated with training load but not with position once training load is allowed for.
# The selected log-linear model keeps training load x injury (p = 0.00187) and drops position x injury (p = 0.410),
# and within each training load level no position differs clearly from goalkeepers.
# The week 4 logistic model is the same model as a log-linear model with one baseline per covariate profile,
# and its training load odds ratio of 1.38 is close to the unadjusted 1.42.
# For matches, the result depends on home or away (p = 0.0295 in the log-linear model). Opponent strength doesn't add clearly (p = 0.0926).
# Small cells in both tables mean the p-values are approximate. Association isn't causation.
