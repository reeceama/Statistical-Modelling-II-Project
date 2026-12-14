# Week 09 — Contingency tables II
# Shared final code. Add good work from your rough work file at the bottom under:
# # ---- Name (15 Oct): what it does ----
# Save outputs to outputs/week09/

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
