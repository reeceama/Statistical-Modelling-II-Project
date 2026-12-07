# Week 09 — Contingency tables II
# Rough exploratory work: Reece
# Keep everything; move good work into week09_final.R.
# Save outputs to outputs/week09/ with your name in the file name.

source("code/setup.R")


# ----- 1. Building the three-way table -----

# Groups training load into three bands: Low (1-2), Medium (3) and High (4-5).
player_data$load_band <- cut(
  player_data$training_load,
  breaks = c(0, 2, 3, 5),
  labels = c("Low", "Medium", "High")
)

# The number of players in each combination of position, training load band and injury (24 cells).
three_way <- xtabs(~ position + load_band + injured, data = player_data)
three_way

# One row per cell with the count in Freq, which is the form a log-linear model needs.
table_data <- as.data.frame(three_way)
table_data


# ----- 2. All two-way associations -----

# A log-linear model where every pair of variables is linked, but the link between any two is the same at every level of the third.
# This is the starting point for removing terms.
two_way_model <- glm(
  Freq ~ (position + load_band + injured)^2,
  data = table_data,
  family = poisson
)

summary(two_way_model)

# The residual deviance is 4.97 on 6 df (p = 0.55), so the model fits well and the three-way interaction isn't needed.
deviance(two_way_model)
df.residual(two_way_model)
pchisq(deviance(two_way_model), df.residual(two_way_model), lower.tail = FALSE)


# ----- 3. Which associations can be removed? -----

# Tests what happens when each two-way association is removed from the model, one at a time.
# Position and injury can go (p = 0.41), but training load and injury can't (p = 0.002).
# Position and training load is borderline (p = 0.09).
drop1(two_way_model, test = "Chisq")


# ----- 4. The reduced model -----

# Removes the position and injury association and keeps the other two.
# Position and training load stay linked even though that link is borderline, because injury is the response here.
# The model has to keep the full table of position and training load, so it only says how injury depends on them.
reduced_model <- glm(
  Freq ~ position * load_band + load_band * injured,
  data = table_data,
  family = poisson
)

summary(reduced_model)

# The residual deviance is 7.85 on 9 df (p = 0.55), so the reduced model still fits well.
deviance(reduced_model)
df.residual(reduced_model)
pchisq(deviance(reduced_model), df.residual(reduced_model), lower.tail = FALSE)

# Three of the 24 fitted counts are below 5 (the smallest is 1.4), so the p-values are approximate.
sum(fitted(reduced_model) < 5)


# ----- 5. Comparing the models -----

# Removing the position and injury association doesn't make the fit worse (p = 0.41).
anova(reduced_model, two_way_model, test = "Chisq")

# The reduced model also has the lower AIC (150.0 vs 153.1).
AIC(reduced_model, two_way_model)

# Saves the deviance, df, p-value and AIC of both models in one table.
models <- list(reduced = reduced_model, all_two_way = two_way_model)
model_comparison <- data.frame(
  deviance = round(sapply(models, deviance), 2),
  df = sapply(models, df.residual),
  p_value = round(sapply(models, function(m) pchisq(deviance(m), df.residual(m), lower.tail = FALSE)), 3),
  AIC = round(sapply(models, AIC), 1)
)
model_comparison
write.csv(model_comparison, "outputs/week09/reece_loglinear_selection.csv")


# ----- 6. Conclusion -----

# The selected model keeps training load × injury and position × training load, and removes position × injury (p = 0.41).
# It fits well (p = 0.55), and it agrees with week 8 that injury doesn't depend on position once training load is accounted for.
