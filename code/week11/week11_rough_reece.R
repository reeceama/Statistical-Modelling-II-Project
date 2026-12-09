# Week 11 — Generalised linear mixed models
# Rough exploratory work: Reece
# Keep everything; move good work into week11_final.R.
# Save outputs to outputs/week11/ with your name in the file name.

source("code/setup.R")
library(lme4)


# ----- 4. Team effects -----

# Checks whether some teams give their players more minutes, or have more injuries, than others once the usual predictors are allowed for.

# Minutes played with a random team intercept, using the same terms as the week 2 model.
minutes_mixed <- lmer(minutes_played ~ training_load + position + (1 | team), data = player_data, REML = FALSE)
# Teams vary by about 80 minutes (SD), while players within a team vary by about 597, so team explains only about 2% of the variation.
VarCorr(minutes_mixed)

# Each team's predicted effect (how many minutes above or below average its players get), with a 95% interval.
team_effects <- as.data.frame(ranef(minutes_mixed, condVar = TRUE))
team_effects <- data.frame(
  team = team_effects$grp,
  effect = team_effects$condval,
  lower_95 = team_effects$condval - 1.96 * team_effects$condsd,
  upper_95 = team_effects$condval + 1.96 * team_effects$condsd
)
team_effects <- team_effects[order(team_effects$effect), ]
# Effects range from 112 minutes below average (Stanwick City) to 88 above (Jarrow Athletic).
# Every interval includes 0, so no single team stands out from the rest.
team_effects
write.csv(team_effects, "outputs/week11/reece_minutes_team_effects.csv", row.names = FALSE)

png("outputs/week11/reece_minutes_team_effects.png", width = 800, height = 700, res = 120)
par(mar = c(5, 9, 4, 2))
plot(team_effects$effect, 1:nrow(team_effects), xlim = range(team_effects[, 3:4]), yaxt = "n", pch = 19,
     main = "Predicted team effects on minutes played", xlab = "Minutes above or below average", ylab = "")
segments(team_effects$lower_95, 1:nrow(team_effects), team_effects$upper_95, 1:nrow(team_effects))
abline(v = 0, lty = 2)
axis(2, at = 1:nrow(team_effects), labels = team_effects$team, las = 1, cex.axis = 0.7)
dev.off()

# The injury model with a random team intercept, using the week 10 model with the age × training load interaction.
injury_mixed <- glmer(injured ~ age * training_load + prev_injuries + (1 | team), data = player_data, family = binomial)
# The team variance is 0, so every team's predicted effect is exactly 0 and there's nothing to plot.
VarCorr(injury_mixed)
range(ranef(injury_mixed)$team)


# ----- Conclusion -----

# Team makes little or no difference. No team's effect on minutes played is clearly different from 0,
# and for injury there are no team differences at all, even with the age × training load interaction from week 10.
# So the models don't need a team effect, and the week 2 and week 10 models are enough.
