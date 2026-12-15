# Week 10 — Specialised models
# Shared final code. Add good work from your rough work file at the bottom under:
# # ---- Name (15 Oct): what it does ----
# Save outputs to outputs/week10/

source("code/setup.R")
library(dplyr)
library(tidyr)
library(ggplot2)

# Every output from this file is saved in outputs/week10/final, separate from the rough work outputs.
dir.create("outputs/week10/final", showWarnings = FALSE, recursive = TRUE)


# ---- Sufia: 1. negative binomial for goals, compared with Poisson ----

# ----- 1.1 Mean and variance -----

# Goals scored: mean 1.30, variance 1.99. Goals conceded: mean 0.826, variance 0.636.

c(mean = mean(match_data$goals_scored), variance = var(match_data$goals_scored))
c(mean = mean(match_data$goals_conceded), variance = var(match_data$goals_conceded))

# ----- 1.2 Poisson and negative binomial models for goals scored -----

pois_scored <- glm(goals_scored ~ home_away + opponent_rank, family = poisson, data = match_data)
summary(pois_scored)
# Week 6 found no overdispersion for goals scored: Pearson / df is 0.990 (deviance / df 1.16).
# The raw variance is above the mean, but home/away and opponent rank explain it.
sum(residuals(pois_scored, type = "pearson")^2) / df.residual(pois_scored)
deviance(pois_scored) / df.residual(pois_scored)

nb_scored <- MASS::glm.nb(goals_scored ~ home_away + opponent_rank, data = match_data)
summary(nb_scored)
# theta is 34.2 (SE 144). It's very large, so the negative binomial is almost a Poisson.
nb_scored$theta
nb_scored$SE.theta

# The AIC goes up by 2 (133.4 to 135.4), and the rate ratios (home 2.00, rank 1.06) and standard errors barely change.

compare <- data.frame(
  model = c("Poisson", "Negative binomial"),
  logLik = round(c(logLik(pois_scored), logLik(nb_scored)), 2),
  AIC = round(c(AIC(pois_scored), AIC(nb_scored)), 2),
  home_RR = round(exp(c(coef(pois_scored)[2], coef(nb_scored)[2])), 3),
  rank_RR = round(exp(c(coef(pois_scored)[3], coef(nb_scored)[3])), 3),
  home_SE = round(c(sqrt(diag(vcov(pois_scored)))[2], sqrt(diag(vcov(nb_scored)))[2]), 3),
  rank_SE = round(c(sqrt(diag(vcov(pois_scored)))[3], sqrt(diag(vcov(nb_scored)))[3]), 4)
)
compare
write.csv(compare, "outputs/week10/final/sufia_poisson_vs_negbin.csv", row.names = FALSE)

# ----- 1.3 Likelihood ratio test for overdispersion -----

# theta is tested on the edge of its range (Poisson is theta = infinity), so the p-value is halved.
# The statistic is 0.0622 (p = 0.401), so the negative binomial doesn't fit better.
lrt_stat <- as.numeric(2 * (logLik(nb_scored) - logLik(pois_scored)))
lrt_stat
0.5 * pchisq(lrt_stat, df = 1, lower.tail = FALSE)

# ----- 1.4 Observed and expected numbers of goals -----

# Both models match the observed counts about equally well (14 matches with no goals, against 15.0 and 15.2 expected).

max_goals <- 0:8
mu_p <- fitted(pois_scored)
mu_nb <- fitted(nb_scored)
obs_freq <- as.numeric(table(factor(match_data$goals_scored, levels = max_goals)))
pois_freq <- sapply(max_goals, function(k) sum(dpois(k, mu_p)))
nb_freq <- sapply(max_goals, function(k) sum(dnbinom(k, mu = mu_nb, size = nb_scored$theta)))
round(data.frame(goals = max_goals, observed = obs_freq, poisson = pois_freq, neg_bin = nb_freq), 2)

png("outputs/week10/final/sufia_goals_observed_vs_expected.png", width = 900, height = 600, res = 120)
barplot(rbind(obs_freq, pois_freq, nb_freq), beside = TRUE, names.arg = max_goals,
        col = c("grey30", "steelblue", "darkorange"),
        legend.text = c("Observed", "Poisson", "Negative binomial"),
        args.legend = list(x = "topright", bty = "n"),
        xlab = "Goals scored", ylab = "Number of matches",
        main = "Observed and expected goals per match")
dev.off()

# ----- 1.5 Goals conceded -----

# Goals conceded are underdispersed (Pearson / df 0.575), so the negative binomial, which allows for extra spread, doesn't apply.
pois_conceded <- glm(goals_conceded ~ home_away + opponent_rank, family = poisson, data = match_data)
sum(residuals(pois_conceded, type = "pearson")^2) / df.residual(pois_conceded)

# The Poisson model is kept for goals scored.
