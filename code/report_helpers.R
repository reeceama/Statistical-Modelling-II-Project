# Report helpers: run after source("code/setup.R") in the group report and in every file in reports/sections/,
# so every number in the text is formatted the same way.

library(lme4)
library(MASS)

# Formatting helpers for estimates, CIs and p-values in the text, to 3 significant figures.
# Don't use them for counts or exact values (620 players, 46 matches, the 3960 minute cap) or AIC.
f <- function(x, s = 3) {
  out <- formatC(signif(x, s), digits = s, format = "fg", flag = "#", big.mark = ",")
  sub("\\.$", "", trimws(out))
}
ci <- function(v, s = 3) paste0(f(v[1], s), " (", f(v[2], s), " to ", f(v[3], s), ")")
ci_text <- function(v, s = 3) paste0(f(v[1], s), ", 95% CI ", f(v[2], s), " to ", f(v[3], s))
p_text <- function(p) if (p < 0.001) "p < 0.001" else paste("p =", f(p))
