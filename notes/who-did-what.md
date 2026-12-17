# Who did what

Running record of each member's contributions, updated weekly.

## Week 02 — Exploration and normal linear regression

| Member  | Contribution |
|---------|--------------|
| Reece   | Set up the GitHub repo and added the data files. (15 Oct) Designed the workspace structure. (18 Oct) Used backward elimination to find which variables affect minutes played, interpreted the final model with 95% CIs, made a table comparing the full and final models, and checked whether training load works better as a number or as categories. (7 Nov) Plotted minutes played by training load. (8 Nov) Merged everyone's code into the final file, and saved its 17 outputs in outputs/week02/final. (8 Dec) |
| Sabrina | Performed diagnostic analysis of the final linear regression model for minutes played using residuals vs fitted plots, a normal Q–Q plot, leverage and Cook's distance. Found that linearity and normality were broadly reasonable, with some evidence of unequal residual variance across playing positions. Identified 28 potentially influential players and produced five diagnostic plots and two summary tables to support further sensitivity analysis.
| Saema   | Exploratory analysis of player and match datasets using variable classification, summary statistics, tables, and graphs. Linear regression to investigate how age, training load, previous injuries, and playing position relate to minutes played. (15th Oct) | 
| Sufia   | Exploratory analysis of both datasets: variable classification, summary statistics, six plots, linear models for minutes played and goals scored (15 Oct)|
| Summer  | Explored injury rates across age groups, training load, previous injuries, playing position and team using summary statistics and bar charts. Also investigated the relationship between previous injuries and minutes played using linear regression, confidence intervals and diagnostic plots. Found no statistically significant linear association between previous injuries and minutes played (p = 0.975). (7 Nov)

## Week 03 — Introduction to GLMs
| Member  | Contribution |
|---------|--------------|
| Reece   | Refitted my week 2 model as a normal GLM and showed it gives the same results as the linear model, explained what the deviance and dispersion mean, and checked whether a normal distribution suits minutes played using a histogram. (8 Nov) |
| Sabrina | Justified the use of a binomial GLM and canonical logit link for the binary injury response. Investigated injury rates across training load, previous injuries, playing position and age, including 95% confidence intervals. Fitted an illustrative logistic regression model and found that higher training load was significantly associated with increased odds of injury.
| Saema   | Grouped players by team and compared injury rates and minutes played using summary statistics, bar charts and boxplots. Considered why player outcomes may be clustered within teams.
| Sufia   | I showed players are grouped within 24 teams, but the team effect is weak, so they can be treated as independent for now.
| Summer  | Completed the variable classification task for both player and match datasets. Identified possible response and explanatory variables and classified them as continuous, binary, count, nominal or ordinal. Explained the suitability of Gaussian, binomial and Poisson GLMs for different response types and created two CSV tables containing the variable classifications. (8 Nov)

## Week 04 — Binomial regression

| Member  | Contribution |
|---------|--------------|
| Reece   | Interpreted Summer's final injury model using odds ratios with 95% CIs, and also gave the effects of age per 5 years and training load from 1 to 5 to make them easier to picture. Also checked whether training load works better as a number or as categories in the injury model. (13 Nov) Merged everyone's code into the final file, and saved its 6 outputs in outputs/week04/final. (8 Dec) |
| Sabrina | Assessed the goodness of fit of the final logistic regression model using residual deviance, grouped observed and expected injury counts, calibration plots and the Hosmer–Lemeshow test. Identified potential calibration issues, particularly underprediction of injury risk among the highest-risk players.
| Saema   | Modelled injury probabilities across different training load levels and playing positions, producing plots to visualise the results.
| Sufia   |I fitted a logistic model for injury. Age, training load and previous injuries raise risk; BMI and position don't.
| Summer  | Carried out logistic regression model selection using likelihood ratio tests and AIC. Compared the full model containing age, training load, previous injuries, BMI and position with simpler alternatives. Found that the model retaining age, training load and previous injuries had the lowest AIC (547.27). The likelihood ratio test supported removing BMI and position (p = 0.5505), while all three retained predictors remained statistically significant. Identified this as the provisional preferred model, subject to agreement with the group's full model. (10 Nov)

## Week 05 — Residuals and diagnostics

| Member  | Contribution |
|---------|--------------|
| Reece   | Investigated the unusual observations. Looked at Ashford's 8-0 result and assessed how much it affected the mean and variance of goals scored. Following this, I found the most influential players in the minutes played model and injury model using Cook's distance. (15 Nov) |
| Sabrina | Conducted sensitivity analysis by refitting the linear and logistic regression models without influential observations. Compared coefficients, odds ratios, confidence intervals and statistical significance. Found that the linear model was relatively robust, while the logistic model was sensitive to changes in effect magnitude.
| Saema   | Checked the diagnostics of the final linear regression model for minutes played, assessing model assumptions and fit. 
| Sufia   | I checked the injury model's fit. It's reasonable, but slightly underestimates risk at the extremes. |
| Summer  | Investigated leverage and Cook's distance for the group's Week 2 linear regression model and a provisional Week 4 logistic regression model. Identified 28 observations exceeding the Cook's distance screening threshold in the linear model and 51 in the logistic model. Compared the five most influential observations in each model and found no overlap. Generated diagnostic plots and CSV tables. Logistic regression results will be reviewed once the group's final Week 4 model is agreed. (17 Nov) |

## Week 06 — Poisson regression

| Member  | Contribution |
|---------|--------------|
| Reece   | Fitted the same Poisson model for goals conceded and interpreted it using rate ratios with 95% CIs. Also checked the fit and dispersion, and as goals conceded were underdispersed, I compared the results with a quasi-Poisson model. (28 Nov) |
| Sabrina | Fitted a Poisson regression model with a log link to investigate the relationship between goals scored, match location and opponent rank. Interpreted expected count ratios, confidence intervals and statistical significance. Produced a coefficient summary table and fitted-value plot, finding evidence of a home advantage and higher expected goal counts against lower-ranked opponents.
| Saema   | Poisson regression to investigate how Ashford United’s goals scored relate to match location (home or away) and opponent league ranking. Exploratory analysis of goal counts, interpretation of model coefficients, and checks for overdispersion and model fit.(29th Oct)
| Sufia   | I interpreted the goals model using rate ratios with 95% CIs. Ashford score about twice as many goals at home (RR 2.00), and about 5.6% more for each place lower the opponent ranks. |
| Summer  |Investigated goodness of fit and overdispersion for a Poisson regression model of goals scored. Calculated the residual deviance (49.78), deviance-to-degrees-of-freedom ratio (1.16) and Pearson dispersion ratio (0.99). Fitted a quasi-Poisson model and compared coefficient estimates and standard errors, finding little evidence of substantial overdispersion. Saved diagnostic and model comparison tables. Analysis is provisional pending agreement on the group's Week 6 model. (19 Nov) |

## Week 08 — Contingency tables I

| Member  | Contribution |
|---------|--------------|
| Reece   | Tested whether injury depends on position with a chi-squared test (p = 0.22) and residuals, and confirmed position doesn't improve the week 4 injury model (p = 0.43). (3 Dec) |
| Sabrina | Investigated the association between training load and injury status using contingency tables, Pearson chi-squared and Cochran–Armitage trend tests. Checked expected frequencies and validated the chi-squared result using Monte Carlo simulation. Calculated Cramer's V, examined adjusted standardised residuals and produced an injury proportion plot with confidence intervals. Found a statistically significant positive trend, although the overall association was relatively weak.
| Saema   | Created win, draw and loss categories and investigated whether match outcomes were associated with home/away status. 
| Sufia   | I tested whether injury rates differ between teams using a chi squared test and a simulated p value. They don't (p = 0.31); only Grantwick FC stands out. |
| Summer  | Investigated the association between previous injuries and current injury status using contingency tables and injury proportions for 620 players. Performed a Pearson chi-squared test (χ² = 35.258, p < 0.001) and a trend test (χ² = 35.086, p < 0.001), finding strong evidence of an increasing injury rate with previous injury count. Checked expected frequencies and standardised residuals, and used a Monte Carlo simulation to confirm the association due to one small expected count. Saved the contingency table, expected counts, standardised residuals and test results as CSV files. (19 Nov)|

## Week 09 — Contingency tables II

| Member  | Contribution |
|---------|--------------|
| Reece   | Selected a log-linear model for position, training load band and injury using deviance tests, removing the position and injury association (p = 0.41). (7 Dec) |
| Sabrina | Investigated the relationship between Poisson log-linear modelling and the Week 4 logistic regression model. Constructed grouped injury counts using age, training load and previous injuries, and demonstrated numerical equivalence between the models through coefficient estimates, odds ratios and fitted probabilities. Compared marginal and adjusted training load associations and produced a fitted probability comparison plot.
| Saema   | Calculated and interpreted conditional odds ratios for the relationship between playing position and injury at different training load levels.
| Sufia   | I looked at match results by venue and opponent strength using a three way table and log linear models. Home/away matters most (65% wins at home vs 30% away); opponent strength adds little. |
| Summer  | Created a three-way contingency table of playing position, training-load band and injury status for 620 players. Fitted independence, two-way association and saturated log-linear models. Compared model fit using residual deviances and likelihood-ratio tests. The two-way model showed no significant lack of fit (p = 0.548), while the independence model showed evidence of poor fit (p = 0.009). Checked fitted counts and noted that three were below five. Saved the contingency table, model comparison and observed-versus-fitted counts as CSV files. Training-load bands remain subject to group agreement. (23 Nov)|

## Week 10 — Specialised models

| Member  | Contribution |
|---------|--------------|
| Reece   | Checked whether the week 4 injury model needs changing, and found it needs an age × training load interaction. (9 Dec) |
| Sabrina | Investigated a squared-response transformation of minutes played and compared it with the Week 2 linear regression model using residual diagnostics and 10-fold cross-validation. Found that the transformation worsened residual normality without meaningfully improving predictive accuracy, supporting retention of the original linear model.
| Saema   | investigated whether the count outcomes showed an excess number of zeros.
| Sufia   | I compared negative binomial and Poisson models for goals. There's no overdispersion, so Poisson is kept (lower AIC). |
| Summer  | Investigated whether playing time improves a logistic regression model of injury status. Compared a baseline model containing age, training load and previous injuries with a model additionally including minutes played. The extended model did not significantly improve fit (likelihood-ratio test p = 0.5853), and the baseline model had a lower AIC (547.27 versus 548.97). The estimated odds ratio per additional 1,000 minutes was 1.091 (95% CI: 0.799–1.489). Saved model comparison and odds-ratio results as CSV files. Analysis remains provisional pending confirmation of the group's agreed logistic model. (1 Dec) |

## Week 11 — Generalised linear mixed models

| Member  | Contribution |
|---------|--------------|
| Reece   | Plotted each team's predicted effect on minutes played with 95% intervals, and checked team effects for injury. (9 Dec) |
| Sabrina | Fitted a random slope model to investigate whether the association between training load and minutes played varies across teams. Compared it with the random intercept model using AIC, BIC, a likelihood ratio test and singularity checks. Visualised team-specific slopes and justified retaining the simpler random intercept model.
| Saema   | Fitted a logistic mixed-effects model with a random team intercept to investigate variation in player injury risk between teams. Compared it with an ordinary logistic regression model.
| Sufia   | I added a random team effect to the injury model and compared it with fixed team effects. The team variance was 0, so the conclusions don't change. |
| Summer  | Fitted a linear mixed-effects model for minutes played, including training load and playing position as fixed effects and team as a random intercept, using data from 620 players across 24 teams. Estimated a between-team variance of 6,373.21 and an intraclass correlation of 1.76%, indicating relatively small team-level variation. Compared the model with ordinary linear regression and found very similar AIC values (9707.97 versus 9707.76), suggesting little improvement from adding a random team intercept. Saved model comparison and variance/ICC tables as CSV files. (2 Dec)|

## Week 12 — Choosing analyses and planning the report

| Member  | Contribution |
|---------|--------------|
| Reece   | Attended the week 12 meeting (10 Dec), where we agreed the three questions, who does each part and the deadlines. |
| Sabrina | Attended the week 12 meeting (10 Dec), where we agreed the three questions, who does each part and the deadlines. |
| Saema   | Selected three analyses from the project and justified their inclusion in the final statistical modelling work. Attended the week 12 meeting (10 Dec), where we agreed the three questions, who does each part and the deadlines. |
| Sufia   | Attended the week 12 meeting (10 Dec), where we agreed the three questions, who does each part and the deadlines. |
| Summer  | Attended the week 12 meeting (10 Dec), where we agreed the three questions, who does each part and the deadlines. |
