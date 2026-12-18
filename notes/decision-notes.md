# Decision notes

Record each analytical decision: what we decided, when, why, and what alternatives we considered.

## Week 02 — Exploration and normal linear regression

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Sufia, 15 Oct | Treat `training_load` as ordered categorical and `injured` as a binary factor (No/Yes); `team`, `position` and `home_away` as factors. | `training_load` is a 1–5 rating, not a true measurement; `injured` is a yes/no outcome. | Treat `training_load` as numeric — to revisit when modelling. |
| Reece, 7 Nov | I kept training load and position in the final model, with GK as the reference position to remain consistent with other files. | I started with all five player variables and used backward elimination, dropping the term with the highest p-value each round. Age (p = 0.815), BMI (p = 0.749) and previous injuries (p = 0.535) were removed. Adding all three back barely changes the fit (F(3, 612) = 0.18, p = 0.91), and the final model has a lower AIC (9707.8 vs 9713.2), so the simpler model is preferred. | The full model with all five variables. |
| Sufia | I changed training load from an ordered factor to a number in my week 2 models, and reran and re-uploaded my outputs. | This matches the group's final model, where treating it as categories didn't improve the fit (F(3, 612) = 0.40, p = 0.75), and one coefficient is easier to interpret than four. | Keeping it as an ordered factor, as in my 15 Oct entry. |
| Reece, 7 Nov | I kept training load as a number rather than as categories in the model for minutes played. | As a number, it only needs one coefficient instead of four, which makes it easier to interpret. I checked this by fitting it as categories, and it didn't improve the fit (F(3, 612) = 0.40, p = 0.75), so each level of training load adds roughly the same number of minutes. | Treating it as categories. |
| Reece, 8 Dec | I kept 17 outputs in the final file and left 16 of the rough work outputs out. | Each kept output is likely to be used in the report or backs a statement in the file. The ones left out repeat another output, such as duplicate diagnostics and coefficient tables, or don't support any finding. They stay in outputs/week02 as rough work. | Keeping every output from everyone's rough work. |
| Summer, 6 Nov | Explored previous injuries and minutes played using summary statistics, graphs and linear regression. Kept this as exploratory work rather than replacing the group's selected minutes-played model. | The analysis helped investigate whether injury history could explain differences in playing time. The group's final model instead retained training load and playing position. | Including previous injuries, age and BMI as additional predictors in multiple linear regression. |

## Week 03 — Introduction to GLMs

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 8 Nov | I modelled minutes played with a normal (gaussian) GLM and identity link, which is the same as the week 2 linear model. | Minutes played is continuous and roughly symmetric, with the mean (2540) and median (2544) almost equal. The GLM gives exactly the same estimates as the linear model, so the week 2 results still hold. | A Gamma GLM, but minutes played isn't right-skewed, and Poisson, but it isn't a count of events. |
| Summer, 7 Nov | Classified variables in the player and match datasets and identified suitable response variables for GLMs. Proposed Gaussian models for minutes played, binomial models for injury status and Poisson models for goals scored and conceded. | Minutes played is quantitative, injury status is binary, and goals are non-negative integer counts. These characteristics guide the initial choice of model family. | Alternative distributions or link functions where model diagnostics indicate that the initial assumptions are unsuitable. |

## Week 04 — Binomial regression

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 12 Nov | I moved setting GK as the reference position into `setup.R`, so every model that uses `player_data` compares positions with goalkeepers. | R's default reference is the first level alphabetically, which is DEF. Goalkeepers are the clearest comparison, and setting it once in `setup.R` means everyone's models use the same reference without each person having to remember it. Changing the reference only relabels the position coefficients, so fit, AIC and test results stay the same. | Keeping DEF as the default, or setting the reference separately in each file. |
| Reece, 13 Nov | I kept training load as a number, so each step up in training load has the same effect on the odds of injury. | The proportion injured at each level isn't perfectly steady (15%, 11%, 16%, 26%, 26%), so I checked it by fitting training load as categories. This didn't improve the fit (LRT p = 0.24) and had a higher AIC (549.1 vs 547.3), so the simpler numeric version is preferred. It also gives one odds ratio instead of four, which is easier to interpret. | Treating training load as categories. |
| Reece, 8 Dec | I kept 6 outputs in the final file and left the other 4 rough work outputs out. | Each kept output is likely to be used in the report or backs a statement in the file. The ones left out repeat what the code prints or another output. They stay in outputs/week04 as rough work. | Keeping every output from everyone's rough work. |
| Summer, 10 Nov | Provisionally preferred a simpler logistic regression model retaining age, training load and previous injuries, while excluding BMI and playing position. | The reduced model had a lower AIC (547.27 versus 552.23). A likelihood-ratio test found no significant improvement from including BMI and position together (p = 0.5505). All three retained predictors were statistically significant. | Retaining all five predictors or considering other reduced models. The final specification requires group agreement. |

## Week 05 — Residuals and diagnostics

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 15 Nov | I kept every unusual match and player in the data. | None were data errors, as they're real results and players within the dataset. No player was seriously influential in either model, as the largest Cook's distances were only 0.028 and 0.025, far below 1. | Removing the 8-0 match, which halves the variance of goals scored. |
| Summer, 16 Nov | Used Cook's distance and leverage to flag potentially influential observations in the logistic and linear regression models. Decided to investigate flagged observations rather than automatically remove them. | Some observations exceeded the screening thresholds, and the five observations with the largest Cook's distances differed between the two models. High influence or leverage alone does not justify deleting an observation. | Automatically excluding flagged observations, examining them individually, or performing sensitivity analyses with and without influential observations. | 

## Week 06 — Poisson regression

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 28 Nov | I kept the Poisson model for goals conceded. | Goals conceded are underdispersed (0.57), so the Poisson results are slightly cautious. A quasi-Poisson check gave the same estimates and made home/away clearly significant. | Using quasi-Poisson as the main model. |
| Summer, 19 Nov | Provisionally considered a standard Poisson model appropriate for analysing goals scored, after comparing it with a quasi-Poisson model. | The Pearson dispersion ratio was approximately 0.9904, while residual deviance divided by residual degrees of freedom was 1.1578. These results provided little evidence of substantial overdispersion, and the quasi-Poisson model produced similar coefficient estimates and standard errors. | Using quasi-Poisson regression or investigating a negative binomial model if substantial overdispersion is found in the final model. |

## Week 08 — Contingency tables I

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 3 Dec | I kept position out of the injury model. | No evidence injury depends on position (p = 0.22), and adding it to the week 4 model doesn't help (p = 0.43). | Including position, as goalkeepers have the highest injury rate (27%). |
| Sufia | I reported a simulated p-value alongside the chi-squared test for team × injured. | With 24 teams many expected counts are small, so the chi-squared approximation may be unreliable. The simulated p-value (0.31) matched the chi-squared one (0.31), so the conclusion that injury rates don't differ by team holds. | The chi-squared test alone, or merging small teams. |
| Summer, 19 Nov | Investigated the association between previous injuries and current injury status using contingency tables, Pearson's chi-squared test and a trend test. Added a Monte Carlo simulation to check the chi-squared approximation. | The chi-squared test showed strong evidence of association (χ² = 35.258, p < 0.001), while the trend test supported an increasing injury rate with previous injury count (p < 0.001). One expected cell count was below five, so a simulated p-value was used as an additional check and supported the same conclusion. | Relying only on the asymptotic chi-squared test, combining sparse categories or using alternative exact or simulation-based methods. | 

## Week 09 — Contingency tables II

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 7 Dec | I kept the borderline position and training load association (p = 0.09) in the log-linear model. | Injury is the response, so the model keeps the full position by training load table. | Dropping it to get a simpler model. |
| Sufia | I grouped opponents into three strength bands: Top (ranks 1 to 8), Middle (10 to 16) and Bottom (17 to 24). | Ashford are 9th, so rank 9 never appears. Three bands give similar numbers of matches (16, 14 and 16), so the three way table isn't too sparse. | Using opponent rank as a number, or two bands. |
| Sufia | I selected the log linear model with home/away × strength and home/away × result. | Adding home/away × result improved the fit (p = 0.0295), but strength × result didn't (p = 0.0926), and the model fits well (deviance 9.45 on 8 df, p = 0.306). | Keeping strength × result, or the saturated model. |
| Summer, 2 Dec | Provisionally preferred the log-linear model containing all two-way associations between playing position, training-load band and injury status, without the three-way interaction. | The independence model showed evidence of poor fit (p = 0.009), whereas the two-way association model showed no significant lack of fit (p = 0.548). Adding the three-way interaction did not significantly improve fit. Three fitted counts were below five, requiring caution when interpreting the approximate tests. | Using the independence model, retaining the saturated three-way interaction model, or reconsidering the training-load categories. |

## Week 10 — Specialised models

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 9 Dec | I added an age × training load interaction to the week 4 injury model. | It lowers the AIC from 547.3 to 535.3 (p = 0.0002). Training load only raises injury risk for older players. Other links and terms didn't help. | Keeping the week 4 model. |
| Sufia | I kept the Poisson model for goals scored rather than a negative binomial. | There was no overdispersion: theta was about 34, the likelihood ratio test gave p ≈ 0.40, and the Poisson AIC was lower (133.4 vs 135.4). | The negative binomial model. |
| Summer, 3 Dec | Provisionally preferred the baseline logistic regression model without minutes played as an additional explanatory variable. | Including minutes played did not significantly improve fit (likelihood-ratio test p = 0.5853). The baseline AIC was 547.27 compared with 548.97 for the extended model. The estimated odds ratio per additional 1,000 minutes was 1.091 (95% CI: 0.799–1.489), providing insufficient evidence of an additional association. | Retaining minutes played as a covariate or exploring alternative exposure specifications where statistically appropriate. |

## Week 11 — Generalised linear mixed models

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 9 Dec | I didn't add a team effect to the minutes played or injury models. | No team's effect on minutes played is clearly different from 0, and team explains about 2% of the variation. For injury the team variance is 0. | Keeping a random team intercept. |
| Summer, 3 Dec | Investigated a random team intercept in the linear regression model for minutes played. Provisionally concluded that adding the random intercept provided little improvement according to AIC. | The estimated between-team variance was 6,373.21 and the ICC was approximately 1.76%, indicating relatively small team-level variation after accounting for training load and position. The mixed model AIC was 9707.97 compared with 9707.76 for ordinary linear regression. The model was not singular. | Retaining ordinary linear regression or exploring more complex random-effects structures if supported by the data. |

## Week 12 — Choosing analyses and planning the report

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
