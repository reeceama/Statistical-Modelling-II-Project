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

## Week 04 — Binomial regression

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 12 Nov | I moved setting GK as the reference position into `setup.R`, so every model that uses `player_data` compares positions with goalkeepers. | R's default reference is the first level alphabetically, which is DEF. Goalkeepers are the clearest comparison, and setting it once in `setup.R` means everyone's models use the same reference without each person having to remember it. Changing the reference only relabels the position coefficients, so fit, AIC and test results stay the same. | Keeping DEF as the default, or setting the reference separately in each file. |
| Reece, 13 Nov | I kept training load as a number, so each step up in training load has the same effect on the odds of injury. | The proportion injured at each level isn't perfectly steady (15%, 11%, 16%, 26%, 26%), so I checked it by fitting training load as categories. This didn't improve the fit (LRT p = 0.24) and had a higher AIC (549.1 vs 547.3), so the simpler numeric version is preferred. It also gives one odds ratio instead of four, which is easier to interpret. | Treating training load as categories. |
| Reece, 8 Dec | I kept 6 outputs in the final file and left the other 4 rough work outputs out. | Each kept output is likely to be used in the report or backs a statement in the file. The ones left out repeat what the code prints or another output. They stay in outputs/week04 as rough work. | Keeping every output from everyone's rough work. |

## Week 05 — Residuals and diagnostics

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 15 Nov | I kept every unusual match and player in the data. | None were data errors, as they're real results and players within the dataset. No player was seriously influential in either model, as the largest Cook's distances were only 0.028 and 0.025, far below 1. | Removing the 8-0 match, which halves the variance of goals scored. |

## Week 06 — Poisson regression

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 28 Nov | I kept the Poisson model for goals conceded. | Goals conceded are underdispersed (0.57), so the Poisson results are slightly cautious. A quasi-Poisson check gave the same estimates and made home/away clearly significant. | Using quasi-Poisson as the main model. |

## Week 08 — Contingency tables I

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 3 Dec | I kept position out of the injury model. | No evidence injury depends on position (p = 0.22), and adding it to the week 4 model doesn't help (p = 0.43). | Including position, as goalkeepers have the highest injury rate (27%). |
| Sufia | I reported a simulated p-value alongside the chi-squared test for team × injured. | With 24 teams many expected counts are small, so the chi-squared approximation may be unreliable. The simulated p-value (0.31) matched the chi-squared one (0.31), so the conclusion that injury rates don't differ by team holds. | The chi-squared test alone, or merging small teams. |

## Week 09 — Contingency tables II

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 7 Dec | I kept the borderline position and training load association (p = 0.09) in the log-linear model. | Injury is the response, so the model keeps the full position by training load table. | Dropping it to get a simpler model. |
| Sufia | I grouped opponents into three strength bands: Top (ranks 1 to 8), Middle (10 to 16) and Bottom (17 to 24). | Ashford are 9th, so rank 9 never appears. Three bands give similar numbers of matches (16, 14 and 16), so the three way table isn't too sparse. | Using opponent rank as a number, or two bands. |
| Sufia | I selected the log linear model with home/away × strength and home/away × result. | Adding home/away × result improved the fit (p = 0.0295), but strength × result didn't (p = 0.0926), and the model fits well (deviance 9.45 on 8 df, p = 0.306). | Keeping strength × result, or the saturated model. |

## Week 10 — Specialised models

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 9 Dec | I added an age × training load interaction to the week 4 injury model. | It lowers the AIC from 547.3 to 535.3 (p = 0.0002). Training load only raises injury risk for older players. Other links and terms didn't help. | Keeping the week 4 model. |
| Sufia | I kept the Poisson model for goals scored rather than a negative binomial. | There was no overdispersion: theta was about 34, the likelihood ratio test gave p ≈ 0.40, and the Poisson AIC was lower (133.4 vs 135.4). | The negative binomial model. |

## Week 11 — Generalised linear mixed models

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
| Reece, 9 Dec | I didn't add a team effect to the minutes played or injury models. | No team's effect on minutes played is clearly different from 0, and team explains about 2% of the variation. For injury the team variance is 0. | Keeping a random team intercept. |

## Week 12 — Choosing analyses and planning the report

| Who and when | Decided | Why | Alternatives |
|--------------|---------|-----|--------------|
