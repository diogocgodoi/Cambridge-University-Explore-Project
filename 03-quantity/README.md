# Landmark visits and participant differences

This analysis asks what makes a participant more likely to visit a landmark. Each landmark in each trial contributes a binary outcome indicating whether it was visited. The model uses each participant's past rewarded and unrewarded visits to each kind of landmark to estimate the expected reward rate and uncertainty (entropy). It also considers whether the landmark matches the current reward rule, the trial's reward level, how far the landmark is from the starting point, how far it is from other landmarks and how much energy the participant starts with.

A hierarchical Bayesian logistic regression estimates how these factors influence visits for each participant and across the group. A capacity indicator accounts for trials where the participant starts with too little energy to reach the nearest landmark. Follow-up regressions examine whether the estimated participant effects vary with demographics and questionnaire scores.

## Analysis workflow

| Script | Role |
| --- | --- |
| `00. Task Descriptives.R` | Summarises task performance from the compiled data. |
| `01.Compile_Data.R` | Combines participant exports into tables for demographics, questionnaires, trial summaries, visits and reward values. |
| `02. Process Questionnaires + Demographics.R` | Scores questionnaires, derives PHQ and GAD measures from Beck inventory responses and joins scores to demographics. |
| `03.Prepare_Data.R` | Builds landmark-level predictors and writes the JAGS inputs and lookup tables. |
| `04.JAGS.R` | Fits the hierarchical landmark-visit model and saves posterior samples. |
| `05.Fix Jags.R` | Summarises posterior samples, restores participant IDs and predictor names, and combines participant estimates with questionnaire and demographic data. |
| `06. Regression.R` | Runs ordinary least-squares regressions relating participant-level estimates to demographics and questionnaire measures. It also contains commented Bayesian regression code. |

`Model for Foraging Analysis.R` and `Model for Regression.R` contain additional model scripts. The `Run *.sh` files launch compilation, preparation and JAGS jobs. `group_level_foraging_measures.csv` is a saved group-level posterior summary with means, standard deviations and credible intervals.
