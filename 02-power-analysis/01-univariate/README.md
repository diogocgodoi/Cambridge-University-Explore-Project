# Univariate power analysis

This simulation focuses on one outcome, the participant's sensitivity to reward uncertainty (entropy). `power analysis foraging study 2.R` uses Study 1 data in `forage_data.csv` to simulate anxiety and reflective rumination scores and an entropy coefficient at a range of sample sizes. It fits a Bayesian regression in JAGS and records posterior estimates and credible intervals for the predictor effects.

`summary_univariate.csv` is the simulation summary used by `Visualisation Power for Univariate Power Analysis.R` to show how estimates and intervals change as the sample grows. This folder also contains the JAGS model, a saved summary and a SLURM launcher with a recorded job log.
