# Strategy membership power analysis

`multinomial regression power analysis(1).R` explores whether depression scores can predict membership in four foraging strategy clusters. It uses Study 1 depression scores from `forage_data.csv` and cluster assignments from `cluster_idx.csv` to simulate a sample near the planned size of 300. It generates strategy memberships from assumed effects, fits a Bayesian multinomial regression in JAGS and estimates the association with depression for each strategy relative to a reference strategy.

`model.txt` contains the JAGS model and `summary.csv` contains saved posterior estimates and credible intervals. The [parent folder](../) contains simulations with additional participant predictors and plots across sample sizes.
