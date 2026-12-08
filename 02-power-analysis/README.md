# Sample size and power analysis

The study protocol used Study 1 data to simulate plausible outcomes for Study 2 and identified **300 participants** as the recruitment target. The scripts generate synthetic samples using earlier estimates, refit Bayesian models in JAGS and examine how estimated effects and their credible intervals change with sample size. The saved summaries describe simulations used for planning.

- [Univariate power analysis](01-univariate/) simulates one outcome, the effect of reward uncertainty on landmark visits.
- [Multivariate power analysis](02-multivariate/) includes a simulation of membership in four foraging strategy clusters.
- The top-level `HPCC Power_Analysis.R` and `multivariate power analysis [Diogo].R` explore strategy membership using several predictors. The two `Visualisation Power` scripts plot saved results for the total and proportional sampling scenarios.
- `forage_data.csv`, `cluster_idx.csv` and `Predictors.csv` are analysis inputs. The summary files hold model outputs, `model.txt` is a JAGS model, and `Foraging_*.out` files are scheduler logs. `ARCHIVE - Power Analysis.R` preserves an earlier version.

The simulations use R and JAGS. The `.bash` launchers contain SLURM job settings, and some scripts specify machine-specific R libraries, JAGS paths and working directories.
