# R2/R3 revision analysis code

`run_r2r3.R` runs the revision analyses. It reads the
locked empirical inputs and writes revision results to a separate directory.
The original submission analyses are documented in [README.md](README.md).

| Step | Analysis |
|---|---|
| 22 | Joint multilevel path models for same-day statistical indirect associations |
| 23 | AR(1) residual and classroom-by-day fixed-effect sensitivity analyses |
| 24 | Two-level measurement models and need-item sensitivity analyses |
| 25 | Sample inclusion, completion patterns, multiple imputation, and delta-adjusted sensitivity analyses |
| 26 | Time trends with and without the joint weekend/home indicator |
| 27 | Simulations with no direct lagged paths and exploratory reverse prior-day models |
| 28 | Exploratory interaction and equivalence checks |
| 29 | Aggregate results summary |

The empirical pipeline requires institutional authorization and the locked
analysis outputs in an external working directory. The required files are
`output/final/data/final_analysis_long.rds` and the three
`output/private/final/model_data_*.rds` files for `primary_ge3`, `locked_all`,
and `sensitivity_complete7`, plus `output/private/final/final_identity_key.csv`.
Only the pseudonymous participant and class columns are used from the private
key. An authorized analyst should set `R2R3_WORK_ROOT` to the external working
directory and run the following from `empirical-analysis/`.

```sh
R2R3_WORK_ROOT=/path/to/authorized/workspace Rscript run_r2r3.R
R2R3_WORK_ROOT=/path/to/authorized/workspace R2R3_STEPS=23,24 Rscript run_r2r3.R
```

The revision uses the packages required by `R/final_helpers.R`, plus
`brms`, `posterior`, `nlme`, `lavaan`, `semTools`, `broom`, `mitml`,
`pan`, `sandwich`, and `lmtest`. The path models require a working
`rstan` or `cmdstanr` backend. `knitr` is optional for formatting the
aggregate summary.

The repository's synthetic example follows its own `run_public_analysis.R`
entry point. Keep restricted inputs, fitted model objects, and individual-level
outputs in the authorized workspace. See [the data availability statement](../DATA_AVAILABILITY.md)
and [the disclosure rules](../SECURITY_AND_PRIVACY.md).

## Daily trajectory figure

The revision figure plots daily means on a common percent-of-maximum-possible
scale (POMP). To regenerate the plot and its aggregate table, use Python with
`numpy`, `pandas`, and `matplotlib`, plus the authorized
`output/final/data/final_analysis_long.csv` file. Run this command from
`empirical-analysis/`.

```sh
R2R3_WORK_ROOT=/path/to/authorized/workspace python3 scripts/r2r3_figure2_pomp.py
```

The figure and its aggregate table are written under `output/r2r3/` in the
authorized workspace. The script filenames use the original figure numbering.
