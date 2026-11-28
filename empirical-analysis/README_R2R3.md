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
| 26 | Time trends using calendar weekdays only and adjusting for a Saturday/Sunday indicator |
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

## Frozen revision results

See [the revision aggregate tables](../results/published-aggregate/r2r3/).
`A1_indirect_32000.csv` contains the estimates used to report the primary
joint multilevel path models. The corresponding refit script takes an
authorized model fit produced in Step 22 with the rstan backend:

```sh
Rscript scripts/r2r3_refit_affect.R FIT_RDS OUTPUT_DIRECTORY pa_mean
Rscript scripts/r2r3_refit_affect.R FIT_RDS OUTPUT_DIRECTORY na_mean
```

The lower-iteration and alternative-model summaries are retained alongside
the higher-iteration results. All seven days were school days. Step 26 uses
the calendar weekend to define the sensitivity analyses.

## Daily trajectory figure

From the repository root, run the following with R packages `ggplot2`,
`patchwork`, `ragg`, and `svglite` installed:

```sh
Rscript empirical-analysis/scripts/r2r3_figure3_pomp.R --apa
```

The script reads the frozen aggregate POMP table and writes Figure 3 to
`output/runtime/figures_apa/`. Shading marks Saturday and Sunday, when
students also attended classes. The historical CSV name reflects the former
figure numbering. The Python script `r2r3_figure2_pomp.py` computes the same
aggregate quantities from the authorized input and draws the earlier layout.
