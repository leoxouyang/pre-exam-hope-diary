# Empirical analysis code reference

This directory preserves the code used for the locked empirical analysis.
See [the revision analysis guide](README_R2R3.md) for the R2/R3 models and checks. It is
included so that reviewers can inspect scoring, sample construction, centering,
multilevel model specifications, bootstrap procedures, diagnostics, tables, and
figures.

It is **not executable from the public repository** because the required input
is participant-level restricted data. No empirical participant-level data,
identity key, class mapping, duplicate-adjudication record, or private model
object is included.

`run_final.R` is the empirical entry point. It expects the environment variable
`HOPE_DIARY_FINAL_WORKBOOK` to refer to an institutionally authorized local
copy of the locked workbook. Do not upload that workbook to GitHub or Zenodo.

The executable empirical sequence is `R/10_lock_final_sample.R` through
`R/16_supplementary_analyses_and_tables.R`, including
`R/15b_cluster_jackknife_inference.R`. `R/18_journal_tables.R` is run
separately after the final outputs exist to generate manuscript-facing Tables
1-4, Supplementary Table S13, and their current notes.
`R/19_publication_figures.R` and `R/20_analytical_framework_figure.R` draw the
manuscript and supplementary figures. Script 20 (the analytical framework,
Figure 1) uses no data. Script 19 reads the frozen aggregate tables and, for
Figure 2 and Supplementary Figure S2, the restricted participant-level analysis
file, so it cannot be run from the public repository. During production both
scripts called an optional local panel-alignment QA helper that is not
distributed; in these public copies that QA step is skipped when the helper is
absent, which does not change the figures.
`R/final_helpers.R` contains shared functions. `config.R` and `R/helpers.R` are
retained only where referenced by the archived workflow.

The script contains generic logic for separating private outputs. Those paths
are safeguards in the code, not evidence that any private output is bundled.
The source pipeline that contained hard-coded pseudonymous adjudication cases is
deliberately excluded from this public repository.
