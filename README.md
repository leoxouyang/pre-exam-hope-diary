# Daily Hope, Academic Stress, Need Satisfaction, and Affect During the Week Before an Examination: A Seven-Day Diary Study of Within-Person Associations

This repository contains the public, non-sensitive reproducibility materials for
a seven-day study of adolescents' daily hope, academic stress, basic psychological
need satisfaction, and positive and negative affect before an examination.

## Scope and evidence boundary

The study used repeated daily observations nested within students. The primary
models therefore separate within-person daily deviations from between-person
differences and use multilevel models. Same-day indirect associations are
descriptive statistical associations; they do not establish temporal order or
causal mediation.

This public repository intentionally does **not** contain participant-level
study data. The sample consists of minors from one school, and public sharing
has not been confirmed by the applicable ethics approval, consent materials,
and institutional data policy. Removing direct identifiers does not make the
original repeated-measures data anonymous.

## What is included

- analysis code showing the public model specification;
- the locked empirical analysis code for inspection, without its restricted
  input or private outputs;
- [R2/R3 revision analysis code and run instructions](empirical-analysis/README_R2R3.md);
- a deterministic generator for fully synthetic example data;
- synthetic data generated without sampling or perturbing participant records;
- a data dictionary for the synthetic schema;
- the original aggregate tables and the frozen [revision results](results/published-aggregate/r2r3/),
  including the higher-iteration path summaries and the daily trajectory data;
- the manuscript figure code (`empirical-analysis/R/19_publication_figures.R`
  and `empirical-analysis/R/20_analytical_framework_figure.R`);
- the participant-cluster jackknife code and frozen Table S6b output;
- a standard-library Python check that compares manuscript and supplement Word
  tables with their frozen CSV sources when those documents are supplied
  locally (the documents themselves are not distributed here);
- a verification script and SHA-256 manifest;
- citation, licensing, privacy, and data-availability documentation.

The synthetic data are for software and workflow testing only. Results produced
from them are not study findings and will not reproduce the numerical estimates
reported in the manuscript. Study results are supplied only as frozen aggregate
outputs. The synthetic demonstration uses a stable random-intercept model; the
frozen aggregate tables report the fuller random-effects specifications used in
the restricted empirical pipeline.

## Run the public example

Requirements: R 4.4 or later, Python 3.11 or later, and the R packages `lme4`, `broom.mixed`,
`dplyr`, `readr`, `tidyr`, `purrr`, `tibble`, and `ggplot2`.

```bash
Rscript run_public_analysis.R
bash scripts/build_manifest.sh
Rscript verify_public_repository.R
```

The first command regenerates `data/synthetic/hope_diary_synthetic.csv` and
writes demonstration outputs to `output/runtime/`. The final two commands
rebuild and verify the repository manifest and rerun the privacy/integrity
checks. When the manuscript and supplement Word files are supplied locally,
`scripts/verify_submission_consistency.py` additionally compares every
manuscript and supplement table with its frozen aggregate CSV.

## Repository layout

```text
R/                              Synthetic-data generation and analysis
empirical-analysis/             Original and revision code; requires restricted inputs
data/synthetic/                 Artificial example data only
docs/                           Data dictionary and access documentation
results/published-aggregate/    Frozen non-participant-level results
scripts/                        Manifest and submission-consistency checks
run_public_analysis.R           Public demonstration entry point
verify_public_repository.R      Privacy and integrity checks
```

Frozen original and revision aggregate tables are provided in
`results/published-aggregate/`. The revision guide documents the additional
analyses and figure commands. Manuscript and supplement documents and exact
administered item wording are not distributed in this repository. The legacy
v7 package and its ZIP archive are not release artifacts and must not be
published.

## Data and code availability

Analysis code, aggregate results, documentation, and synthetic example data are
provided here. Participant-level diary data are not publicly available because
the sample comprises minors recruited from a single school and public sharing
has not yet been confirmed by the applicable ethics approval, consent
materials, and institutional data policy. Any controlled access would require
prior institutional authorization and an appropriate data-use agreement.

See [DATA_AVAILABILITY.md](DATA_AVAILABILITY.md) for the full statement and
[SECURITY_AND_PRIVACY.md](SECURITY_AND_PRIVACY.md) for the exclusion rules.

## Citation and archived release

Citation metadata, including the author list and affiliations, are provided
in `CITATION.cff`. The manuscript citation, ORCIDs, and the Zenodo DOI of the
archived release will be added once available.

## License

Code is intended for release under the MIT License. Documentation, synthetic
data, aggregate tables, and figures are intended for release under CC BY 4.0.
These terms do not grant access to or permission to redistribute the restricted
participant-level data. See `LICENSE.md`.
