# Security and privacy boundary

## Never include in this repository

- raw daily Excel workbooks or item-level exports;
- names, initials combined with student numbers, original study codes, class
  mappings, or re-identification keys;
- coding-correction or duplicate-adjudication files;
- participant-level empirical CSV, RDS, SAV, RData, or model-data files;
- participant-level influence diagnostics or exceptional-record narratives;
- anything from a private output directory;
- copyrighted questionnaire text without documented redistribution rights.

## Permitted public materials

- source code with private paths and identifiers removed;
- fully synthetic data generated independently of participant records;
- variable names, scoring rules, and a data dictionary that do not reproduce
  copyrighted item wording;
- aggregate statistical tables and non-identifying figures;
- manuscript supplements that have passed disclosure review.

No manuscript or supplement document is bundled in this release. All reported
numerical results are provided as aggregate CSV tables. Exact administered item
wording remains outside this repository unless redistribution rights are
documented.

## Pre-release checks

Rebuild the manifest, run `Rscript verify_public_repository.R` (which runs the
Python submission-consistency check when the manuscript files are supplied
locally), inspect the complete Git diff, and review
the Git history before every release. Confirm that no legacy v7 ZIP or package
directory has been added. A passing automated check does not replace author,
ethics, copyright, or institutional approval.

If participant-level material is ever accidentally committed, do not rely on a
normal revert. Stop publication and remove the material from Git history before
any push or release.
