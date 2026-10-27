# Pre-release checklist

- [ ] Confirm every author name, order, affiliation, and ORCID.
- [ ] Confirm the manuscript title and citation.
- [ ] Confirm copyright ownership and the dual-license plan.
- [ ] Replace `OWNER` in `CITATION.cff` with the verified GitHub owner.
- [ ] Obtain written confirmation covering ethics timing, parental consent,
      student assent, school policy, and public/controlled data sharing.
- [ ] Run `Rscript run_public_analysis.R` successfully in a clean environment.
- [ ] Run `Rscript verify_public_repository.R` successfully.
- [ ] Inspect every file and the full Git history for participant-level content.
- [ ] Create the GitHub repository as private first.
- [ ] Obtain coauthor approval before changing visibility to public.
- [ ] Create a versioned GitHub release only for the submission-locked version.
- [ ] Archive that release in Zenodo and add the DOI to `CITATION.cff` and the
      manuscript availability statement.
- [ ] Use OSF only for a registration or anonymous view-only review link; do not
      treat an editable OSF project as the canonical code repository.
