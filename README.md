# ERIS — reproducibility materials (final editorial release candidate)

Article: *Entropy-Regularized Resupply under Adversarial Observation: A Risk-Averse Optimization Model for Contested Island Sustainment*.

This archive accompanies a synthetic research case study. It preserves the supplied input, output and original figure data. It is an editorial release candidate, not an already published record.

| File | Description |
|---|---|
| `ERIS_Case_Study_Input.xlsx` | Supplied synthetic input, byte-for-byte unchanged (S1). |
| `ERIS_results_20261216.xlsx` | Supplied output of 16 December 2026, byte-for-byte unchanged (S2). |
| `ERIS_Decision_Studio_V1.0.2.R` | Supplied application, with two terminology-only changes to its user interface. |
| `ERIS_Publication_Figures.R` | Supplied standalone figure script with embedded values for manuscript Figures 2–5. |
| `Figures/` | Exact five images from the latest author-supplied REVIEW manuscript. Figure 1 is the methodological workflow; Figures 2–5 are the result plots. |
| `install_eris_packages.R` | Installation list for the declared software dependencies; not a historical environment lockfile. |
| `CITATION.cff` | Proposed citation metadata. |
| `SHA256SUMS.txt` | SHA-256 integrity record for staged files. |

The new output records application version 1.0.2, CLARABEL, OPTIMAL and the 16 December 2026 run. The 60 reference-agreement checks compare against embedded benchmark values; they are not 60 independent solver runs. The R numerical engine has not been changed. The case study evaluates the supplied finite instance and the prescribed sequential inventory accounting; equivalence to unrestricted recourse is not asserted. The entropy upper endpoint is based on sampling, not a certified maximum.

## Outstanding release information

- Exact R and package versions: add the genuine `sessionInfo.txt` from the authors’ R environment. No versions have been fabricated. The installer is a dependency list and was not executed in the editorial environment.
- License: to be selected by the authors/institution. No license grant is asserted.
- Zenodo DOI and GitHub release URL: pending actual deposit.
- Author approval, public-release authorization and compliance with anonymous-review requirements must be confirmed before public deposit.
- The original R code and plotting script were not re-executed in this editorial environment.

Supplementary material S3 has been excluded.
