# ERIS Decision Studio

**Entropy-Regularized Island Sustainment (ERIS)**

![Version](https://img.shields.io/badge/version-1.0.2-blue) ![Language](https://img.shields.io/badge/language-R-276DC3) ![Interface](https://img.shields.io/badge/interface-Shiny-447099) ![License](https://img.shields.io/badge/license-MIT-green) [![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.25311224.svg)](https://doi.org/10.5281/zenodo.25311224)

## 1. Overview

ERIS Decision Studio is an R-based scientific research application accompanying the manuscript:

> **Entropy-Regularized Resupply under Adversarial Observation: A Risk-Averse Optimization Model for Contested Island Sustainment**

This repository provides the computational implementation, synthetic research dataset, recorded numerical results, and publication figures associated with the manuscript. Its purpose is to support transparent reporting, independent scientific scrutiny, and reproducibility of the reported synthetic case study.

The application implements the mathematical formulation presented in Section 3 of the manuscript (Equations 1–36) through an interactive R Shiny interface. The repository distinguishes the computational implementation, the recorded results, and the independent presentation of those results.

**Research scope:** The materials concern a synthetic academic instance. They do not establish validation against real-world observations or suitability for operational use.

## 2. Repository contents

| File or directory | Purpose |
| --- | --- |
| [ERIS_Decision_Studio_V1.0.2.R](ERIS_Decision_Studio_V1.0.2.R) | Main R Shiny application implementing the research formulation. |
| [ERIS_Case_Study_Input.xlsx](ERIS_Case_Study_Input.xlsx) | Synthetic case-study input workbook (Supplementary Material S1). |
| [ERIS_Case_Study_Output.xlsx](ERIS_Case_Study_Output.xlsx) | Recorded computational output dated 16 December 2026 (Supplementary Material S2). |
| [ERIS_Publication_Figures.R](ERIS_Publication_Figures.R) | Standalone R script for displaying manuscript Figures 2–5 using embedded case-study values. |
| [Figures/](Figures/) | Five archived manuscript figures: the methodological workflow and four result plots. |
| [install_eris_packages.R](install_eris_packages.R) | R package dependency installation script. |
| [CITATION.cff](CITATION.cff) | Machine-readable software citation metadata. |
| [SHA256SUMS.txt](SHA256SUMS.txt) | SHA-256 integrity manifest for the listed research files. |
| [LICENSE](LICENSE) | MIT software license. |
| [README.md](README.md) | Scientific and technical documentation. |

## 3. Software environment

| Component | Specification |
| --- | --- |
| Application | ERIS Decision Studio |
| Application version | 1.0.2 |
| Programming language | R |
| Graphical interface | Shiny |
| Optimization libraries | CVXR and CLARABEL |
| Workbook format | Microsoft Excel (.xlsx) |
| Plotting libraries | ggplot2, scales and patchwork |

The supplied installation script declares the following R package dependencies:

- **Application and interface:** shiny, shinythemes, DT
- **Data processing and exchange:** readxl, openxlsx, dplyr, tidyr, zip, xml2
- **Optimization:** CVXR, clarabel
- **Visualization:** ggplot2, scales, patchwork

An installed R environment and access to a CRAN mirror are required for initial dependency installation. RStudio is optional.

The dependency installer is not a version-pinned environment lockfile. Exact R and package versions from the original computation have not yet been archived. Consequently, identical numerical behavior across all software environments cannot be guaranteed.

## 4. Access and installation

Download the repository using **Code → Download ZIP**, or clone it using Git. Extract the archive and retain the original directory structure. From an R session with the repository as its working directory, install the declared dependencies:

```r
source("install_eris_packages.R")
```

The installer checks for missing packages before requesting their installation from CRAN.

Record the software environment used in any independent reproduction:

```r
capture.output(sessionInfo(), file = "sessionInfo.txt")
```

The generated session information describes the current reproduction environment, not the historical environment of the original case-study run.

## 5. Computational evidence and reproducibility

The repository separates three complementary forms of scientific evidence:

1. **Computational implementation:** the versioned R application and its declared software dependencies.
2. **Recorded numerical evidence:** the archived synthetic input and the output workbook corresponding to the reported case-study computation.
3. **Figure-level reproducibility:** the standalone plotting script and the five archived manuscript figures.

The recorded output identifies the following computation metadata, as documented in the original repository description:

| Attribute | Recorded value |
| --- | --- |
| Application version | 1.0.2 |
| Solver | CLARABEL |
| Reported solver status | OPTIMAL |
| Computation date | 16 December 2026 |

These entries describe the archived computation; they are not a claim that the solver has been independently re-executed during preparation of this repository.

### Interpretation of verification and methodological limits

- The 60 embedded reference-agreement checks compare numerical values with stored benchmarks; they are not 60 independent solver executions.
- The reported results relate to the supplied finite synthetic instance and its prescribed sequential inventory accounting. Equivalence to unrestricted recourse is not established.
- The reported entropy upper endpoint is based on sampling and should not be interpreted as a certified global maximum.
- Solver status, benchmark agreement, and file integrity are distinct forms of evidence. None alone establishes external validity.

## 6. Publication figures

The [Figures directory](Figures/) preserves the five figures associated with the manuscript.

| Figure | Role |
| --- | --- |
| [Figure 1](Figures/Figure_1.png) | Methodological workflow. |
| [Figure 2](Figures/Figure_2.png) | Manuscript result plot. |
| [Figure 3](Figures/Figure_3.png) | Manuscript result plot. |
| [Figure 4](Figures/Figure_4.png) | Manuscript result plot. |
| [Figure 5](Figures/Figure_5.png) | Manuscript result plot. |

The standalone figure script contains embedded case-study values and is intended to reproduce the visual presentation of Figures 2–5. It does not independently solve the underlying optimization problem, generate Figure 1, or automatically export graphics files. It displays the generated plots in the active R graphics device.

In RStudio, open the plotting script and select **Source** to display the four result figures in the Plot history. The script also provides the `show_figure()` function to redisplay an individual figure.

For independent verification, the embedded plotting values should be compared against the archived output workbook and the corresponding manuscript results.

## 7. Data integrity

The [SHA256SUMS.txt](SHA256SUMS.txt) manifest records SHA-256 digests of the listed research files. It supports detection of unintended changes during download, transfer, or archival.

On systems with GNU Coreutils, execute the following command from the repository root:

```bash
sha256sum -c SHA256SUMS.txt
```

On Windows PowerShell, individual file digests can be obtained with:

```powershell
Get-FileHash -Algorithm SHA256 .\ERIS_Case_Study_Output.xlsx
```

Compare the resulting digest with the corresponding entry in the manifest. A matching checksum establishes byte-level agreement with the recorded digest; it does not independently validate the numerical methodology.

## 8. Authors and citation

The authors listed in the repository citation metadata are:

| Author | ORCID |
| --- | --- |
| Sideris Kiratsoudis | [0009-0006-0584-2751](https://orcid.org/0009-0006-0584-2751) |
| Vassilis Tsiantos | [0000-0001-6317-4284](https://orcid.org/0000-0001-6317-4284) |
| Alexandros Z. Spyropoulos | [0000-0002-5056-1952](https://orcid.org/0000-0002-5056-1952) |

**Suggested repository citation:**

Kiratsoudis, S., Tsiantos, V., & Spyropoulos, A. Z. (2026). *ERIS Decision Studio: Scientific Software and Reproducibility Materials* [Computer software and reproducibility materials]. Zenodo. https://doi.org/10.5281/zenodo.25311224

Machine-readable citation information is provided in [CITATION.cff](CITATION.cff).

### Persistent identifiers

| Record | Identifier or link |
| --- | --- |
| Source repository | [GitHub](https://github.com/skiratsoudis/ERIS-Decision-Studio) |
| Zenodo archive DOI | [10.5281/zenodo.25311224](https://doi.org/10.5281/zenodo.25311224) |
| Associated manuscript DOI | Not yet recorded |

The Zenodo archive provides a persistent reference to the research materials. For citations referring specifically to version 1.0.2, use the DOI listed for that individual release on Zenodo. The associated article should also be cited when its bibliographic details become available.

## 9. License and use

The software is distributed under the [MIT License](LICENSE), subject to the terms in that file. The licensing and reuse rights of the manuscript, datasets, and figures should be assessed separately where applicable. The presence of a software license does not by itself establish rights to third-party material.

The research package is provided for scientific examination and academic reproducibility, without warranty.

## 10. Repository maintenance

Questions concerning the research materials, reproducibility issues, or discrepancies in the reported results may be submitted through the [GitHub Issues](https://github.com/skiratsoudis/ERIS-Decision-Studio/issues) page.

To facilitate investigation, include the application version, relevant file name, software environment, and a concise description of the discrepancy. Do not upload confidential, personal, or restricted information.

---

**ERIS Decision Studio | Scientific research and computational reproducibility**
