\# Epistemic Drift and the Matthew Effect in Environmental Science



\*\*Replication Data and Computational Pipeline\*\*



This repository contains the complete, version-controlled computational architecture required to reproduce the scientometric analysis, segmented time-series regression, and Log-Normal Linear Mixed Models (LMM) presented in the associated manuscript. 



\## Repository Architecture



The pipeline is entirely modular and anchored via the `here` package to ensure absolute reproducibility across different operating systems.



\* `/data/raw/`: Contains the original, pristine Boolean extraction matrices from the Scopus database ($N = 94,291$).

\* `/data/processed/`: Contains the consolidated master dataset ($N = 91,009$), the Henry Protocol validation subsamples ($N = 600$), and the truncated active citation economy matrix ($N = 84,614$).

\* `/scripts/`: Contains the three modular R scripts required to execute the analysis.

\* `/outputs/`: Contains the publication-ready high-resolution figures (PNG and LZW-compressed TIFF).



\## Execution Protocol



To reproduce the findings, clone this repository and execute the scripts in the following strict numerical sequence:



1\. \*\*`01\_data\_consolidation.R`\*\*: Ingests raw Scopus data, cleans metadata, deduplicates matrices, extracts programmatic validation samples, and explicitly truncates structural zeros.

2\. \*\*`02\_macro\_segmented\_regression.R`\*\*: Executes Davies' test and segmented time-series regression to mathematically identify structural breakpoints ($\\psi$) in publication velocity (Generates Figure 2).

3\. \*\*`03\_micro\_lmm.R`\*\*: Applies a Log-Normal Linear Mixed Model with a random intercept (Journal) to extract temporal decay slopes and Geometric Mean Ratios (Generates Figures 3 \& 4).



\## System Requirements

\* R version 4.3.0 or higher.

\* Required Packages: `dplyr`, `readr`, `stringr`, `janitor`, `here`, `segmented`, `nlme`, `ggplot2`, `ggeffects`, `viridis`, `scales`.



\## License

The data is provided under a CC-BY 4.0 license. The computational scripts are provided under an MIT License.

