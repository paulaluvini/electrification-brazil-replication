# Brazil Electrification Replication

This repository contains replication of selected results from Lipscomb, Mobarak, and Barham (2013), *Development Effects of Electrification: Evidence from the Topographic Placement of Hydropower Plants in Brazil*.

## Contents

There are three main folders within the repository:
- `data/`: replication datasets and original Stata do-file.
- `output/`: generated outputs.
- `Presentations/`: list of presentations for progress throughout working on this replication

Conversely, the main scrips are the following:
- `summary-stats.R`: replication of the descriptives table of the original paper.
- `table6-7-replication.R`: replication of the main results (OLS + IV) of the original paper.
- `specification-curve.R`: extension of the paper by producing a specification curve analysis.
- `migration-extension.Rmd`: extension of the paper by testing for migration as a potential alternative mechanism.
- `match_amc_ipea.Rmd`: helper script for migration-extension.Rmd, which matches the original data with census data.

## Use of AI disclaimer
We originally utilised AI to translate the stata .do file into a .R script which we could use as a first approximation to the data. This corresponds to the script "summary_stats_replication.Rmd". However, none of the final results we compute are taken from that script: they are all from code written by ourselves (i.e., the scrips mentioned in the previous section).

We furthermore used AI throughout for debugging and support with output formatting. We accept full responsibility for the final content.

## Notes

The public replication dataset does not include the GDP per capita and industrial GDP per capita variables reported in the published descriptive table. These variables are therefore not reconstructed unless the original county-level GDP source and harmonization crosswalk are added separately.

## Package citations
The packages crucial for our analysis include "fixest" for fixed effects model estimation, "stargazer" for well-formatted table outputs, "ivDiag" for effective F-statistic calculation, "specr" for specification curve analysis, and "censobr" for data on the brasilian census. We are thankful to the authors for their work.

Bergé, LR, Butts, K, McDermott, G (2026). "Fast and user-friendly econometrics estimations: The R package
  fixest." arXiv preprint 2601.21749.
  
Hlavac, Marek (2022). stargazer: Well-Formatted Regression and Summary Statistics Tables. R package
  version 5.2.3. https://CRAN.R-project.org/package=stargazer 
  
Lal A, Xu Y (2026). _ivDiag: Estimation and Diagnostic Tools for Instrumental Variables Designs_.
  doi:10.32614/CRAN.package.ivDiag <https://doi.org/10.32614/CRAN.package.ivDiag>. R package version 1.0.9,
  <https://CRAN.R-project.org/package=ivDiag>
  
Masur, P. K., & Scharkow, M. (2026). specr: Conducting and Visualizing Specification Curve Analyses
  (Version 1.1.0). https://CRAN.R-project.org/package=specr
  
Pereira RHM, Barbosa RJ (2023). censobr: Download Data from Brazil's Population Census. 
  doi:10.32614/CRAN.package.censobr. https://CRAN.R-project.org/package=censobr. 
