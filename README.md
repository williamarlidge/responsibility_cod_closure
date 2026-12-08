# responsibility_cod_closure

Data and R code for the following manuscript.

Arlidge, W. N. S., Riepe, C., Baumgärtner, S., & Arlinghaus, R. (in press). German recreational anglers' attributions of causal responsibility for the collapse of the western Baltic cod (*Gadus morhua*) stock. *Marine Policy*, 107373. https://doi.org/10.1016/j.marpol.2026.107373

Archived on Zenodo at https://doi.org/10.5281/zenodo.18635333.

## Overview

In autumn 2024, we surveyed German recreational cod anglers (n=713; response rate 61%) about the factors and actors they held causally responsible for the condition of the western Baltic cod stock. The scripts in this repository reproduce the weighted descriptive statistics, the survey-weighted t tests comparing resident and non-resident anglers, the Wilcoxon signed-rank tests between factor dimensions and actor groups, the Spearman correlations between factor and actor attributions, and all figures and tables in the main text and Supplementary Materials.

Post-stratification weights were derived by Dieter Koemle (IGB) by iterative proportional fitting (raking) with the R package `autumn`, calibrating 11 respondent variables to a telephone-survey benchmark of German marine anglers (details in Supplementary Materials S1 of the paper). The resulting weights are supplied in the data file (`weights_Dieter_w2_alle`) and are read, not recomputed, by the analysis scripts. `analysis/11_weights_replication.R` documents the procedure, embeds the benchmark distributions at the category resolution used for weighting, checks that the stored weights reproduce them, and re-derives the weights from the data file (this last step needs `autumn`, installed with `remotes::install_github("aaronrudkin/autumn")`); the re-derived weights match the stored ones to machine precision. Residents are anglers living in Mecklenburg-Western Pomerania or Schleswig-Holstein (`bund` codes 8 and 15).

## Repository structure

```
responsibility_cod_closure/
├── responsibility_cod_closure.Rproj
├── analysis/          R scripts (run from the project root)
├── data/              Survey data (CSV)
├── output/
│   ├── figures/       Figures written by the scripts
│   └── tables/        Tables written by the scripts (.docx)
├── LICENSE
└── README.md
```

## Data

| File | Description |
|---|---|
| `data/angler_causal_responsibility_raw.csv` | Second-wave survey responses of all 713 responding German recreational cod anglers, restricted to the variables used by the analysis scripts. The 653 respondents with complete weighting data carry a post-stratification weight; the other 60 are kept so that the sample flow (Figure S2) can be reproduced. Includes the weights, the sample flags `Q8check` (factor items) and `Q9check` (actor items), the rating of the current state of the stock (`B2`; 1 = very good to 5 = very bad, 6 = don't know) and the flag `B2check` for the 627 respondents included in the summary of that rating in Section 2.2 of the paper. Read by all analysis scripts. |

## Scripts

| Script | Output |
|---|---|
| `00_paths.R` | Shared folder paths using `here`, sourced by other scripts |
| `01_demographics_stats_weighted.R` | Weighted demographics and residency distribution (Section 3.1) and rating of the current state of the stock (Section 2.2); console output |
| `02_Tables_1_2_weighted.R` | Tables 1 and 2 (survey-weighted t tests, resident vs non-resident) |
| `03_Fig_1.R` | Figure 1 (Wilcoxon signed-rank tests for factor dimensions and actor groups) |
| `04_Fig_2.R` | Figure 2 (Spearman correlations between factor and actor attributions) |
| `05_FigS1_TableS1.R` | Figure S1 (distribution of weights) and Table S1 (weighted vs unweighted sample) |
| `06_FigS2.R` | Figure S2 (sample flow diagram; sample sizes calculated from the data file, number of invited anglers entered by hand) |
| `07_FigsS3_S4.R` | Figures S3 and S4 (factor and actor attributions by residency and for all anglers, weighted) |
| `08_Tables_1_2_unweighted.R` | Unweighted versions of Tables 1 and 2 by residency (reference only; not in the paper) |
| `09_Fig_S5.R` | Figure 1 comparisons split by residency, unweighted (reference only; not in the paper) |
| `10_Tables_S2_S5.R` | Tables S2-S5 (added during peer review, Oct 2026): PCA of the factor items with KMO, Bartlett, parallel analysis, alphas and a sensitivity check (S2); medians/IQR/range by residency (S3); PCA and reliabilities of the actor items (S4); composite-level Spearman correlations (S5). Written as .csv and .docx |
| `11_weights_replication.R` | Documents and re-derives the post-stratification weights from the data file (benchmark targets embedded; raking step needs `autumn`) |

## Reproducing the analysis

1. Open `responsibility_cod_closure.Rproj` in RStudio so that `here` resolves paths from the project root.
2. Run the scripts in `analysis/` in numerical order. Each script runs on its own and writes its output to `output/figures/` or `output/tables/`.

The scripts use `here`, `tidyverse`, `weights` (with `Hmisc`), `flextable`, `officer`, `ggtext`, `gridExtra`, `patchwork`, `psych` and `GPArotation`. Install any that are missing with `install.packages()` before running the scripts.

## How to cite

If you use this code or data, please cite the paper above and this archive:

Arlidge, W. N. S., Riepe, C., Baumgärtner, S., & Arlinghaus, R. Code and data for: German recreational anglers' attributions of causal responsibility for the collapse of the western Baltic cod (*Gadus morhua*) stock. Zenodo. https://doi.org/10.5281/zenodo.18635333

This DOI always resolves to the latest version of the archive.

## Licence

The code and data are released under the MIT Licence (see `LICENSE`).

## Contact

William N. S. Arlidge (william.arlidge@jcu.edu.au)
