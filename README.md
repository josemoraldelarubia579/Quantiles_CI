# Quantiles_CI
Interval Estimation for Quantiles: A Monte Carlo Comparison of Five Methods
R Scripts, Simulation Data, and Reproducibility Materials

Author: José Moral de la Rubia
Software: R and IBM SPSS Statistics
Repository: https://github.com/josemoraldelarubia579/Quantiles_CI

1. Overview

This repository contains the R scripts, simulation datasets, and statistical analysis results associated with the study "Interval Estimation for Quantiles: A Monte Carlo Comparison of Five Methods."

The study evaluates and compares the performance of five methods for constructing confidence intervals for population quantiles through Monte Carlo simulations.

The repository is intended to support methodological transparency, reproducibility, and further research on quantile interval estimation.

2. Confidence Interval Methods

The following five methods are compared:

Asymptotic method: Confidence intervals based on asymptotic normality and kernel density estimation.
Binomial method: Confidence intervals based on the exact binomial distribution and order statistics.
Binomial-Wilson method: Confidence intervals constructed using Wilson's score-based approach.
Bootstrap n-out-of-n: Classical percentile bootstrap confidence intervals.
Bootstrap m-out-of-n: Percentile bootstrap confidence intervals using resamples of size m < n.

All methods are evaluated using a nominal confidence level of 95%.

3. Monte Carlo Simulation Design

The simulation study considers:

Population distributions: Cauchy, exponential, Poisson, discrete uniform, and beta-binomial.
Sample sizes: n = 20, 50, 100, 250, 500, and 1000.
Quantile levels: p = 0.05, 0.25, 0.50, 0.75, and 0.95.
Monte Carlo replications: 5,000 per experimental condition.
Bootstrap replications: 1,000 per sample for each bootstrap method.
Random seed: 12345.

The performance measures include:

Mean coverage probability (MC).
Absolute coverage error (ACE).
Mean confidence interval width (MCIW).

Additional measures include minimum and maximum interval widths and the frequency of infinite confidence limits.

4. Repository Contents

This repository contains the R scripts, simulation datasets, and statistical analysis results associated with the study.

4.1. R Scripts

Simulation_Script.R

Contains the R code used to generate random samples, construct confidence intervals using the five methods, perform Monte Carlo simulations, and calculate the performance measures.

Script_ANOVA_and_Figures.R

Contains the R code used to perform rank-based nonparametric mixed factorial analyses (F2-LD-F1), calculate ANOVA-type statistics and relative treatment effects, and generate the figures presented in the study.

4.2. Supplementary Script Documentation

Simulation_Script.docx

Word document containing the R code used for the Monte Carlo simulations, provided as supplementary documentation.

Script_ANOVA_and_Figures.docx

Word document containing the R code used for the statistical analyses and graphical representations, provided as supplementary documentation.

The .R files are recommended for code inspection, execution, and reproducibility, whereas the .docx files are retained for documentation purposes.

4.2. Simulation Data

Simulation.sav

SPSS dataset containing the results of the Monte Carlo simulations. This file serves as the input for the statistical analyses implemented in R.

Results_Simulation.xlsx

Excel file containing the simulation results, facilitating their examination and use without requiring SPSS.

4.3. Statistical Analysis Results

Results_ANOVA.xlsx

Excel file containing the results of the analyses of variance performed using IBM SPSS Statistics.

These results provide additional documentation of the statistical analyses performed in the study and complement the rank-based nonparametric analyses implemented in R.

5. Software Requirements

The simulations and statistical analyses were implemented using R and IBM SPSS Statistics.

The R scripts require the following packages:

extraDistr
haven
nparLD
tidyr
dplyr
ggplot2

The extraDistr package is used for the beta-binomial distribution, nparLD for rank-based nonparametric factorial analyses, and ggplot2 for graphical representations.

6. Reproducibility

The availability of the R scripts, simulation datasets, and statistical analysis results facilitates independent verification of the computational procedures and findings reported in the study.

6.1. Reproducing the Monte Carlo Simulations

To reproduce the Monte Carlo simulations:

Open Simulation_Script.docx and extract the R code.
Install the required R packages.
Execute the simulation code using the experimental conditions specified in the study.

6.2. Reproducing the Statistical Analyses and Figures

To reproduce the statistical analyses and figures:

Open Script_ANOVA_and_Figures.docx and extract the R code.
Install the required R packages.
Load the simulation dataset (Simulation.sav).
Update the input and output file paths according to the local computing environment.
Execute the statistical analyses and graphical procedures.

The scripts are provided as documentation of the computational procedures used in the study. Full automated reproduction may require additional data preparation and file-path adjustments.

7. Research Ethics

The study was conducted exclusively through computer-based Monte Carlo simulations.

No human participants, animals, or data derived from living organisms were involved.

8. Citation

If you use these scripts, datasets, or adapt the computational procedures, please cite the associated book chapter:

Moral-de la Rubia, J. (in press). Interval estimation for quantiles: A Monte Carlo comparison of five methods. In D. J. Jakobczak (Ed.), Mathematics and Computer Science: Research Updates (Vol. 10). Book Publisher International.

Complete bibliographic details, including page numbers and DOI (if available), will be added upon publication.

