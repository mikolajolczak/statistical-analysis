# Statistical Analysis Project

## Project structure

This project contains three R scripts, each focusing on a different statistical analysis task.

### 1. `power_analysis_t_vs_wilcoxon.R`
Simulation study comparing the statistical power of the two-sample t-test and the Wilcoxon rank-sum test.  
The script:
- Defines functions for estimating power through repeated simulations.
- Explores how power changes depending on sample size and variance.
- Produces plots comparing the power functions of both tests.

### 2. `student_vs_official_inflation_analysis.R`
Comparison of student self-measured inflation with official inflation data (2020–2023).  
The script:
- Reads data from text files.
- Produces line plots and boxplots for visual comparison.
- Performs hypothesis testing using the Wilcoxon signed-rank test.

### 3. `poisson_estimators_clt_demo.R`
Demonstration of the Central Limit Theorem using Poisson-distributed samples.  
The script:
- Generates Poisson samples with parameter λ = 2.
- Computes sample means as estimators of λ.
- Standardizes the estimators and shows their distribution.
- Overlays a standard normal density to illustrate convergence.

## Requirements
- R (>= 4.0)
- ggplot2 package