# Biometry: Statistical Analysis of Medical Data in R

## Overview

This project was completed as part of the *Fundamentals of Biometry* module. It demonstrates the application of statistical methods to a medical dataset using R, with a focus on identifying factors associated with birth weight.

The analysis uses the `birthwt` dataset from the `MASS` package, containing 189 observations and 10 variables collected at Baystate Medical Center in 1986.

## Objectives

- Explore and describe medical data using descriptive statistics.
- Identify missing values and prepare variables for statistical analysis.
- Visualize distributions and relationships using histograms, bar plots, box plots, ECDFs, and mosaic plots.
- Investigate associations between maternal characteristics and birth weight.
- Evaluate factors associated with low birth weight (below 2,500 g).
- Examine relationships between categorical and continuous variables.

## Methods

The analysis applies a range of biostatistical techniques:

- **Data preparation:** Data inspection, missing-value assessment, variable recoding, and factor conversion.
- **Descriptive statistics:** Frequency tables, summary statistics, means, medians, and distributions.
- **Data visualization:** Histograms, bar plots, box plots, empirical cumulative distribution functions (ECDFs), scatter plots, and mosaic plots.
- **Statistical inference:** Hypothesis testing, p-values, confidence intervals, and comparisons between groups.
- **Correlation analysis:** Pearson correlation coefficients to assess relationships between continuous variables.
- **Categorical data analysis:** Contingency tables, proportion tests, odds ratios, and Yule's Y association coefficient.
- **Group comparisons:** T-tests and comparisons of continuous and binary outcomes across groups.

## Dataset

The `birthwt` dataset includes maternal and pregnancy-related characteristics, such as:

- Maternal age and weight
- Smoking status
- Previous premature labours
- History of hypertension
- Uterine irritability
- Number of physician visits during the first trimester
- Infant birth weight

The analysis considers both continuous birth weight and a binary low-birth-weight outcome (below 2,500 g).

## Tools and Technologies

- **R**
- `MASS` – access to the birthwt dataset
- `OurTools` – functions for descriptive statistics and data visualization

## Repository Contents

- `biometry_analysis.R` – commented R script containing data preparation, statistical analyses, visualizations, and interpretations.

## Key Learning Outcomes

Through this project, I gained practical experience in:

- Applying statistical methods to biomedical datasets.
- Selecting appropriate statistical tests based on variable types.
- Interpreting statistical results and p-values.
- Assessing associations between clinical and maternal characteristics.
- Communicating findings through statistical visualizations.

