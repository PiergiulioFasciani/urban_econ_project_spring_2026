# Project Pipeline Documentation

This repository contains an automated R-based pipeline for processing, analyzing, and visualizing French departmental data. This document outlines the technical workflow, script functions, and project structure without interpreting the statistical results.

## Project Structure

```
├── cleaner.R           # Data cleaning script (overwrites input file)
├── ue_project.R        # Main analysis and visualization script
├── ue_project.csv      # Primary data file (input/output of cleaner)
└── output/             # Generated results directory
    ├── output.txt      # Console output (tables, tests, summaries)
    └── *.png           # Generated plots and visualizations
```

## Prerequisites

The following R packages are required to run the pipeline:

- `readr`: Data import/export
- `dplyr`: Data manipulation
- `tidyr`: Data tidying
- `ggplot2`: data visualization
- `scales`: Graphical scaling
- `ineq`: Inequality measures (Gini, Lorenz)
- `lmtest`: Diagnostic tests for linear regression
- `sandwich`: Robust covariance matrix estimators

You can install them via R:
```r
install.packages(c("readr", "dplyr", "tidyr", "ggplot2", "scales", "ineq", "lmtest", "sandwich"))
```

## Pipeline Workflow

The workflow consists of two sequential steps: **Cleaning** and **Analysis**.

### 1. Data Cleaning (`cleaner.R`)

This script ensures the raw CSV data is properly formatted for analysis.

**Process:**
1.  **Ingestion**: Reads `ue_project.csv` as raw text to avoid parsing errors.
2.  **Conversion**: Converts specific columns from string format (often with European formatting like commas for decimals or currency symbols) into pure numeric values.
    - Targeting: `n_people_2026`, `pop_den_2022`, `disp_income`, `rent_50sqm`, `amenities`, `salary_2023`.
3.  **Overwrite**: Saves the cleaned dataframe back to `ue_project.csv`, enabling the file to serve as the single source for the analysis.

**Usage:**
```bash
Rscript cleaner.R
```

### 2. Statistical Analysis (`ue_project.R`)

This script performs the core analysis, generating statistical summaries, regression models, and visual diagnostics.

**Process:**
1.  **Setup**: Creates an `output/` directory if it doesn't exist and redirects console output to `output/output.txt`.
2.  **Data Loading**: Reads the processed `ue_project.csv`.
3.  **Descriptive Statistics**:
    - Generates Top 5 / Bottom 5 rankings for key metrics.
    - Calculates summary statistics (Mean, Median, SD, Min, Max).
4.  **Inequality Analysis**:
    - Computes **Population-Weighted Gini Coefficients** to account for disparities in department size.
    - Generates Population-Weighted Lorenz Curves.
5.  **Principal Component Analysis (PCA)**:
    - Performs PCA on amenities variables (`amenities`, `rent_50sqm`).
    - Extracts Principal Component 1 (PC1) to create a composite "Amenities Index".
6.  **Visualization**:
    - **Histograms**: Distribution of population density with mean/median markers.
    - **Boxplots**: Side-by-side comparison of Population vs. Density.
    - **Scatter Plots**: Relationships between Disposable Income, Rent, Salary, and the PCA-derived Amenities Index.
7.  **Regression Modeling**:
    - Fits 7 distinct Linear Regression models (OLS).
8.  **Diagnostics**:
    - **Heteroskedasticity Tests**: Runs Breusch-Pagan tests for all models.
    - **Robust Inference**: Calculates Heteroskedasticity-Consistent (HC3) Standard Errors.
    - **Residual Analysis**: Generates Residual vs. Fitted plots for visual inspection of model assumptions.

**Usage:**
```bash
Rscript ue_project.R
```

## Outputs

All results are automatically saved to the `output/` folder.

-   **`output.txt`**: Contains all textual output, including:
    -   Summary statistics tables.
    -   Gini coefficient values.
    -   Regression model summaries (coefficients, R-squared).
    -   Breusch-Pagan test statistics and p-values.
    -   Robust standard error tables.

-   **Visualizations (.png)**:
    -   `lorenz_curve_*.png`: Inequality visualizations.
    -   `hist_*.png`: Distribution plots.
    -   `boxplot_*.png`: Outlier and spread visualization.
    -   `scatter_*.png`: Bivariate relationships.
    -   `residuals_model_*.png`: Diagnostic plots for regression assumptions.
