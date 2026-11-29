# Formative Assessment 12: Chapter 9 — Regression Analysis
## BIO2105 - FA12 Group 7 - Biostatistics

**Authors:**  Ayap, Princess Amberlin Mae | Domingo, Margaret | Ferrer, Phoebe Anne | Pepito, Yvonna Roselle (Section 4)

**November 29, 2026**

---

## Project Overview
This repository contains our exploration on regression analysis, using two built-in base R datasets (`trees` and `women`), we explore linear relationships, verify correlation and Ordinary Least Squares (OLS) regression formulas, compute confidence and prediction intervals, decompose sums of squares via ANOVA, and evaluate regression assumptions using residual diagnostics.

### Datasets Used
1. **`trees` (Black Cherry Trees, n = 31):** Examines whether tree diameter (`Girth`, in inches) predicts timber `Volume` (in cubic feet), including manual verification of Pearson's r, linear unit invariance, slope/centroid properties, R², and confidence vs. prediction intervals.
2. **`women` (American Women Ages 30–39, n = 15):** Models average `weight` (lbs) from `height` (inches), verifies the ANOVA sum-of-squares identity (\(SS_{\text{Total}} = SS_{\text{Regression}} + SS_{\text{Error}}\)), and evaluates linearity and normality through residual diagnostic plots.

---

## Repository Guide

* `README.md`: Project overview & Reproduction steps.
* `BIO2105_Regression_Analysis.R`: Documented executable R script covering all parts of the Paper.
* `BIO2105_Regression_Analysis.Rmd`: R Markdown source document integrating code, outputs, visualizations, and APA interpretations.
* `BIO2105_Regression_Analysis.html`: Rendered HTML report generated from the R Markdown source.

## How to Reproduce the Analysis

### Prerequisites
* **R** (version 4.0 or higher recommended)
* **RStudio** (with the `rmarkdown` and `knitr` packages installed for knitting)
* *Note:* Both `trees` and `women` are included in base R's `datasets` package, so no external data files or extra statistical packages are needed.

### Running the Code
1. **Clone or download** this repository to your local machine:
   ```bash
   git clone https://github.com
   ```
2.1 **Option A — Run the R Script:**
   * Open `BIO2105_Regression_Analysis.R` in RStudio.
   * Select all code (`Ctrl + A` / `Cmd + A`) and click **Run** (`Ctrl + Enter` / `Cmd + Enter`) to view all statistical outputs and plots in the RStudio Console and Plots pane.
2.2 **Option B — Knit the R Markdown Report:**
   * Open `BIO2105_Regression_Analysis.Rmd` in RStudio.
   * Click the **Knit** button at the top of the editor to generate `BIO2105_Regression_Analysis.html`.
