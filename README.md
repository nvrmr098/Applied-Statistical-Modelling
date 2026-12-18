# B105 Applied Statistical Modelling: Google Play Store Analysis

Individual reassessment project for B105 Applied Statistical Modelling (Gisma University of Applied Sciences).

## Business questions
1. Do users rate paid apps differently from free apps? (Welch t-test, Wilcoxon test)
2. Does the average rating differ between the six largest categories? (ANOVA, Welch ANOVA, Kruskal-Wallis, Tukey HSD)
3. Which app characteristics predict reaching 1,000,000+ installs? (logistic regression, ROC/AUC)

## Dataset
Google Play Store Apps (Kaggle): https://www.kaggle.com/datasets/lava18/google-play-store-apps

Download `googleplaystore.csv` and place it in `data/`.

## How to run
```r
setwd("path/to/this/repo")
source("analysis.R")
```
Only base R is needed (tested with R 4.3.3). Plots are saved to `figures/`. `set.seed(105)` makes all results reproducible.

## Structure
- `analysis.R`: full analysis, split into 11 commented chunks (setup, cleaning, descriptive statistics, plots, H1, H2, H3)
- `figures/`: plots used in the report
- `output.txt`: full console output of one run
- `data/`: put the dataset here
