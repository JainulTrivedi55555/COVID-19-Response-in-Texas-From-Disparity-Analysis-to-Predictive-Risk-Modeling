# COVID-19 Response in Texas — From Disparity Analysis to Predictive Risk Modeling

A three-part data analysis project built in R that examines COVID-19 outcomes across Texas counties. Starts with exploratory analysis and disparity mapping, moves into unsupervised clustering, and finishes with a full predictive risk classification pipeline using KNN, Random Forest, and SVM.

---

## What This Project Covers

### Part 1 — Exploratory Analysis & Disparity Study
Explores three datasets (Texas COVID-19 cases, US census data, and Google Mobility reports) to understand how demographics and socioeconomic factors relate to COVID-19 outcomes across counties.

- Data cleaning: missing value handling, duplicate removal, outlier capping (1st–99th percentile)
- County-level heat maps for deaths per case, total population, and median income
- Correlation analysis between deaths per 1,000 and median income
- Mobility pattern comparisons across high vs. low population density counties
- Income bracket segmentation (Low / Middle / High) with mortality rate breakdowns

### Part 2 — Clustering Texas Counties
Groups Texas counties by socioeconomic and demographic profiles using multiple unsupervised methods, then compares them side by side.

- K-Means clustering (elbow method for optimal k, silhouette scoring)
- Agglomerative Hierarchical Clustering with dendrogram visualization
- DBSCAN for density-based cluster detection
- t-SNE and PCA for cluster visualization
- Self-Organizing Maps (SOM)
- Cluster quality evaluated via Adjusted Rand Index (ARI), within/between-cluster sum of squares

### Part 3 — Predictive Risk Modeling
Builds a county-level COVID-19 risk classifier (Low / Medium / High) based on census features and case data.

- Feature engineering: deaths per case, cases per 10,000, racial composition percentages, 65+ population share
- Feature selection via chi-squared importance scoring and RFE with SVM
- Models trained: KNN (k=1–10, 10-fold CV), Random Forest (100 trees), SVM (radial kernel)
- ROC curves and AUC scores compared across all three models
- Confusion matrix heatmap comparison

---

## Datasets Used

| File | Description |
|---|---|
| `COVID-19_cases_TX_Project-1.csv` | Texas county-level case and death counts |
| `COVID-19_cases_plus_census_Project-1.csv` | US census + COVID-19 combined dataset |
| `cb_2022_us_county_20m_project_2.*` | US Census TIGER shapefile for county boundaries |

> The Global Mobility Report (Google) was also used in Part 1 but is not included in the repo — download from [Google COVID-19 Community Mobility Reports](https://www.google.com/covid19/mobility/).

---

## Stack

R · tidyverse · ggplot2 · caret · randomForest · e1071 · cluster · dbscan · Rtsne · kohonen · corrplot · sf · tigris · pROC · FSelector

---

## Project Layout

```
├── Project-1.R                              # EDA, disparity analysis, heat maps
├── Project-1.pdf                            # Part 1 report
│
├── project_2.R                              # Clustering analysis
├── project_2.pdf                            # Part 2 report
│
├── Project_3.R                              # Predictive risk modeling
├── Project_3.pdf                            # Part 3 report
│
├── COVID-19_cases_TX_Project-1.csv
├── COVID-19_cases_plus_census_Project-1.csv
│
└── cb_2022_us_county_20m_project_2.*        # County shapefile (5 files)
```

---

## Notes

- File paths in the R scripts point to local directories — update these to match your machine before running
- Part 3 trains on data from TX, CA, FL, NY, IL, and LA; tests on remaining states
