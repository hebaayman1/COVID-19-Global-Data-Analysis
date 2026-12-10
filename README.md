# COVID-19 Data Science Project

**Country-level analytics, statistical modelling and unsupervised learning in R**

![R](https://img.shields.io/badge/R-Data%20Science-276DC3?logo=r&logoColor=white)
![Workflow](https://img.shields.io/badge/Workflow-Tidyverse-447099)
![Report](https://img.shields.io/badge/R%20Markdown-Rendered-23856D)
![Clustering](https://img.shields.io/badge/Clustering-Validation%20completed-23856D)
![Dashboard](https://img.shields.io/badge/Shiny-Testing%20pending-D97706)

This project explores reported COVID-19 cases, outcomes and weekly growth across countries and World Health Organization (WHO) regions. It implements a reproducible data science workflow, from Excel data preparation and exploratory analysis to statistical testing, regression evaluation, K-means clustering and principal component analysis (PCA).

The project includes a successfully rendered R Markdown report and an R Shiny dashboard implementation. Clustering sensitivity and subsampling stability analyses have now been completed. The four-cluster model is retained as the primary descriptive model, with a three-cluster alternative under specific sensitivity scenarios. The report needs to be updated and rendered again to incorporate the latest validation outputs, and local dashboard testing remains pending.

> **Scope:** This is a historical, cross-sectional dataset, not a live COVID-19 monitoring system or a clinical risk assessment. The report generation date is not the date of the underlying COVID-19 observations.

## Table of contents

- [Research questions](#research-questions)
- [Dataset and data preparation](#dataset-and-data-preparation)
- [Analytical workflow](#analytical-workflow)
- [Key findings](#key-findings)
- [Project structure](#project-structure)
- [Getting started](#getting-started)
- [Report and dashboard](#report-and-dashboard)
- [Limitations](#limitations)
- [References and author](#references-and-author)

## Research questions

1. Which countries and WHO regions have the highest reported confirmed case counts?
2. How do reported case fatality and recovery percentages differ across countries and regions?
3. What relationship exists between confirmed cases and reported deaths?
4. Which countries and regions recorded the highest absolute or relative weekly growth?
5. Do country-level case fatality ratio distributions differ across WHO regions?
6. Can countries be grouped according to similar reported COVID-19 characteristics?

## Dataset and data preparation

| Attribute | Description |
| --- | --- |
| Raw input | `data/raw/country_wise_latest.xlsx` |
| Original dimensions | 187 rows × 15 columns |
| Processed dimensions | 187 rows × 20 columns |
| Observational unit | Country or territory |
| Geographical coverage | 6 WHO regions |
| Temporal coverage | One historical snapshot with previous-week counts and reported new counts |
| Original source | **Pending:** add the verified dataset provider and original URL |
| Snapshot date | **Pending:** add the verified observation date |

The raw dataset includes country and region identifiers, confirmed cases, deaths, recovered and active cases, reported new counts, case-outcome ratios and weekly changes. The raw input is preserved separately from processed outputs.

### Data quality and cleaning

- Standardized column names and converted the WHO region variable to a factor.
- Checked missing values, duplicate countries, numerical types and case-count identities.
- Recalculated the death-to-recovery ratio; recorded six undefined ratios as `NA` rather than dividing by zero.
- Retained and flagged six countries with zero reported recoveries and the negative weekly change recorded for Jordan. Neither anomaly is assumed to represent a verified reporting error.
- Preserved all 187 country records. The processed data have no duplicate countries, infinite ratios or inconsistent case totals.

### Tidy data and feature engineering

The workflow uses `pivot_longer()` and `separate()` to illustrate reshaping and separating combined variable names into individual fields. Derived indicators make comparisons more interpretable than absolute totals alone.

| Indicator | Calculation |
| --- | --- |
| Case fatality ratio (CFR) | Deaths / Confirmed × 100 |
| Recovery percentage | Recovered / Confirmed × 100 |
| Active case percentage | Active / Confirmed × 100 |
| Weekly growth | (Confirmed − Previous-week confirmed) / Previous-week confirmed × 100 |
| New-case share of confirmed cases | New cases / Confirmed × 100 |
| Global confirmed case share | Country confirmed / Total confirmed × 100 |

Aggregate regional and global rates are calculated using summed numerators and denominators, not unweighted averages of country percentages. Undefined ratios are retained as missing values where the denominator is zero.

## Analytical workflow

| Stage | Script | Main methods |
| --- | --- | --- |
| Data import | `01_data_import.R` | `readxl`, Excel import |
| Data understanding | `02_data_understanding.R` | Structure, summaries, regional counts |
| Data cleaning | `03_data_cleaning.R` | Missingness, duplicates, anomaly flags |
| Data transformation | `04_data_transformation.R` | Standardized names, tidy data |
| Feature engineering | `05_feature_engineering.R` | Derived relative indicators and validation |
| Exploratory analysis | `06_eda.R` | Rankings, distributions, IQR outliers, regional comparisons and correlations |
| Statistical analysis | `07_statistical_analysis.R` | Correlation tests, regression, diagnostics, 10-fold CV and regional rank tests |
| Machine learning | `08_machine_learning.R` | Standardization, elbow method, silhouette analysis, K-means, PCA, sensitivity and ARI stability analysis |

## Key findings

The following values come from the successfully rendered report and the subsequently generated clustering sensitivity and stability outputs. They are historical dataset results, not current epidemiological statistics.

### Global overview

| Metric | Recorded value |
| --- | ---: |
| Confirmed cases | 16,480,485 |
| Reported deaths | 654,036 |
| Recovered cases | 9,468,087 |
| Active cases | 6,358,362 |
| Aggregate CFR | 3.97% |
| Aggregate recovery percentage | 57.45% |
| Aggregate active case percentage | 38.58% |
| Net weekly increase | 1,766,862 (12.01%) |

The Americas accounted for 53.63% of recorded confirmed cases. The US had the highest confirmed case count (4,290,259), and Yemen recorded the highest CFR among countries with at least 1,000 confirmed cases (28.56%). South-East Asia recorded the highest aggregate weekly growth (24.15%). These findings describe the historical observations rather than population-adjusted infection or mortality risk.

![Confirmed cases by WHO region](visualizations/regional_confirmed.png)

### Statistical analysis and regression

Confirmed cases and deaths showed a strong positive association: Pearson's r = 0.9347 and Spearman's rho = 0.9389. Both correlation tests had p-values below 2.2 × 10⁻¹⁶. The association remained strong when the US was excluded (Pearson 0.8412; Spearman 0.9379), but does not establish a causal relationship.

Three regression specifications were compared using the same ten folds and one held-out prediction per country. Errors were evaluated on the original death-count scale. For the log-response model, the smearing correction was estimated using training-fold residuals only.

| Model | MAE | RMSE |
| --- | ---: | ---: |
| Linear regression | 1,872.94 | **5,080.78** |
| Log regression with smearing correction | **1,734.05** | 5,596.85 |
| Log regression with direct back-transformation | 1,971.51 | 7,658.30 |

The linear model minimized RMSE, whereas the smearing-corrected log model minimized MAE. Log transformation improved residual behaviour but did not eliminate departures from model assumptions. The comparison evaluates held-out countries in the same historical snapshot; it is not a forecast of future deaths.

### Regional statistical comparison

The Kruskal–Wallis test found evidence of differences in country-level CFR distributions across WHO regions (H = 23.68, df = 5, p = 0.0002501). This overall finding remained statistically significant after restricting the analysis to countries with at least 1,000 confirmed cases (p = 0.001737).

Pairwise Wilcoxon tests with Holm correction identified three statistically significant comparisons at alpha = 0.05:

| Comparison | Adjusted p-value |
| --- | ---: |
| Europe vs. Western Pacific | 0.0043 |
| Europe vs. South-East Asia | 0.0361 |
| Europe vs. Africa | 0.0379 |

These results do not identify the causes of regional differences. The sensitivity test supports the overall regional finding, not necessarily every individual pairwise comparison.

![Distribution of country-level case fatality ratios](visualizations/regional_cfr_boxplot.png)

### Unsupervised learning: K-means clustering

The clustering model uses three standardized features: CFR, recovery percentage and weekly growth percentage. Absolute counts and WHO region identifiers are not used in training. Active case percentage is omitted to avoid including all three mathematically dependent case-outcome ratios.

The elbow method and average silhouette analysis supported **K = 4** within the tested range. The selected model has an average silhouette score of **0.4271** and a between-cluster sum-of-squares proportion of **69.49%**. The first two principal components retain **82.95%** of standardized feature variance.

| Cluster | Countries | Mean CFR | Mean recovery | Mean weekly growth | Descriptive profile |
| --- | ---: | ---: | ---: | ---: | --- |
| 1 | 106 | 2.27% | 83.20% | 6.03% | High reported recovery, slower growth |
| 2 | 10 | 14.30% | 48.07% | 3.44% | High reported CFR |
| 3 | 68 | 2.58% | 40.58% | 19.61% | Lower reported recovery, elevated growth |
| 4 | 3 | 1.78% | 20.60% | 178.98% | Extreme weekly growth |

![Four cluster profiles](visualizations/cluster_profiles.png)

![Country clusters projected onto two principal components](visualizations/pca_clusters.png)

Cluster 4 contains Papua New Guinea, Gambia and the Bahamas. Its small membership and extreme growth rates are important when interpreting the clustering results. PCA is used for visualization, not as the input to the K-means model. The cluster names describe recorded characteristics, not medical risk categories. Three countries in Cluster 3 have negative silhouette widths, which indicates some ambiguity in cluster membership.

### Cluster sensitivity and stability

#### Sensitivity analysis

Five scenarios were evaluated to determine how the clustering responds to zero reported recoveries, unusually high weekly growth and small previous-week case counts. For each scenario, the three features were standardized again, K-means was refitted and average silhouette scores were compared for K = 2–8. The Adjusted Rand Index (ARI) compares the original four-cluster partition with the refitted K = 4 partition for the countries retained in that scenario; it does not compare the original model directly with the best-K model when best K is 3.

| Scenario | Countries | Best K | Best silhouette | Silhouette at K = 4 | ARI at K = 4 |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Complete dataset | 187 | 4 | 0.4271 | 0.4271 | 1.0000 |
| Exclude zero reported recoveries | 181 | 4 | 0.4389 | 0.4389 | 0.9590 |
| Exclude weekly growth > 100% | 184 | 3 | 0.4432 | 0.4117 | 0.8117 |
| Exclude both conditions | 178 | 3 | 0.4361 | 0.3584 | 0.6339 |
| Previous-week confirmed cases ≥ 1,000 | 142 | 3 | 0.4371 | 0.4133 | 0.7452 |

Excluding the six countries with zero recorded recoveries retained K = 4 and produced an ARI of 0.9590. Excluding the three countries with weekly growth above 100% instead favored K = 3. Restricting the analysis to countries with at least 1,000 previous-week confirmed cases also favored three clusters. These exploratory scenarios indicate that the fourth cluster is strongly influenced by extreme weekly growth and that the preferred number of clusters depends on the analytical sample. They do not prove that the excluded observations are erroneous.

#### Subsampling stability

The four-cluster model was refitted in 50 random subsamples, each containing 149 countries (80% of 187, rounded down), sampled without replacement. Features were standardized separately for each subsample. ARI measures agreement with the original partition on the shared countries, regardless of cluster numbering.

| Metric | Result |
| --- | ---: |
| Number of runs | 50 |
| Countries per run | 149 |
| Mean ARI | 0.9557 |
| Median ARI | 0.9749 |
| Standard deviation (sample) | 0.0691 |
| Minimum ARI | 0.6820 |
| Maximum ARI | 1.0000 |
| Runs with ARI ≥ 0.90 | 45/50 (90%) |
| Runs with ARI ≥ 0.95 | 38/50 (76%) |
| Runs with ARI = 1 | 16/50 (32%) |

![K-means stability across 50 random subsamples](visualizations/cluster_stability.png)

The high average and median ARI indicate strong overall agreement under random subsampling. A small number of lower scores show that the solution is not perfectly stable. ARI is a partition-agreement measure, not classification accuracy or a measure of performance on future data.

#### Final model selection

**K = 4 is retained as the primary model** for the complete 187-country dataset because both the elbow and silhouette analyses support it and it preserves the exceptional high-growth profile. **K = 3 is documented as an alternative** when extreme growth observations are excluded or the previous-week case threshold is applied. The model is generally stable under random subsampling, but the sensitivity results show that it is not invariant to targeted changes in the dataset.

Validation outputs: [sensitivity results](results/cluster_sensitivity.csv) and [stability results](results/cluster_stability.csv).

## Project structure

The expected repository layout follows the paths used by the R scripts, report and dashboard. Output directories contain generated artifacts; selected examples are shown below.

```text
.
├── data/
│   ├── raw/
│   │   └── country_wise_latest.xlsx
│   └── processed/
│       ├── covid_clean.rds
│       ├── covid_transformed.rds
│       ├── covid_features.rds
│       └── covid_features.csv
├── scripts/
│   ├── 01_data_import.R
│   ├── 02_data_understanding.R
│   ├── 03_data_cleaning.R
│   ├── 04_data_transformation.R
│   ├── 05_feature_engineering.R
│   ├── 06_eda.R
│   ├── 07_statistical_analysis.R
│   └── 08_machine_learning.R
├── results/                         # CSV summaries and RDS models
│   ├── global_summary.csv
│   ├── region_summary.csv
│   ├── cross_validation_results.csv
│   ├── model_comparison.csv
│   ├── cluster_profile.csv
│   ├── cluster_quality.csv
│   ├── clustered_countries.csv
│   ├── cluster_sensitivity.csv
│   └── cluster_stability.csv
├── visualizations/                  # Generated PNG figures
│   └── cluster_stability.png
├── dashboard/
│   └── app.R
├── reports/
│   ├── covid19_final_report.Rmd
│   └── covid19_final_report.html
└── README.md
```

## Getting started

### Prerequisites

- R (the report was generated using R 4.6.1).
- RStudio is recommended for running the interactive analysis scripts and knitting the report.
- Pandoc for HTML report generation (normally bundled with RStudio).
- The original Excel file, or the processed dataset if only running the report and dashboard.

Install the core R packages once, when an internet connection is available:

```r
install.packages(c("readxl", "tidyverse", "cluster", "rmarkdown", "knitr"))
```

Additional packages for the dashboard and clustering validation:

```r
install.packages("shiny")   # Interactive dashboard
install.packages("mclust")  # Adjusted Rand Index for clustering validation
```

After installation, analyses use local data. Run package installation separately from analysis; comment out any standalone `install.packages()` lines in the scripts or dashboard before running offline.

### Run the analysis

Open the project root as the working directory in RStudio. Place the original dataset at `data/raw/country_wise_latest.xlsx`. If the raw data is not included in the repository, obtain it from the verified original source before running the import step.

Create the output directories if necessary:

```r
for (d in c("data/processed", "results", "visualizations", "reports")) {
  dir.create(d, recursive = TRUE, showWarnings = FALSE)
}
```

Run the scripts in numerical order, in the same R session for scripts 01–03:

```r
source("scripts/01_data_import.R")
source("scripts/02_data_understanding.R")
source("scripts/03_data_cleaning.R")
source("scripts/04_data_transformation.R")
source("scripts/05_feature_engineering.R")
source("scripts/06_eda.R")
source("scripts/07_statistical_analysis.R")
```

The scripts include interactive inspection calls such as `View()`. Run them in RStudio and review the outputs between stages. In script 07, use the final corrected cross-validation loop, then regenerate the metrics, comparison plot and saved CSV outputs from that result. Check that there are exactly 187 rows, 187 distinct countries and no duplicates before saving. The earlier exported CV files contained 205 rows (18 duplicate records), while the rendered report verified the corrected 187-country result. Ensure that no older CSV or plot remains in the repository.

With `mclust` installed, run the complete machine-learning script, including the sensitivity and stability sections:

```r
source("scripts/08_machine_learning.R")
```

If `mclust` is unavailable, the baseline K-means and PCA sections can still be run separately. The completed validation results are saved in `results/cluster_sensitivity.csv` and `results/cluster_stability.csv`, and the histogram is saved in `visualizations/cluster_stability.png`. Use those exact filenames (without download suffixes such as `(1)`) so the report and dashboard can find them. Recalculate the validation outputs whenever the baseline model or input dataset changes.

The report can also be generated directly from `data/processed/covid_features.rds` (or its CSV fallback), without rerunning every analysis script.

## Report and dashboard

### R Markdown report

- [Report source (.Rmd)](reports/covid19_final_report.Rmd)
- [Rendered report (.html)](reports/covid19_final_report.html) — download and open locally in a browser if GitHub displays HTML as source code.

The previous rendered report contains 14 main sections, 32 analytical tables, 27 figures and a source-code appendix. The report recalculates core analytical results, includes model diagnostics and can read the saved sensitivity and stability CSV files. Update the report narrative and knit it again to incorporate the completed validation results; the existing HTML predates those outputs.

From the project root:

```r
rmarkdown::render("reports/covid19_final_report.Rmd")
```

Alternatively, open the `.Rmd` file in RStudio and select **Knit to HTML**. Before re-rendering, update the executive summary, clustering interpretation, sensitivity and stability section, discussion and conclusion to reflect the completed analyses. Complete the source and snapshot-date parameters and the student metadata before final submission. The HTML embeds the figures; displaying some mathematical notation may require MathJax connectivity.

### Interactive R Shiny dashboard

The implementation in `dashboard/app.R` is designed to provide seven analytical pages:

| Page | Purpose |
| --- | --- |
| Overview | Global and selected-region KPIs |
| Country Analysis | Country rankings, filters and details |
| Regional Analysis | Comparisons across WHO regions |
| Weekly Growth | Absolute and relative weekly changes |
| Statistical Analysis | Correlation, regression, cross-validation and regional inference |
| Machine Learning | Cluster profiles, silhouette analysis, PCA, sensitivity and stability results |
| Data Quality | Missingness, anomalies and validation |

To launch the dashboard from the project root after installing Shiny:

```r
shiny::runApp("dashboard")
```

The application reads the processed dataset and saved project outputs, including `cluster_sensitivity.csv` and `cluster_stability.csv`. No dashboard code change is required solely to load these newly available results when they are saved at the expected paths. Restart the application to reload the files and verify the Machine Learning page. The dashboard has not yet been runtime-tested or deployed; verify its filters, plots, tables, downloads and consistency with the updated report before publishing it.

## Limitations

- The dataset is cross-sectional and cannot support longitudinal analysis or forecasting.
- Population, testing coverage, age structure and healthcare indicators are unavailable. Comparisons are not adjusted for these factors.
- CFR uses reported confirmed cases as the denominator and may be influenced by reporting practices and unresolved active cases.
- Zero recorded recoveries and negative weekly change may reflect reporting limitations. Very small previous-week counts can produce extreme percentage growth.
- Country observations are not necessarily independent random samples. Statistical inference is exploratory and does not establish causality.
- K-means depends on feature selection, scaling and outliers. The silhouette score indicates remaining overlap. The preferred number of clusters drops to three in several sensitivity scenarios, and the high overall subsampling ARI does not imply robustness to all changes. The four-cluster structure is descriptive, not a validated clinical classification.

## References and author

### References

- Original COVID-19 dataset: **source URL and observation date to be verified and added**.
- Duan, N. (1983). Smearing estimate: A nonparametric retransformation method. *Journal of the American Statistical Association, 78*(383), 605–610.
- R Project for Statistical Computing: <https://www.r-project.org/>
- Tidyverse: <https://www.tidyverse.org/>
- ggplot2: <https://ggplot2.tidyverse.org/>
- R package `cluster`: <https://cran.r-project.org/package=cluster>
- R package `mclust` (Adjusted Rand Index): <https://cran.r-project.org/package=mclust>
- R Markdown: <https://rmarkdown.rstudio.com/>
- Shiny: <https://shiny.posit.co/>

### Author

**Heba Ayman Ramadan Musleh**  
