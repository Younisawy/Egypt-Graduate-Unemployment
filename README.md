# Determinants of Unemployment Duration Among Egyptian Graduates

**The question:** once an Egyptian graduate leaves university, what makes the wait for a first job longer for some graduates than for others?

**Why it matters:** graduate unemployment is usually reported as one national number. Duration shows who is actually stuck: which graduates wait months and which wait years.

## Data
- 2024 Egypt Labor Force Survey (household and individual files).
- Merged the household and individual files into one analysis dataset, recoded the variables used in the models, and restricted the sample to unemployed bachelor's degree holders under 40.
- Missing income imputed with MICE (multiple imputation by chained equations).
- Final sample: 2,309 individuals.

## Method
- Started with OLS on log unemployment duration; diagnostic tests showed several key assumptions were violated, so it was not kept as the final model.
- Tested machine learning approaches as an alternative; they did not resolve it either.
- Final model: median quantile regression, which does not rely on the same distributional assumptions and captures variation across the distribution rather than the mean.
- Confirmatory step: cluster analysis validated with silhouette width (two clusters preferred, 1,234 and 1,075 individuals).

## What I found
At the median, all significant at 95% unless noted:
- Women's median unemployment duration was 18.6% longer than men's.
- Living in an urban area cut it by 15.7% compared with rural areas.
- Coming from a lower-middle-income household added 33.3%; upper-middle added 89.7% (p = 0.053).
- A household head with university education or above added 18.6%.
- The urban and parental-education effects were not captured by OLS at all and only appeared under quantile regression.

## Tools
R, using haven, dplyr, mice, car, performance, quantreg, cluster, ggplot2, corrplot, vcd and DescTools.

## Team
Group project, five authors, Cairo University Faculty of Economics and Political Science, supervised by Dr. Wafaa Ibrahim.

## Files
- `lfs_unemployment_analysis.R` - the full analysis: imports the two survey files, merges and cleans them, imputes income, runs OLS and its diagnostics, the quantile regression, and the cluster analysis.
- `project-report.pdf` - the written report.

## Reproducing it
The script reads `Egypt 2024-LFS HH-V1.sav` and `Egypt 2024-LFS IND-V1.sav` and writes `merged_data.csv`. The survey files are not included here; get them from the official Labor Force Survey release.
