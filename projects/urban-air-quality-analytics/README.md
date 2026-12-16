# Urban Air Quality Analytics: PM2.5 and Dew Point in Beijing

> Academic project contribution by Fatima Shueb Khan — Group 18  
> Tools: R and RStudio

## Overview
This project investigates the relationship between fine particulate matter (PM2.5) and dew point (DEWP) in hourly Beijing air-quality observations. The analysis explores the overall association, the estimated change in PM2.5 associated with a one-degree change in dew point, seasonal differences, and whether a linear model adequately describes the relationship.

## Research questions
1. Is dew point significantly associated with PM2.5?
2. How does the fitted PM2.5 value change for a one-degree increase in dew point?
3. Does the association differ across winter, spring, summer and autumn?
4. Does a quadratic or cubic model provide evidence of curvature beyond a linear fit?

## Methods documented in the R analysis
- Descriptive summaries for PM2.5 and dew point.
- Pearson and Spearman correlation tests.
- Simple linear regression and confidence intervals.
- Season-specific regressions and a DEWP-by-season interaction test.
- Linear, quadratic and cubic model comparisons.
- Binned summaries and residual-spread checks.
- Visualisations of the overall relationship, seasonal slopes and binned means.

## Additional analysis
The original analysis script also derives relative humidity (RH) from air temperature and dew point using the Magnus formula. It compares simple DEWP and RH models, examines a quadratic RH relationship, and checks whether the RH association varies by season.

## Data
The analysis expects a cleaned data frame named `clean_data`, created by the project's separate data-cleaning workflow. The raw dataset is not included in this repository. See [data/README.md](data/README.md) for data provenance and handling notes.

## Running the analysis
1. Open the R project or working directory in RStudio.
2. Run the approved data-cleaning workflow so that `clean_data` exists.
3. Run the Objective 1 analysis script.
4. Review the printed model summaries and generated figures.
5. CSV summary outputs are written to the current working directory.

The analysis script stops with an explanatory message if `clean_data` has not been created.

## Repository contents
- `R/` — project analysis scripts (to be added after source and sharing checks).
- `data/README.md` — dataset description; no raw data is redistributed here.
- `reports/` — optional report material, subject to coursework and group-sharing permissions.
- `figures/` — exported figures may be added after checking that they are suitable for public release.

## Scope and interpretation
This is an observational analysis. Correlation and regression describe associations in the available data; they do not establish that dew point causes changes in PM2.5. Model fit and statistical significance should be interpreted alongside data quality, omitted variables and the limits of the chosen models.

## Academic integrity and attribution
This repository is a portfolio record of the author's own documented contribution to a group coursework project. Coursework restrictions and group permissions take precedence over public sharing. Any shared data, report extracts, figures or code must comply with the dataset licence, university rules and the group's agreement.

## Author
Fatima Shueb Khan  
Computer Science (Artificial Intelligence) student — Asia Pacific University, Malaysia
