# Data Taming — R Assignments

R and R Markdown assignments for a Data Taming course, covering data wrangling, exploratory data analysis, and logistic regression modelling using the tidyverse ecosystem.

> **Note:** Data files (CSV) are not included in this repository as they contain course-provided datasets.

## Assignments

### Assignment 1
**Cricket Performance Analysis** — EDA on England cricket player data (2000–2005).

- `a1_1917716_2.R` — R script version
- `a1_1917716_2.Rmd` — R Markdown report version

Topics: data import, tibble manipulation, filtering, gathering (long form), mutate, boxplots with ggplot2.

### Assignment 2
**Developer Debugging Analysis** — Analysis of software developer debugging data using Box-Cox transformation and linear regression.

- `a2_1917716_1.R` — Exploratory analysis and Box-Cox regression
- `a2_1917716_2.Rmd` — R Markdown report

Topics: data cleaning, fct_recode, BoxCoxTrans, confidence intervals, prediction intervals, back-transformation.

### Assignment 3
**Program Bug Prediction** — Logistic regression model to predict whether a programming team encounters a fatal bug.

- `a3_1917716_1.R` — Data preparation and model fitting
- `a3_1917716_2.Rmd` — Full report with model selection, ROC curve, and predictions

Topics: logistic regression (tidymodels), backward elimination, confusion matrix, ROC/AUC, interaction terms.

## Tech Stack

- R
- tidyverse (dplyr, ggplot2, tidyr, stringr, forcats)
- tidymodels (parsnip, yardstick, rsample)
- caret (BoxCoxTrans)
- inspectdf, moments, car
