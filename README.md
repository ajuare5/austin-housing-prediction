# Austin Housing Price Prediction

Ensemble machine learning models to predict residential housing prices in Austin, TX. Built as part of a prediction contest using a dataset of Austin-area homes with geographic, structural, and listing features.

[View Report](report.pdf)

## Team
- Arturo Juarez Jr.
- Keerti Rawat
- Nick Favoriti
- Satvik Shankar

## Methods
- **Random Forest** — primary ensemble model
- **Bagging (Bootstrap Aggregation)** — variance reduction
- **Linear Regression** — baseline
- Feature engineering: geographic proximity, structural attributes, textual listing data
- Cross-validation for model selection and hyperparameter tuning

## Key Results
- Ensemble methods significantly outperformed linear baseline
- Geographic features and square footage among top predictors
- Final model submitted to class prediction contest

## Repository Structure
```
├── Arturo_Prediction_Contest.Rmd       # Individual analysis and modeling (R Markdown)
├── Group_Prediction_Contest.R          # Group consolidated model
├── contest.ipynb                       # Python-based exploration
└── report.pdf                          # Final report
```

> **Note:** Dataset files (`austinhouses.csv`, `austinhouses_holdout.csv`) not included due to size.

## Technologies
- R (randomForest, rpart, caret, ggplot2), Python (scikit-learn, pandas)

## Course
Statistical Modeling (STA 380) — UT Austin McCombs School of Business, Summer 2025
