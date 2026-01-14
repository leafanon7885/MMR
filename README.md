# Maternal Mortality (WDI) — Portfolio Project

This repo is a simple, reliable country-year panel project you can use in job applications.
It pulls **World Bank WDI** indicators for maternal mortality and drivers, fits a baseline model,
and provides a minimal **Shiny dashboard**.

## 1) Install packages (R)

```r
install.packages(c(
  "WDI","dplyr","tidyr","readr","stringr",
  "broom","ggplot2","Matrix","xgboost",
  "shiny","scales"
))
```

## 2) Run the pipeline

From the project folder:

```r
source("R/01_pull_wdi.R")
source("R/02_modeling.R")
shiny::runApp("shiny_app")
```

## Outputs

- `data/wdi_panel.rds` / `data/wdi_panel.csv` — merged panel (country-year)
- `outputs/model_metrics.csv` — RMSE/MAE on a time-based split
- `outputs/feature_importance.csv` — XGBoost importance
- `outputs/predictions_sample.csv` — actual vs predicted MMR for dashboard

## Notes to include in your portfolio write-up

- Outcome `SH.STA.MMRT` is a **modeled estimate**; treat the work as **predictive/associational**, not causal.
- The dataset is sparse for some indicators (ANC4, beds); handle missingness explicitly.
- Consider a “balanced” subset (complete-case) vs a “wide coverage” subset with imputation as an extension.


## 3) Missingness + simple imputation (optional but recommended)

```r
source("R/03_missingness_impute.R")
```

This generates:
- `outputs/missingness_heatmap.png`
- missingness summary CSVs
- `data/wdi_panel_imputed.*` (median-imputed predictors; outcome is unchanged)


## 4) Compare complete-case vs imputed predictors (recommended)

After running `R/03_missingness_impute.R`, re-run:

```r
source("R/02_modeling.R")
```

This will write:
- `outputs/model_metrics.csv` with rows for both **complete-case** and **imputed predictors**
- `outputs/predictions_sample.csv` with columns:
  - `mmr_pred_lm_cc`, `mmr_pred_xgb_cc`
  - `mmr_pred_lm_imp`, `mmr_pred_xgb_imp` (if imputed data exists)
- Separate importance files:
  - `outputs/feature_importance_cc.csv`
  - `outputs/feature_importance_imputed.csv`
