# 02_modeling.R
# Purpose: Fit baseline regression + XGBoost model to predict maternal mortality ratio (MMR),
# and compare complete-case vs simple-imputed predictors (optional).
#
# Inputs:
# data/wdi_panel.rds (from 01_pull_wdi.R)
# data/wdi_panel_imputed.rds (from 03_missingness_impute.R) [optional]
#
# Outputs:
# outputs/model_metrics.csv
# outputs/feature_importance_cc.csv (if complete-case run succeeds)
# outputs/feature_importance_imputed.csv (if imputed run succeeds)
# outputs/predictions_sample.csv
#
# Notes:
# - Outcome is WDI modeled estimate (SH.STA.MMRT). Treat results as predictive/associational, not causal.
# - Uses log(MMR) to stabilize variance.
# - Time-based split for out-of-sample evaluation.
# - Complete-case often fails with WDI due to structural missingness; script skips it gracefully.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(xgboost)
})

dir.create("outputs", showWarnings = FALSE)
dir.create("data", showWarnings = FALSE)

panel_path <- file.path("data", "wdi_panel.rds")
if (!file.exists(panel_path)) stop("Missing data/wdi_panel.rds. Run R/01_pull_wdi.R first.")
panel <- readRDS(panel_path)

panel_imp_path <- file.path("data", "wdi_panel_imputed.rds")
panel_imp <- if (file.exists(panel_imp_path)) readRDS(panel_imp_path) else NULL

# ---- Feature set (high coverage) ----
# NOTE: anc4 (SH.STA.ANV4.ZS) and contraceptive_prev_any (SP.DYN.CONU.ZS) often have near-total missingness in recent years,
# so we exclude them from modeling. Keep them for descriptive plots if you want.
features <- c(
  "skilled_birth",
  "physicians_per_1000",
  "health_exp_pc_usd",
  "adolescent_fertility_15_19",
  "hiv_prev_15_49",
  "female_sec_enroll_gross"
)

# ---- Helpers ----
rmse <- function(y, yhat) sqrt(mean((y - yhat)^2, na.rm = TRUE))
mae <- function(y, yhat) mean(abs(y - yhat), na.rm = TRUE)

fit_models <- function(df, dataset_label, split_year = 2016, complete_case = TRUE) {
  
  # Guard: NULL input
  if (is.null(df)) {
    message("fit_models(): df is NULL for ", dataset_label, " — skipping.")
    return(NULL)
  }
  
  # Build modeling frame
  needed <- c("iso2c", "country", "year", "mmr", "log_mmr", features)
  missing_cols <- setdiff(needed, names(df))
  if (length(missing_cols) > 0) {
    message("fit_models(): missing columns for ", dataset_label, ": ", paste(missing_cols, collapse = ", "), " — skipping.")
    return(NULL)
  }
  
  d <- df %>%
    dplyr::select(iso2c, country, year, mmr, log_mmr, dplyr::all_of(features)) %>%
    dplyr::filter(!is.na(log_mmr))
  
  if (nrow(d) == 0) {
    message("fit_models(): 0 rows after filtering non-missing log_mmr for ", dataset_label, " — skipping.")
    return(NULL)
  }
  
  train <- d %>% dplyr::filter(year <= split_year)
  test <- d %>% dplyr::filter(year > split_year)
  
  if (complete_case) {
    train <- tidyr::drop_na(train, dplyr::all_of(features))
    test <- tidyr::drop_na(test, dplyr::all_of(features))
  }
  
  # Guard: too few rows to estimate models
  if (nrow(train) < 50 || nrow(test) < 20) {
    message(
      "fit_models(): insufficient rows for ", dataset_label,
      " (train=", nrow(train), ", test=", nrow(test), ", complete_case=", complete_case, ") — skipping."
    )
    return(NULL)
  }
  
  # ---- OLS on log(MMR) ----
  formula_str <- paste("log_mmr ~", paste(features, collapse = " + "))
  lm_fit <- lm(as.formula(formula_str), data = train)
  
  pred_lm_log <- predict(lm_fit, newdata = test)
  pred_lm_mmr <- exp(pred_lm_log)
  
  lm_metrics <- tibble::tibble(
    dataset = dataset_label,
    model = "OLS_log(MMR)",
    n_train = nrow(train),
    n_test = nrow(test),
    rmse_log = rmse(test$log_mmr, pred_lm_log),
    mae_log = mae(test$log_mmr, pred_lm_log),
    rmse_mmr = rmse(test$mmr, pred_lm_mmr),
    mae_mmr = mae(test$mmr, pred_lm_mmr)
  )
  
  # ---- XGBoost on log(MMR) ----
  x_train <- as.matrix(train[, features])
  y_train <- train$log_mmr
  x_test <- as.matrix(test[, features])
  y_test <- test$log_mmr
  
  dtrain <- xgb.DMatrix(data = x_train, label = y_train)
  dtest <- xgb.DMatrix(data = x_test, label = y_test)
  
  params <- list(
    objective = "reg:squarederror",
    eval_metric = "rmse",
    max_depth = 5,
    eta = 0.08,
    subsample = 0.8,
    colsample_bytree = 0.8,
    min_child_weight = 1
  )
  
  set.seed(123)
  xgb_fit <- xgb.train(
    params = params,
    data = dtrain,
    nrounds = 800,
    evals = list(train = dtrain, test = dtest),
    early_stopping_rounds = 30,
    verbose = 0
  )
  
  pred_xgb_log <- predict(xgb_fit, dtest)
  pred_xgb_mmr <- exp(pred_xgb_log)
  
  xgb_metrics <- tibble::tibble(
    dataset = dataset_label,
    model = "XGBoost_log(MMR)",
    n_train = nrow(train),
    n_test = nrow(test),
    rmse_log = rmse(y_test, pred_xgb_log),
    mae_log = mae(y_test, pred_xgb_log),
    rmse_mmr = rmse(test$mmr, pred_xgb_mmr),
    mae_mmr = mae(test$mmr, pred_xgb_mmr)
  )
  
  imp <- xgb.importance(model = xgb_fit, feature_names = features)
  
  pred_out <- test %>%
    transmute(
      iso2c, country, year,
      mmr_actual = mmr,
      pred_lm = exp(pred_lm_log),
      pred_xgb = exp(pred_xgb_log)
    )
  
  list(
    metrics = dplyr::bind_rows(lm_metrics, xgb_metrics),
    importance = imp,
    predictions = pred_out
  )
}

# ---- Run models ----
split_year <- 2016

# Safe containers
metrics_all <- tibble::tibble()
preds_all   <- tibble::tibble()

# ---- Complete-case models ----
res_cc <- fit_models(panel, dataset_label = "complete_case", split_year = 2016, complete_case = TRUE)

if (!is.null(res_cc)) {
  readr::write_csv(res_cc$importance, file.path("outputs", "feature_importance_cc.csv"))
  metrics_all <- dplyr::bind_rows(metrics_all, res_cc$metrics)
  
  preds_all <- res_cc$predictions %>%
    dplyr::rename(mmr_pred_lm_cc = pred_lm, mmr_pred_xgb_cc = pred_xgb)
} else {
  message("Complete-case model skipped (insufficient usable rows).")
}

# ---- Imputed predictors models ----
if (!is.null(panel_imp)) {
  res_imp <- fit_models(panel_imp, dataset_label = "imputed_predictors", split_year = 2016, complete_case = FALSE)
  
  if (!is.null(res_imp)) {
    readr::write_csv(res_imp$importance, file.path("outputs", "feature_importance_imputed.csv"))
    metrics_all <- dplyr::bind_rows(metrics_all, res_imp$metrics)
    
    preds_imp <- res_imp$predictions %>%
      dplyr::select(iso2c, year, pred_lm, pred_xgb) %>%
      dplyr::rename(mmr_pred_lm_imp = pred_lm, mmr_pred_xgb_imp = pred_xgb)
    
    # If we don't have preds_all yet, start from imputed preds
    if (nrow(preds_all) == 0) {
      preds_all <- res_imp$predictions %>%
        dplyr::rename(mmr_pred_lm_imp = pred_lm, mmr_pred_xgb_imp = pred_xgb)
    } else {
      preds_all <- preds_all %>% dplyr::left_join(preds_imp, by = c("iso2c", "year"))
    }
  } else {
    message("Imputed model skipped (insufficient usable rows).")
  }
} else {
  message("Imputed dataset not found. Run R/03_missingness_impute.R first.")
}

# ---- Write outputs only if non-empty ----
if (nrow(metrics_all) > 0) readr::write_csv(metrics_all, file.path("outputs", "model_metrics.csv"))
if (nrow(preds_all) > 0)   readr::write_csv(preds_all, file.path("outputs", "predictions_sample.csv"))


message("Wrote outputs/model_metrics.csv")
message("Wrote outputs/predictions_sample.csv")
message("Wrote feature importance CSVs when available.")