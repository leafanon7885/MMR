# 03_missingness_impute.R
# Purpose:
#   1) Produce missing-data diagnostics (summary tables + heatmap PNG)
#   2) Create a simple, transparent imputed dataset for modeling extensions
#
# Inputs:
#   data/wdi_panel.rds (from 01_pull_wdi.R)
#
# Outputs:
#   outputs/missingness_by_variable.csv
#   outputs/missingness_by_year_variable.csv
#   outputs/missingness_heatmap.png
#   data/wdi_panel_imputed.rds
#   data/wdi_panel_imputed.csv
#
# Notes:
# - This uses a *simple, explainable* imputation approach:
#     For each variable, impute missing values with the median within (region, year).
#     If still missing, use median within (year).
#     If still missing, use overall median.
# - This is appropriate for a portfolio demo; for research you'd consider MICE, model-based imputation, etc.

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(readr)
  library(ggplot2)
  library(stringr)
})

dir.create("outputs", showWarnings = FALSE)
dir.create("data", showWarnings = FALSE)

panel <- readRDS(file.path("data", "wdi_panel.rds"))

features <- c(
  "mmr",
  "skilled_birth",
  #"anc4",
  "physicians_per_1000",
  "beds_per_1000",
  "health_exp_pc_usd",
  "adolescent_fertility_15_19",
  #"contraceptive_prev_any",
  "hiv_prev_15_49",
  "female_sec_enroll_gross"
)

# ---- 1) Missingness summaries ----
miss_by_var <- panel %>%
  summarise(across(all_of(features), ~ mean(is.na(.x)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "missing_share") %>%
  mutate(missing_pct = round(100 * missing_share, 2)) %>%
  arrange(desc(missing_share))

readr::write_csv(miss_by_var, file.path("outputs", "missingness_by_variable.csv"))

# Missingness over time (percent missing by year and variable)
miss_by_year <- panel %>%
  group_by(year) %>%
  summarise(across(all_of(features), ~ mean(is.na(.x))), .groups = "drop") %>%
  pivot_longer(-year, names_to = "variable", values_to = "missing_share") %>%
  mutate(missing_pct = 100 * missing_share)

readr::write_csv(miss_by_year, file.path("outputs", "missingness_by_year_variable.csv"))

# ---- Heatmap (year x variable, percent missing across countries) ----
# Keep a reasonable year range for plot readability
year_min <- max(min(panel$year, na.rm = TRUE), 2000)
year_max <- max(panel$year, na.rm = TRUE)

heat_df <- miss_by_year %>%
  filter(year >= year_min, year <= year_max) %>%
  mutate(variable = factor(variable, levels = rev(unique(miss_by_var$variable))))

p <- ggplot(heat_df, aes(x = year, y = variable, fill = missing_pct)) +
  geom_tile() +
  scale_x_continuous(breaks = seq(year_min, year_max, by = 2)) +
  labs(
    title = "Missing data heatmap (WDI panel)",
    subtitle = "Percent missing across countries for each year and variable",
    x = NULL, y = NULL, fill = "% missing"
  ) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    panel.grid = element_blank()
  )

ggsave(
  filename = file.path("outputs", "missingness_heatmap.png"),
  plot = p,
  width = 12,
  height = 5.5,
  dpi = 160
)

# ---- 2) Simple median imputation ----
# Helper: impute one variable with hierarchical medians
impute_one <- function(df, var) {
  v <- df[[var]]

  # 1) median by (region, year)
  med_reg_year <- df %>%
    group_by(region, year) %>%
    summarise(med = median(.data[[var]], na.rm = TRUE), .groups = "drop")

  df1 <- df %>%
    left_join(med_reg_year, by = c("region","year")) %>%
    mutate(
      "{var}" := ifelse(is.na(.data[[var]]), med, .data[[var]])
    ) %>%
    select(-med)

  # 2) median by year
  med_year <- df1 %>%
    group_by(year) %>%
    summarise(med = median(.data[[var]], na.rm = TRUE), .groups = "drop")

  df2 <- df1 %>%
    left_join(med_year, by = "year") %>%
    mutate(
      "{var}" := ifelse(is.na(.data[[var]]), med, .data[[var]])
    ) %>%
    select(-med)

  # 3) overall median
  med_all <- median(df2[[var]], na.rm = TRUE)
  df2[[var]] <- ifelse(is.na(df2[[var]]), med_all, df2[[var]])

  df2
}

# Ensure region exists (01_pull_wdi uses extra=TRUE; should be present).
if (!"region" %in% names(panel)) {
  panel$region <- NA_character_
}

imputed <- panel
for (v in setdiff(features, "mmr")) {
  imputed <- impute_one(imputed, v)
}

# Recompute log_mmr if needed
imputed <- imputed %>%
  mutate(log_mmr = ifelse(!is.na(mmr) & mmr > 0, log(mmr), NA_real_))

saveRDS(imputed, file.path("data", "wdi_panel_imputed.rds"))
readr::write_csv(imputed, file.path("data", "wdi_panel_imputed.csv"), na = "")

message("Wrote outputs/missingness_by_variable.csv")
message("Wrote outputs/missingness_by_year_variable.csv")
message("Wrote outputs/missingness_heatmap.png")
message("Wrote data/wdi_panel_imputed.rds and data/wdi_panel_imputed.csv")

