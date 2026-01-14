# 01_pull_wdi.R
# Purpose: Pull World Bank WDI indicators for a maternal mortality portfolio project.
# Output: data/wdi_panel.rds and data/wdi_panel.csv
#
# Option A outcome:
#   Maternal mortality ratio (modeled estimate) => SH.STA.MMRT
#
# Core predictors (WDI codes):
#   Skilled birth attendance (%)               => SH.STA.BRTC.ZS
#   Antenatal care (4+ visits) (%)             => SH.STA.ANV4.ZS
#   Physicians per 1,000                       => SH.MED.PHYS.ZS
#   Hospital beds per 1,000                    => SH.MED.BEDS.ZS
#   Current health expenditure per capita (US$)=> SH.XPD.CHEX.PC.CD
#   Adolescent fertility rate (15–19)           => SP.ADO.TFRT
#   Contraceptive prevalence (any method)       => SP.DYN.CONU.ZS
#   HIV prevalence (15–49)                      => SH.DYN.AIDS.ZS
#   Female secondary enrollment (gross)         => SE.SEC.ENRR.FE
#
# Notes:
# - WDI series can be sparse for some indicators/years; we keep all and let modeling scripts decide.
# - Use "iso2c" + country name; optionally add regions/income groups via WDI::WDI_data if needed.

suppressPackageStartupMessages({
  library(WDI)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(stringr)
})

# ---- Configuration ----
start_year <- 2000
end_year   <- as.integer(format(Sys.Date(), "%Y"))

indicators <- c(
  mmr = "SH.STA.MMRT",
  skilled_birth = "SH.STA.BRTC.ZS",
  anc4 = "SH.STA.ANV4.ZS",
  physicians_per_1000 = "SH.MED.PHYS.ZS",
  beds_per_1000 = "SH.MED.BEDS.ZS",
  health_exp_pc_usd = "SH.XPD.CHEX.PC.CD",
  adolescent_fertility_15_19 = "SP.ADO.TFRT",
  contraceptive_prev_any = "SP.DYN.CONU.ZS",
  hiv_prev_15_49 = "SH.DYN.AIDS.ZS",
  female_sec_enroll_gross = "SE.SEC.ENRR.FE"
)

# ---- Pull data ----
message("Pulling WDI data from ", start_year, " to ", end_year, " ...")
raw <- WDI(
  country = "all",
  indicator = indicators,
  start = start_year,
  end = end_year,
  extra = TRUE,   # adds region/income/lending fields when available
  cache = NULL
)

# WDI returns aggregates like "World", "High income", etc. We remove aggregates:
panel <- raw %>%
  filter(region != "Aggregates") %>%
  rename(
    country = country,
    iso2c = iso2c,
    year = year
  ) %>%
  arrange(iso2c, year)

# Basic cleaning:
panel <- panel %>%
  mutate(
    # log transform helper (kept for convenience; modeling script chooses what to use)
    log_mmr = ifelse(!is.na(mmr) & mmr > 0, log(mmr), NA_real_)
  )

# Save
out_rds <- file.path("data", "wdi_panel.rds")
out_csv <- file.path("data", "wdi_panel.csv")
dir.create("data", showWarnings = FALSE)

saveRDS(panel, out_rds)
readr::write_csv(panel, out_csv, na = "")

message("Saved: ", out_rds)
message("Saved: ", out_csv)

# Quick sanity checks
message("Rows: ", nrow(panel))
message("Countries: ", dplyr::n_distinct(panel$iso2c))
message("Year range: ", min(panel$year, na.rm=TRUE), "–", max(panel$year, na.rm=TRUE))

