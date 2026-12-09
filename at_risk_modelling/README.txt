NZ AT-RISK MODELS — standalone bundle
=====================================

Two self-contained at-risk pipelines in one folder. Nothing is downloaded for a
run and no API keys are needed; the model coefficients are frozen on cached
samples (data/cache/). You supply the latest published figures and re-run.

  * INFLATION-AT-RISK  -> read INSTRUCTIONS.md         (quarterly; chart below)
  * FISCAL-AT-RISK     -> read FISCAL_INSTRUCTIONS.md  (annual; P(OBEGAL>0 surplus)
                          and P(Core Crown Net Debt < 40%))

SETUP (once), in R:
  install.packages(c("data.table","ggplot2","quantreg","fixest","sn","readxl"))

FISCAL quick version (run from this at_risk_modelling folder):
  1. Keep R/data/deficit_data.csv (OBEGAL) and data/treasury_fiscal_numbers.csv
     (CCND) current; edit data/nz_fiscal_latest.csv for a new forecast origin.
  2. Rscript R/fiscal_deficit_debt_risk_nz.R
       -> outputs/figures/nz_fiscal_deficit_debt_risk.png
  See FISCAL_INSTRUCTIONS.md for the bridges and the GMD-scale derivation.

-------------------------------------------------------------------------------
INFLATION-AT-RISK — read INSTRUCTIONS.md for the full quarterly routine.
Quick version:

SETUP (once):
  install R 4.5+ and run, in R:
  install.packages(c("data.table","ggplot2","quantreg","fixest","sn","readxl"))

EACH QUARTER (run from this at_risk_modelling folder):
  1. Download fresh RBNZ B2 (hb2ir.xlsx), RBNZ real-TWI (twi.xlsx) and FRED WTI
     (wti_oil.csv) into  data/raw/  (overwrite the old files).
  2. Rscript R/update_nz_latest_market.R
       -> prints the market rows (strate, policy, ltrate, reer, oil) to paste.
  3. Paste the new row(s) into  data/nz_latest.csv  and add rgdp, cpi, unemp
     from Stats NZ (leave credit_gap, credit_ratio, hpi_r blank).
  4. Rscript R/inflation_at_risk_web_nz.R
       -> writes the chart to  outputs/figures/nz_inflation_at_risk_web.png

WHAT YOU EDIT:  data/nz_latest.csv  (one new row per quarter).
WHAT YOU DON'T TOUCH:  R/ pipeline files and data/cache/ (the frozen model).

The model coefficients are frozen on data/cache/qmd_2026-11-08.rds; nothing is
downloaded automatically and no API keys are needed. You only supply the latest
published figures as the forecast origin.
