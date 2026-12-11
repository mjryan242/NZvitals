# ---------------------------------------------------------------------------
# config.R
# Central configuration: data version, country panel, variable map, the four
# at-risk model specifications, quantile grid and horizons. Everything the
# pipeline needs to be re-run on a new GMD release lives here.
# ---------------------------------------------------------------------------

# --- Data release (pin for reproducibility; bump to update) ----------------
GMD_VERSION <- "2026_09"

# --- Country panel: advanced + small-open-economy peers of NZ --------------
NZ_ISO <- "NZL"
PANEL_COUNTRIES <- c(
  "NZL", "AUS", "CAN", "NOR", "SWE", "DNK", "FIN", "GBR", "IRL",
  "CHE", "NLD", "USA", "ISL", "ISR", "KOR", "CHL", "AUT", "BEL"
)

# --- Raw GMD variables to download -----------------------------------------
# (confirmed against gmd(vars = TRUE) for version 2026_09)
RAW_VARS <- c(
  "rGDP", "nGDP",                # output (levels -> growth)
  "infl", "CPI",                 # prices
  "unemp",                       # labour slack
  "cbrate", "strate", "ltrate",  # policy / short / long rates
  "REER", "rHPI",                # external & housing (financial conditions)
  "M2", "M3",                    # broad money (credit proxy; GMD has no credit series)
  "CA_GDP",                      # current account
  "govdef_GDP", "govdebt_GDP",   # harmonized fiscal headline series (% GDP)
  "govrev_GDP", "govexp_GDP",    # for the fiscal balance
  "BankingCrisis", "SovDebtCrisis", "CurrencyCrisis"  # tail-event markers
)

# --- Sample window ----------------------------------------------------------
# GMD appends IMF/WEO PROJECTIONS (here through 2031); these must be kept out of
# the training sample. Training uses pairs whose outcome year (t+h) is actual,
# i.e. t + h <= LAST_ACTUAL_YEAR. The latest observed row is still used as the
# forecast origin to project forward.
LAST_ACTUAL_YEAR <- 2025L   # last year treated as actual for the 2026_09 release
SAMPLE_START     <- 1950L   # modern macro-financial regime; complete.cases trims further

# Separate cap for the NZ FORECAST ORIGIN only (not the training sample). When a
# manual override (data/nz_fiscal_latest.csv, see apply_fiscal_override) supplies
# newer NZ actuals than the cached GMD release, the driver bumps this so the NZ
# origin advances, while LAST_ACTUAL_YEAR still caps TRAINING at genuine actuals
# (peers remain on WEO projections past LAST_ACTUAL_YEAR). Defaults equal, so
# behaviour is unchanged unless an override is applied.
NZ_LAST_ACTUAL_YEAR <- LAST_ACTUAL_YEAR

# Optional manual override of NZ's latest annual figures, read by
# apply_fiscal_override() to advance the fiscal forecast origin ahead of GMD.
FISCAL_OVERRIDE_CSV <- file.path("data", "nz_fiscal_latest.csv")

# --- Quantile grid & forecast horizons (annual) ----------------------------
TAUS     <- c(0.05, 0.10, 0.25, 0.50, 0.75, 0.90, 0.95)
HORIZONS <- c(1L, 2L)
# Probabilities used to fit the smoothed skew-t density (ABG use the 4 outer).
SKEWT_FIT_PROBS <- c(0.05, 0.25, 0.75, 0.95)

# --- Estimator selection ----------------------------------------------------
PRIMARY_ESTIMATOR <- "canay"        # canay | dummy | mmqr
BOOT_R     <- 500L                  # block-bootstrap replications
BOOT_BLOCK <- 4L                    # block width (years)

# --- Model specifications ---------------------------------------------------
# Each model lists:
#   target     derived column whose h-ahead value is the dependent variable
#   agg        how the h-ahead target is aggregated ("mean" of t+1..t+h, or
#              "level" at t+h)
#   predictors derived columns measured at t (the conditioning set x_{i,t})
#   tail       direction of the "at-risk" tail ("lower" or "upper")
#   label      display label
# Derived columns are produced in build_panel.R.
MODELS <- list(
  growth = list(
    label = "Growth-at-Risk", unit = "real GDP growth, % p.a.",
    target = "g_rGDP", agg = "mean", tail = "lower",
    predictors = c("g_rGDP", "term_spread", "real_srate", "g_rHPI", "g_REER"),
    threshold = 0,   threshold_label = "P(growth < 0%)"
  ),
  inflation = list(
    label = "Inflation-at-Risk", unit = "CPI inflation, %",
    target = "infl", agg = "mean", tail = "upper",
    predictors = c("infl", "g_rGDP", "unemp", "g_REER", "real_M"),
    threshold = 3,   threshold_label = "P(inflation > 3%)"   # RBNZ target band top
  ),
  deficit = list(
    label = "Deficit-at-Risk", unit = "fiscal deficit, % GDP (+ = deficit)",
    target = "def_gdp", agg = "level", tail = "upper",
    predictors = c("def_gdp", "debt_gdp", "g_rGDP", "unemp", "infl", "ltrate"),
    # Goal: probability of running ANY deficit (deficit > 0% of GDP).
    threshold = 0,   threshold_label = "P(deficit > 0% GDP)"
  ),
  debt = list(
    label = "Debt-at-Risk", unit = "govt gross debt, % GDP",
    target = "debt_gdp", agg = "level", tail = "upper",
    predictors = c("debt_gdp", "def_gdp", "r_minus_g", "g_rGDP", "infl"),
    # Goal: probability of keeping gross debt BELOW 40% of GDP. The at-risk tail
    # stays upper (worst-case high debt), but the reported probability is the
    # lower-side P(debt < 40%), so prob_dir is set explicitly.
    threshold = 40,  prob_dir = "below", threshold_label = "P(debt < 40% GDP)"
  )
)

# --- Fiscal-balance TERM STRUCTURE -----------------------------------------
# A local-projection term structure of the fiscal balance: one quantile model
# per horizon h = 0..5, each conditioning only on information dated t. Target is
# the fiscal balance (+ = surplus); the at-risk tail is the lower tail (deficit
# risk) and we also report P(surplus) = P(balance > 0) at every horizon.
# At h = 0 the current balance is dropped from the predictors (otherwise the
# nowcast is a trivial identity); at h >= 1 it is kept as the persistence anchor.
FISCAL_TS <- list(
  label = "Fiscal balance (term structure)",
  unit = "fiscal balance, % GDP (+ = surplus)",
  target = "bal_gdp", agg = "level", tail = "lower", prob_dir = "above",
  threshold = 0, threshold_label = "P(surplus)",
  horizons = 0:5,
  predictors    = c("bal_gdp", "debt_gdp", "g_rGDP", "unemp", "infl", "ltrate"),
  predictors_h0 = c("debt_gdp", "g_rGDP", "unemp", "infl", "ltrate")
)

# ===========================================================================
# QUARTERLY track: Growth-at-Risk & Inflation-at-Risk (post-1980/1990)
# GMD is annual-only, so the quarterly models draw from DBnomics (rdbnomics):
# IMF/IFS for GDP/CPI/unemployment/rates and BIS for the credit / financial-
# conditions block that GMD lacks. Series codes confirmed against the DBnomics
# API. This is a parallel track; the annual models above are untouched.
# ===========================================================================

# ISO3 (used everywhere else) -> ISO2 (what IMF/IFS and BIS use on DBnomics)
QMD_ISO2 <- c(NZL="NZ", AUS="AU", CAN="CA", NOR="NO", SWE="SE", DNK="DK",
              FIN="FI", GBR="GB", IRL="IE", CHE="CH", NLD="NL", USA="US",
              ISL="IS", ISR="IL", KOR="KR", CHL="CL", AUT="AT", BEL="BE")

# Start as the full annual panel; trimmed to clean quarterly coverage at build
# (see qmd_coverage()).
PANEL_COUNTRIES_Q <- names(QMD_ISO2)

# Quarterly horizons (in QUARTERS): 1 quarter, 1 year, 2 years.
HORIZONS_Q <- c(1L, 4L, 8L)

# Modern-regime sample starts (year): GaR from 1980, IaR from 1990 (RBNZ Act
# 1989 / first inflation target 1990). NB IFS real GDP for NZ begins 1987Q2, so
# NZ's effective GaR start is ~1987 unless extended from a national source.
SAMPLE_START_Q <- list(growth_q = 1980L, inflation_q = 1990L)

# Series map: each entry is one source series pulled per country from DBnomics.
#   kind = "ifs"  -> IMF/IFS, mask "Q.<ISO2>.<indicator>"
#   kind = "bis"  -> BIS, named dimensions; country goes in `country_dim`.
# `monthly_agg` pulls a monthly series and averages to quarterly.
# `select = "index"` keeps the price INDEX series when BIS returns both an index
# and a ready-made YoY-change series (WS_SPP).
#   kind = "global" -> a single world series pulled once (by `id`) and broadcast
# to every country (same value at each quarter); e.g. the world oil price.
QMD_SERIES <- list(
  rgdp         = list(kind="ifs", provider="IMF", dataset="IFS", indicator="NGDP_R_SA_XDC"),
  ngdp         = list(kind="ifs", provider="IMF", dataset="IFS", indicator="NGDP_SA_XDC"),
  cpi          = list(kind="ifs", provider="IMF", dataset="IFS", indicator="PCPI_IX"),
  unemp        = list(kind="ifs", provider="IMF", dataset="IFS", indicator="LUR_PT"),
  ltrate       = list(kind="ifs", provider="IMF", dataset="IFS", indicator="FIGB_PA"),
  strate       = list(kind="ifs", provider="IMF", dataset="IFS", indicator="FITB_PA"),
  credit_gap   = list(kind="bis", provider="BIS", dataset="WS_CREDIT_GAP",
                      country_dim="BORROWERS_CTY",
                      dims=list(FREQ="Q", CG_DTYPE="C", TC_BORROWERS="P", TC_LENDERS="A")),
  credit_ratio = list(kind="bis", provider="BIS", dataset="WS_CREDIT_GAP",
                      country_dim="BORROWERS_CTY",
                      dims=list(FREQ="Q", CG_DTYPE="A", TC_BORROWERS="P", TC_LENDERS="A")),
  hpi_r        = list(kind="bis", provider="BIS", dataset="WS_SPP",
                      country_dim="REF_AREA", select="index",
                      dims=list(FREQ="Q", VALUE="R")),
  reer         = list(kind="bis", provider="BIS", dataset="WS_EER",
                      country_dim="REF_AREA", monthly_agg="mean",
                      dims=list(FREQ="M", EER_TYPE="R", EER_BASKET="N")),
  policy       = list(kind="bis", provider="BIS", dataset="WS_CBPOL",
                      country_dim="REF_AREA", monthly_agg="mean",
                      dims=list(FREQ="M")),
  # World Brent crude, USD/bbl, quarterly (IMF Primary Commodity Prices). One
  # global series broadcast to all countries; build_panel_q derives oil_infl_q.
  oil          = list(kind="global", provider="IMF", dataset="PCPS",
                      id="IMF/PCPS/Q.W00.POILBRE.USD")
)

# Quarterly model specs (mirror the MODELS shape so run_model_spec/backtest
# consume them directly). Predictors are derived columns from build_panel_q.R.
# Lean GaR (financial-conditions focused) / richer IaR (expectations + slack).
MODELS_Q <- list(
  growth_q = list(
    label = "Growth-at-Risk (quarterly)", unit = "real GDP growth, % ann.",
    target = "g_rGDP_q", agg = "mean", tail = "lower",
    # Lean financial-conditions block. (World oil-price inflation was tested as a
    # 7th predictor: the coefficient had the right sign/tail shape in-sample, but
    # it worsened out-of-sample skill at 1q and 2y — the credit/house-price block
    # already carries the downside signal — so GaR stays lean. Oil is kept in IaR.)
    predictors = c("g_rGDP_q", "credit_gap", "d_credit_ratio",
                   "g_rHPI_q", "term_spread", "real_srate"),
    threshold = 0, threshold_label = "P(growth < 0%)",
    sample_start = SAMPLE_START_Q$growth_q
  ),
  inflation_q = list(
    # v1 macro predictors + world oil-price inflation (common series, homogeneous
    # pass-through). Inflation expectations (RBNZ 2-yr) and ULC growth remain a
    # planned enrichment (need 2-3 more DBnomics series confirmed/broadcast).
    label = "Inflation-at-Risk (quarterly)", unit = "CPI inflation, % ann.",
    # agg = "level": the h-ahead target is annual CPI inflation in the ENDPOINT
    # quarter t+h (not a window mean), so each probability is P(inflation misses
    # the band in that quarter). h=1 is unchanged by this. output_gap enters
    # LAGGED one quarter (output_gap_l1) so the origin can advance past the latest
    # GDP release. (growth_q keeps agg = "mean" and the contemporaneous gap.)
    target = "infl_q", agg = "level", tail = "upper",
    predictors = c("infl_q", "output_gap_l1", "g_reer_q", "real_srate",
                   "oil_infl_q"),
    threshold = 3, threshold_label = "P(inflation > 3%)",
    # RBNZ target band: report the probability of breaching EITHER edge of 1-3%
    # (below = undershoot, above = overshoot), plus the total out-of-band prob.
    band = c(lo = 1, hi = 3),
    sample_start = SAMPLE_START_Q$inflation_q
  )
)

# --- Paths ------------------------------------------------------------------
PATHS <- list(
  cache   = file.path("data", "cache"),
  figures = file.path("outputs", "figures"),
  tables  = file.path("outputs", "tables")
)
