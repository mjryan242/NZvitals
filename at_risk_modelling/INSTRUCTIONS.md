# Inflation-at-Risk — standalone bundle (RA guide)

This folder is **self-contained**: all the code, the frozen model cache, the
forecast-origin data and the raw market-data sources needed to refresh the NZ
Inflation-at-Risk chart. You run two commands each quarter; you edit one CSV.

The model's coefficients are **frozen** on a cached historical sample
(`data/cache/qmd_*.rds`) — you are *not* re-estimating anything and nothing is
downloaded automatically. You just supply the latest published data as the new
forecast origin, and the chart is redrawn.

---

## Folder contents

```
at_risk_modelling/
  R/
    inflation_at_risk_web_nz.R   <- draws the chart (run this)
    update_nz_latest_market.R    <- builds the market columns (run this)
    config.R  data_load_q.R  build_panel_q.R
    estimate_qr.R  fit_skewt.R  forecast.R  nowcast_nz_q.R   <- model pipeline (don't edit)
  data/
    nz_latest.csv                <- THE FILE YOU EDIT (forecast origin)
    cache/qmd_2026-11-08.rds      <- frozen model sample (don't edit)
    raw/   hb2ir.xlsx  twi.xlsx  wti_oil.csv   <- market source files (replace each quarter)
  outputs/
    figures/nz_inflation_at_risk_web.png / .svg   <- the chart (created on run)
    tables/ nz_inflation_at_risk_web.csv          <- the numbers behind it
  INSTRUCTIONS.md  (this file)
```

## One-time setup

Install R (4.5+) and these packages once:

```r
install.packages(c("data.table","ggplot2","quantreg","fixest","sn","readxl"))
```

Run all commands below **from the `at_risk_modelling` folder**. (The scripts find
the folder automatically, so it's fine to run from anywhere inside it.)

---

## The file you edit: `data/nz_latest.csv`

One row per quarter, oldest at the top. Each quarter add **one new row**. Columns:

| Column | What it is | Source | How to enter |
|---|---|---|---|
| `year`, `quarter` | the quarter | — | e.g. `2026`, `3` |
| `rgdp` | Real GDP, chain volume, seasonally adjusted ($m) | **Stats NZ** GDP release | level, continue same series |
| `cpi` | Consumers Price Index, all groups (index) | **Stats NZ** CPI release | index number |
| `unemp` | Unemployment rate, seasonally adjusted (%) | **Stats NZ** Labour market (HLFS) | percent, as-is |
| `strate` | 90-day bank bill yield (%) | RBNZ (helper) | from helper |
| `policy` | Official Cash Rate / OCR (%) | RBNZ (helper) | from helper |
| `ltrate` | 10-year govt bond yield (%) | RBNZ (helper) | from helper |
| `reer` | Real exchange rate (real TWI) | RBNZ (helper) | from helper (auto-spliced) |
| `credit_gap`, `credit_ratio`, `hpi_r` | BIS series, not used here | — | **leave blank** |
| `oil` | world oil price (USD/bbl) | FRED WTI (helper) | from helper (auto-spliced) |

**Essential columns:** `rgdp, cpi, unemp, strate, reer, oil`. `policy`/`ltrate` are
filled by the helper too (they feed a companion model, not this chart). Always
leave `credit_gap`, `credit_ratio`, `hpi_r` blank.

---

## Part A — three numbers by hand (Stats NZ, <https://www.stats.govt.nz>)

1. **`rgdp`** — "Gross domestic product": real (chain volume), seasonally adjusted,
   production measure GDP(P), $ million. Enter the level.
2. **`cpi`** — "Consumers price index": All groups CPI index number (quarterly).
3. **`unemp`** — "Labour market statistics (HLFS)": seasonally adjusted unemployment
   rate (%).

> **Scale rule:** `rgdp` and `cpi` are level/index series that the model
> chain-links, so the base year need not match anything — **but keep each column on
> one consistent series** (same GDP measure, same CPI index) all the way down. Just
> continue the series already in the file.

**Timing:** CPI/unemployment come ~3–5 weeks after quarter-end, GDP ~2.5 months.
It's fine to add the new row with `rgdp` blank until GDP is out, then fill it and
re-run.

---

## Part B — market columns (helper does it)

### B1. Refresh the three source files in `data/raw/` (overwrite the old ones)

| Save as | Source | Series |
|---|---|---|
| `data/raw/hb2ir.xlsx` | RBNZ table **B2 "Wholesale interest rates"** (daily), sheet `Data` | OCR `INM.MP1.N.nae` (col 2), 90-day bank bill `INM.MB03.NZZF` (col 8), 10-yr govt bond `INM.MG110.NZZCF` (col 12) |
| `data/raw/twi.xlsx` | RBNZ exchange-rate table (daily), sheet `Data` | Real TWI `EXRT.MR41.NZB17` (col 3) |
| `data/raw/wti_oil.csv` | FRED series **DCOILWTICO** (fred.stlouisfed.org → Download → CSV) | daily WTI spot, USD/bbl; keep columns `observation_date, DCOILWTICO` |

Keep the same workbook layout each quarter — the helper reads those fixed columns.

### B2. Run the helper

```
Rscript R/update_nz_latest_market.R
```

It prints:
- an **overlap check** — its `reer`/`oil` for the last filled quarters must match the
  file (confirms the splice is aligned);
- **new quarters to add**, with `n` = months of data in the quarter. **`n` must be 3**
  (a finished quarter); if `n < 3` the quarter isn't complete — don't paste it;
- **paste-ready rows** with the market columns filled and `rgdp,cpi,unemp` blank.

### B3. Paste into `data/nz_latest.csv`

Add the paste-ready row(s) for any complete quarter, then fill `rgdp`, `cpi`, `unemp`
from Part A. Leave `credit_gap`, `credit_ratio`, `hpi_r` blank. Don't hand-compute
`reer`/`oil` — the helper splices them onto the existing scale; manual values would
be on the wrong scale.

---

## Part C — redraw the chart

```
Rscript R/inflation_at_risk_web_nz.R
```

Writes `outputs/figures/nz_inflation_at_risk_web.png` (and `.svg`) and
`outputs/tables/nz_inflation_at_risk_web.csv`. It prints the probabilities for the
1-quarter / 1-year / 2-year horizons — sanity-check them, then send on the PNG.

> **What the horizons mean.** Each probability is for **annual CPI inflation in the
> single endpoint quarter *t+h*** (the model target is `agg="level"`), not an average
> over the window. The chart and CSV label them accordingly ("4 qtrs ahead", "8 qtrs
> ahead"); the CSV `target_quarter` is that forecast quarter. Note `output_gap`
> enters the model **lagged one quarter** (`output_gap_l1`), which lets the origin
> advance one quarter past the latest GDP release.
>
> **Substitute market series.** `reer` is trained on the **BIS real effective exchange
> rate** and `oil` on **Brent**, but the quarterly updates come from the **RBNZ real
> TWI** and **FRED WTI**. The helper chain-splices each by a single ratio at the latest
> overlap, so only the **level** matches at the join — relative moves of the substitute
> can diverge from the trained series. The helper warns if the recent level ratio
> drifts; treat a drift warning as a reason to check recent quarters carefully.

---

## Each-quarter checklist

1. Download fresh `hb2ir.xlsx`, `twi.xlsx`, `wti_oil.csv` into `data/raw/`.
2. `Rscript R/update_nz_latest_market.R` → overlap check matches, `n = 3`.
3. Paste the new row(s) into `data/nz_latest.csv`.
4. Fill `rgdp`, `cpi`, `unemp` from Stats NZ (leave `rgdp` blank if GDP not out yet).
5. Leave `credit_gap`, `credit_ratio`, `hpi_r` blank.
6. `Rscript R/inflation_at_risk_web_nz.R` → check the printed probabilities.
7. Send on `outputs/figures/nz_inflation_at_risk_web.png`.
