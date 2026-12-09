# Fiscal-at-Risk — standalone bundle (RA guide)

This folder is **self-contained**: all the code, the frozen model cache, the
forecast-origin override and the Treasury source files needed to refresh the NZ
fiscal at-risk chart. Run one command; keep a few CSVs current.

The model reports two 1-to-4-year-ahead probabilities for New Zealand:

- **P(Total Crown OBEGAL > 0%)** — probability of an *operating surplus* (deficit panel).
- **P(Core Crown Net Debt < 40%)** — probability net debt is below 40% of GDP (debt panel).

Both are **Treasury measures that are NOT in the GMD peer panel**. The panel only
carries GMD's harmonised general-government **balance** (`govdef_GDP`) and **gross
debt** (`govdebt_GDP`), so the model forecasts those and maps each forecast to the
Treasury measure through a **bridge** fitted on the historical overlap:

| Panel | Reported goal | Bridge (fit automatically each run) | Treasury source file |
|---|---|---|---|
| Deficit | P(Total Crown OBEGAL > 0%) | `OBEGAL = a + b·govdef` | `R/data/deficit_data.csv` → column **"Total Crown OBEGAL"** |
| Debt | P(Core Crown Net Debt < 40%) | `CCND = a + b·gross` | `data/treasury_fiscal_numbers.csv` → column **"Core Crown Net Debt"** |

You do **not** fit the bridges — the script does, every run, and prints them. The
model coefficients are **frozen** on the cached GMD peer panel
(`data/cache/gmd_2026_09.rds`); nothing is downloaded for the run and no API key is
used. You just keep the data current and re-run.

---

## Folder contents (fiscal)

```
at_risk_modelling/
  R/
    fiscal_deficit_debt_risk_nz.R   <- draws the chart + probabilities (run this)
    update_nz_fiscal_latest.R       <- optional macro helper (needs internet)
    statsnz_download.R              <- used by the helper
    config.R  data_load.R  build_panel.R
    estimate_qr.R  fit_skewt.R  forecast.R  plots.R   <- model pipeline (don't edit)
    data/deficit_data.csv           <- Treasury OBEGAL source (keep current)
  data/
    nz_fiscal_latest.csv            <- forecast-origin override (you edit)
    treasury_fiscal_numbers.csv     <- Treasury CCND source (keep current)
    cache/gmd_2026_09.rds           <- frozen model sample (don't edit)
  outputs/
    figures/nz_fiscal_deficit_debt_risk.png / .svg   <- the chart (created on run)
    tables/ nz_fiscal_deficit_debt_risk.csv          <- the numbers behind it
  FISCAL_INSTRUCTIONS.md  (this file)
```

> This folder also holds the separate **Inflation-at-Risk** bundle (see
> `INSTRUCTIONS.md`). The two share the pipeline files `config.R`, `estimate_qr.R`,
> `fit_skewt.R`, `forecast.R`; don't edit those.

---

## Setup (once)

Install R 4.5+ and, in R:

```r
install.packages(c("data.table","ggplot2","quantreg","fixest","sn"))
```

## Run it

From this `at_risk_modelling` folder:

```powershell
Rscript R/fiscal_deficit_debt_risk_nz.R
```

(Add `--quick` to skip the bootstrap bands for a faster run.) It prints the forecast
origin, the NZ inputs it used, **both bridges**, and the probabilities, and writes:

- `outputs/figures/nz_fiscal_deficit_debt_risk.png` (+ `.svg`) — the chart;
- `outputs/tables/nz_fiscal_deficit_debt_risk.csv` — medians & 95% at-risk levels (in
  the reported Treasury measure), bands, probabilities, and the GMD-scale thresholds;
- `outputs/tables/nz_fiscal_risk_origin_inputs.csv` — the NZ inputs at the origin.

---

## What to keep current

1. **`R/data/deficit_data.csv`** — Treasury surplus/deficit measures (% of GDP). The
   model reads the **Total Crown OBEGAL** column. Refresh with each Treasury release;
   keep the two header rows and the column name exactly.
2. **`data/treasury_fiscal_numbers.csv`** — Treasury debt measures (% of GDP). The
   model reads the **Core Crown Net Debt** column. Same.
3. **`data/nz_fiscal_latest.csv`** — the override that advances the forecast origin.

Values in the two Treasury files are **fractions of GDP** (e.g. `0.408` = 40.8%); the
model multiplies by 100. Leave them as fractions.

---

## The override: `data/nz_fiscal_latest.csv`

One row per year; all seven columns must be filled before the origin advances.

| Column | What it is (GMD scale) | How to get it | Source |
|---|---|---|---|
| `year` | fiscal/forecast year | e.g. `2026` | — |
| `govdef_GDP` | general-govt **balance**, % GDP (**− = deficit**) | derive from OBEGAL (below) | bridge / GMD |
| `govdebt_GDP` | general-govt **gross debt**, % GDP | derive from CCND (below) | bridge / GMD |
| `rGDP` | **real GDP** (chain-volume level) | helper or by hand | Stats NZ |
| `nGDP` | **nominal GDP** (level) | helper or by hand | Stats NZ |
| `unemp` | **unemployment rate**, annual avg, % | helper or by hand | Stats NZ (HLFS) |
| `infl` | **CPI inflation**, annual, % | helper or by hand | Stats NZ |
| `ltrate` | **10-year govt bond yield**, annual avg, % | by hand | RBNZ |

> **`govdef_GDP`/`govdebt_GDP` are GMD-scale, not Treasury-scale.** When advancing
> ahead of GMD, derive them from the Treasury actuals through the bridges the script
> prints each run:
> - `govdef_GDP  = (OBEGAL − a_obegal) / b_obegal`   (carries **− = deficit**)
> - `govdebt_GDP = (CCND   − a_ccnd)   / b_ccnd`
>
> (If a GMD release already covers the year, use its `govdef_GDP`/`govdebt_GDP`
> directly and skip the derivation.)

### ⚠ Current state: the 2026 origin is on a *year-ended-June* basis

Calendar 2026 is not yet complete in Stats NZ (GDP only to the June-2026 quarter), so
the 2026 origin was advanced early using **year-ended-June** macro to match Treasury's
June fiscal year. In the file right now:

- **2025 and 2026** `rGDP`/`nGDP`/`unemp`/`infl` are **year-ended-June** values
  (entered by hand).
- **2023 and 2024** stay calendar (they are in the training sample; leave them).
- 2026 `govdef_GDP` (−2.71) and `govdebt_GDP` (53.85) were derived from the actual
  2026 OBEGAL (−2.36%) and CCND (40.9%); `ltrate` 2026 = 4.8% (RBNZ).

A **`period_basis`** column records each row's basis (`calendar` or `june_year`).
It is metadata only (the model ignores it) and lets the helper protect non-calendar
rows. The bridge joins Treasury actuals to GMD by **year label**, and training is
calendar-year growth, so a June-year origin is a deliberate, minor basis mismatch —
acceptable for the single origin year, not something to spread across the file.

> The macro helper `R/update_nz_fiscal_latest.R` (optional; needs internet) fills
> `rGDP`/`nGDP`/`unemp`/`infl` for **complete calendar years**. It now **self-guards**:
> with any `june_year` row present, `--write` refuses to overwrite the live file (its
> figures are calendar-year and would mix bases) and instead writes a
> `data/nz_fiscal_latest_candidate.csv` for you to merge by hand. `--candidate` writes
> that file without touching the live one; `--write --force` overrides the guard (only
> once you are back on a completed calendar-year origin).

---

## Each-year checklist

1. Refresh `R/data/deficit_data.csv` (OBEGAL) and `data/treasury_fiscal_numbers.csv`
   (CCND) when Treasury publishes a new year.
2. Macro — for a completed calendar year, `Rscript R/update_nz_fiscal_latest.R
   --write`. To advance mid-year, enter year-ended-June macro by hand and mark those
   rows `june_year`; the helper then refuses a plain `--write` and writes a
   `_candidate.csv` instead.
3. `ltrate` — enter the RBNZ 10-year yield for the new year.
4. `govdef_GDP`, `govdebt_GDP` — derive from the year's OBEGAL/CCND via the printed
   bridges, or take them from a new GMD release.
5. `Rscript R/fiscal_deficit_debt_risk_nz.R` → check the printed origin is the new
   year, the bridges look sensible, and the probabilities are plausible.
6. Send on `outputs/figures/nz_fiscal_deficit_debt_risk.png`.

**Which files you edit vs. which are protected**
- ✔ **Editable (data):** `R/data/deficit_data.csv`, `data/treasury_fiscal_numbers.csv`,
  `data/nz_fiscal_latest.csv` (the override, incl. `period_basis`).
- ✘ **Protected (code & frozen model):** everything under `R/` *except* `R/data/`, and
  all of `data/cache/`.

**Do / don't**
- ✔ Keep the two Treasury source files and their column headers intact.
- ✔ Enter `govdef_GDP` with its sign (deficit = negative), on the GMD scale.
- ✔ Mark mid-year rows `june_year` in `period_basis`; keep completed calendar rows `calendar`.
- ✘ Don't delete the pre-filled earlier years (they anchor the GDP splice and the
  bridge overlap).
