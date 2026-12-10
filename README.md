# NZvitals — New Zealand macro-financial at-risk models

Quantile ("at-risk") models for New Zealand growth, inflation, and the fiscal
position, estimated over an 18-country peer panel, plus the output-gap charts and
the methodology write-up.

## What's in here

| Path | What it is |
|------|------------|
| `at_risk_modelling/` | The shipped model bundle: `R/` pipeline, frozen data caches (`data/cache/*.rds`), the Treasury fiscal inputs, and the generated `outputs/` (figures + tables). Self-contained. |
| `web_charts/` | Output-gap and potential-growth charts. Downloads the Stats NZ GDP / unemployment series **at run time** (needs internet). |
| `run_all.R` | Master control script — runs everything and regenerates every output (see below). |
| `make_coef_appendix.R` | Regenerates Appendix A (quantile-regression coefficient tables, with block-bootstrap significance) → `methodology_appendix_tables.tex`. |
| `fiscal_risk_attribution.R` | Fiscal risk attribution at the current origin (per-predictor level / risk / Shapley split) → `fiscal_risk_attribution.csv`. |
| `NZvitals_methodology.tex` / `.pdf` | The methodology document (Part I: the at-risk models; Part II: the output-gap construction; Appendix A: coefficient tables). |

## Run everything

From the repository root:

```sh
Rscript run_all.R
```

This re-runs all of the models on the **frozen data already in the repo** and
rewrites the committed outputs. Useful flags:

| Flag | Effect |
|------|--------|
| `--refresh` | **Data-update mode.** Runs only the fiscal (`--quick`) and inflation stages — the outputs that move when a new NZ vintage advances the origin. Skips the appendix, Shapley attribution, web charts and PDF. Point levels and probabilities update; the bootstrap bands do not. |
| `--quick` | Skip the fiscal bootstrap bands (fast). |
| `--no-web` | Skip the web charts (fully offline). |
| `--no-pdf` | Skip the LaTeX recompile. |

When a new NZ data vintage is released, the one-command update is:

```sh
Rscript run_all.R --refresh
```

The individual scripts can also be run on their own; the two root scripts
auto-locate the `at_risk_modelling/` bundle, so `Rscript make_coef_appendix.R`
and `Rscript fiscal_risk_attribution.R` work from a clean clone.

## Dependencies

R ≥ 4.3 and the following CRAN packages:

```r
install.packages(c("data.table", "quantreg", "fixest", "sn", "ggplot2", "readxl", "httr2"))
```

- **Core run (frozen data, offline):** `data.table`, `quantreg`, `fixest`, `sn`,
  `ggplot2`, `readxl`. These reproduce the at-risk numbers from the committed
  caches — no API key or internet required.
- **Web charts:** also needs `httr2` (downloads Stats NZ series live).
- **Refreshing the data vintage (optional):** `rdbnomics` and `globalmacrodata`
  are used only when pulling a *new* peer-panel vintage; not needed to reproduce
  the shipped results.
- **PDF:** a LaTeX distribution with `pdflatex` (e.g. TeX Live / MiKTeX).

## Updating the New Zealand data vintage

The models are a **frozen peer panel** where only New Zealand's forecast origin
advances. Updating that origin (new quarter/year of NZ actuals) is a separate,
documented step — see `at_risk_modelling/INSTRUCTIONS.md` (quarterly inflation /
growth) and `at_risk_modelling/FISCAL_INSTRUCTIONS.md` (fiscal). The Stats NZ API
key, if used, is read from the `Stats API` environment variable and is never
stored in the repo. After updating the origin rows, run `Rscript run_all.R --refresh`
to regenerate the probabilities (or the full `run_all.R` to also refresh the
bootstrap bands and the methodology artefacts).
