NZ web charts - self-contained bundle
=====================================

Everything needed to build the two web charts is in this folder. Copy the
folder anywhere and run it; it reads and writes only inside the folder.

Files
-----
  run_web_charts.R   The script (run this).
  bnf_fcns.R         Beveridge-Nelson filter, sourced by the script.
  README.txt         This file.

Created at run time (inside this folder):
  data/cache/statsnz/   Downloaded Stats NZ CSV/ZIP releases (cached).
  data/cache/statsnz/_source_manifest.csv
                        Which release each series came from this run: series,
                        Series_reference, release URL, cached file, timestamp,
                        bytes and md5. Lets you audit a warm (cache-hit) run and
                        pin a known vintage for a deliberate offline re-run.
  outputs/figures/      Charts: SVG (vector) + PNG (high-res).
  outputs/tables/       The underlying numbers as CSV.

What it produces
----------------
  outputs/figures/nz_output_gap_web.svg / .png
  outputs/tables/nz_output_gap_web.csv
      New Zealand output gap: BN gap on current GDP (thin grey) blended at the
      recent end to an unemployment-implied, revision-robust gap (bold red).

  outputs/figures/nz_potential_growth_web.svg / .png
  outputs/tables/nz_potential_growth_web.csv
      Potential GDP growth: annual-average % change in BN potential output,
      complete calendar years only.

Requirements
------------
  R (4.x) with three packages. Install them once:
      install.packages(c("httr2", "data.table", "ggplot2"))
  Internet access the first time (to download the Stats NZ release CSVs).
  No API key is needed - the data comes from Stats NZ's public download CSVs.

How to run
----------
  From a terminal (Windows PowerShell shown; adjust the Rscript path to yours):
      & "C:\Program Files\R\R-4.5.2\bin\Rscript.exe" run_web_charts.R

  macOS / Linux:
      Rscript run_web_charts.R

  Force a fresh download (ignore today's cache):
      Rscript run_web_charts.R --refresh

  Or inside an R / RStudio session (from any working directory - it finds its
  own folder automatically):
      source("path/to/web_charts/run_web_charts.R")

Notes
-----
  * Re-running the same day reuses the cached download; use --refresh to re-pull.
  * LIVE-INDEX DEPENDENCY: even a warm (cache-hit) run first fetches the Stats NZ
    index page to resolve the current release URLs. If that fetch fails the script
    reports the underlying error (it does not silently treat the page as empty) and
    then falls back to the newest cached release file. Downloads are written to a
    temp file and validated before replacing the dated cache, so a failed refresh
    never truncates a good cached copy.
  * The output-gap CSV carries both the raw unemployment-implied gap (`implied`,
    blank past the last unemployment observation) and the value actually blended in
    (`implied_used`, carried forward over any terminal gap). The console reports the
    BN method used (dynamic-demean, or the sample-mean fallback) and the Okun lead.
  * All settings (sample start, NAIRU lambda, blend window, colours, y-axis,
    chart titles) live in the CFG list near the top of run_web_charts.R.
