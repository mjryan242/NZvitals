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
  * If a download fails, the script falls back to the newest cached copy.
  * All settings (sample start, NAIRU lambda, blend window, colours, y-axis,
    chart titles) live in the CFG list near the top of run_web_charts.R.
