#!/usr/bin/env Rscript
# ===========================================================================
# NZvitals -- master control script.
# Regenerates every committed output from the data currently in the repo:
#   1. Fiscal at-risk (deficit / debt)        -> at_risk_modelling/outputs/
#   2. Quarterly Inflation-at-Risk            -> at_risk_modelling/outputs/
#   3. Output-gap & potential-growth charts   -> web_charts/outputs/   [needs internet]
#   4. Methodology coefficient appendix       -> methodology_appendix_tables.tex
#   5. Fiscal risk attribution (Shapley)      -> fiscal_risk_attribution.csv
#   6. Methodology PDF (if pdflatex present)  -> NZvitals_methodology.pdf
#
# Usage (locates the repo from its own path -- any working directory is fine):
#   Rscript run_all.R            # everything (full bootstrap bands; stages 1,4 are slow)
#   Rscript run_all.R --quick    # skip the fiscal bootstrap (fast, no bands)
#   Rscript run_all.R --no-web   # skip the web charts (offline)
#   Rscript run_all.R --no-pdf   # skip the PDF recompile
#   Rscript run_all.R --refresh  # DATA-UPDATE mode: only the probabilities
#
# --refresh runs ONLY stages 1 (fiscal, --quick) and 2 (inflation) -- the two
# stages whose outputs move when a new NZ data vintage advances the forecast
# origin. Under the frozen-peer-panel design the estimated objects (panel QR
# coefficients, skew-t shape, bridges) do not change, so the appendix (4),
# Shapley attribution (5), web charts (3) and PDF (6) are skipped. It implies
# --quick, so the bootstrap bands (worst_case_lo/hi) are NOT refreshed -- the
# point levels and the headline probabilities are. Use the full run for bands.
#
# This re-runs the models on the FROZEN data already in the repo. Refreshing the
# NZ data vintage (origin rows, caches) is a separate RA step -- see README.md,
# at_risk_modelling/FISCAL_INSTRUCTIONS.md and at_risk_modelling/INSTRUCTIONS.md.
# ===========================================================================
args    <- commandArgs(trailingOnly = TRUE)
refresh <- "--refresh" %in% args
quick   <- refresh || "--quick" %in% args          # --refresh implies --quick
do_web  <- !refresh && !("--no-web" %in% args)     # --refresh skips the web charts
do_pdf  <- !refresh && !("--no-pdf" %in% args)     # --refresh skips the PDF

# Resolve the repo root (the folder containing at_risk_modelling/) from the
# script's OWN location, so it works no matter the current directory -- launched
# via `Rscript run_all.R` (--file=), source()'d, or RStudio's Source button. Falls
# back to the working directory for a line-by-line interactive paste.
.find_root <- function() {
  a <- commandArgs(FALSE)                                   # 1. Rscript run_all.R
  f <- grep("^--file=", a, value = TRUE)
  if (length(f)) return(dirname(normalizePath(sub("^--file=", "", f[length(f)]), winslash = "/")))
  for (i in seq_len(sys.nframe())) {                        # 2. source("run_all.R")
    of <- sys.frame(i)$ofile
    if (!is.null(of) && nzchar(of)) return(dirname(normalizePath(of, winslash = "/")))
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) &&     # 3. RStudio Source button
      isTRUE(tryCatch(rstudioapi::isAvailable(), error = function(e) FALSE))) {
    p <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) "")
    if (length(p) && nzchar(p)) return(dirname(normalizePath(p, winslash = "/")))
  }
  normalizePath(getwd(), winslash = "/")                    # 4. interactive fallback
}

root <- .find_root()
if (!dir.exists(file.path(root, "at_risk_modelling")))
  stop("Could not find at_risk_modelling/ under '", root, "'.\n",
       "  Run this from the NZvitals repo (e.g. `Rscript run_all.R` in the repo root),\n",
       "  or setwd() to the repo root before sourcing run_all.R.")
bundle <- file.path(root, "at_risk_modelling")
web    <- file.path(root, "web_charts")
RS     <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
qt     <- if (.Platform$OS.type == "windows") "cmd" else "sh"

fails <- character()
run <- function(label, wd, script, sargs = character(), optional = FALSE, soft = FALSE) {
  cat(sprintf("\n################  %s  ################\n", label))
  if (!file.exists(script)) {
    if (optional) { cat("-- skipped (missing):", script, "\n"); return(invisible()) }
    fails <<- c(fails, paste(label, "-- missing", script)); cat("!! missing:", script, "\n")
    return(invisible())
  }
  old <- setwd(wd); on.exit(setwd(old))
  status <- tryCatch(system2(RS, c(shQuote(script, type = qt), sargs), stdout = "", stderr = ""),
                     error = function(e) { cat("!!", conditionMessage(e), "\n"); 1L })
  if (!identical(as.integer(status), 0L)) {
    cat(sprintf("!! %s exited with status %s\n", label, status))
    if (soft) cat("   (continuing; this stage is optional / needs internet)\n")
    else fails <<- c(fails, sprintf("%s (exit %s)", label, status))
  } else cat(sprintf("-- %s: done\n", label))
  invisible(status)
}

t0 <- Sys.time()

if (refresh)
  cat("\n==========  REFRESH MODE: stages 1 (fiscal, --quick) + 2 (inflation) only  ==========\n",
      "          point levels and probabilities update; bootstrap bands are not refreshed.\n", sep = "")

run("1/6 Fiscal at-risk", bundle,
    file.path(bundle, "R", "fiscal_deficit_debt_risk_nz.R"),
    if (quick) "--quick" else character())

run("2/6 Quarterly Inflation-at-Risk", bundle,
    file.path(bundle, "R", "inflation_at_risk_web_nz.R"))

if (do_web) {
  run("3/6 Output-gap / potential-growth web charts", web,
      file.path(web, "run_web_charts.R"), optional = TRUE, soft = TRUE)
} else {
  cat(sprintf("\n################  3/6 Web charts: skipped (%s)  ################\n",
              if (refresh) "--refresh" else "--no-web"))
}

if (!refresh) {
  run("4/6 Methodology coefficient appendix", root,
      file.path(root, "make_coef_appendix.R"), "methodology_appendix_tables.tex")

  run("5/6 Fiscal risk attribution (Shapley)", root,
      file.path(root, "fiscal_risk_attribution.R"))
} else {
  cat("\n################  4/6 Coefficient appendix: skipped (--refresh)  ################\n")
  cat(  "################  5/6 Shapley attribution: skipped (--refresh)  ################\n")
}

# 6. Methodology PDF (optional; needs a TeX distribution)
if (do_pdf) {
  cat("\n################  6/6 Methodology PDF  ################\n")
  tex <- file.path(root, "NZvitals_methodology.tex")
  if (nzchar(Sys.which("pdflatex")) && file.exists(tex)) {
    setwd(root)
    for (i in 1:2)
      system2("pdflatex", c("-interaction=nonstopmode", "-halt-on-error",
                            "NZvitals_methodology.tex"), stdout = FALSE, stderr = FALSE)
    for (ext in c("aux", "log", "out", "toc"))
      suppressWarnings(file.remove(file.path(root, paste0("NZvitals_methodology.", ext))))
    cat("-- PDF recompiled\n")
  } else cat("-- skipped: pdflatex not found (install TeX, or re-run with --no-pdf)\n")
} else cat(sprintf("\n################  6/6 PDF: skipped (%s)  ################\n",
                   if (refresh) "--refresh" else "--no-pdf"))

cat(sprintf("\n========  run_all.R finished in %.1f min  ========\n",
            as.numeric(difftime(Sys.time(), t0, units = "mins"))))
if (length(fails)) {
  cat("Stages with problems:\n"); for (f in fails) cat("   -", f, "\n")
  quit(status = 1L, save = "no")
}
cat("All stages completed successfully.\n")
