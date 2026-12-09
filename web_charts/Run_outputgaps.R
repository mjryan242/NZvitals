# Convenience launcher for the NZ output-gap / potential-growth web charts.
# Portable: finds its OWN folder (no hardcoded machine path) and sources the
# main script sitting beside it, which does the work and anchors to this folder.
# Run with `Rscript Run_outputgaps.R`, or `source("Run_outputgaps.R")` in R/RStudio.
.wrapper_dir <- function() {
  # Prefer THIS file's own source frame over the outer `--file=`: when another
  # script sources this launcher, the sourcing frame's `ofile` points at this
  # file, so we must not read the outer script's --file and source a stray
  # run_web_charts.R from its folder instead.
  for (i in rev(seq_len(sys.nframe()))) {                           # source("...")
    of <- get0("ofile", envir = sys.frame(i), inherits = FALSE)
    if (!is.null(of) && is.character(of))
      return(dirname(normalizePath(of, mustWork = FALSE)))
  }
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)          # direct Rscript
  if (length(f)) return(dirname(normalizePath(sub("^--file=", "", f[1]), mustWork = FALSE)))
  of <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) NULL)
  if (!is.null(of) && nzchar(of)) return(dirname(normalizePath(of, mustWork = FALSE)))
  getwd()                                                           # last resort
}
source(file.path(.wrapper_dir(), "run_web_charts.R"))
