# Convenience launcher for the NZ output-gap / potential-growth web charts.
# Portable: finds its OWN folder (no hardcoded machine path) and sources the
# main script sitting beside it, which does the work and anchors to this folder.
# Run with `Rscript Run_outputgaps.R`, or `source("Run_outputgaps.R")` in R/RStudio.
.wrapper_dir <- function() {
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)          # Rscript
  if (length(f)) return(dirname(normalizePath(sub("^--file=", "", f[1]), mustWork = FALSE)))
  for (i in rev(seq_len(sys.nframe()))) {                           # source("...")
    of <- get0("ofile", envir = sys.frame(i), inherits = FALSE)
    if (!is.null(of) && is.character(of))
      return(dirname(normalizePath(of, mustWork = FALSE)))
  }
  of <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) NULL)
  if (!is.null(of) && nzchar(of)) return(dirname(normalizePath(of, mustWork = FALSE)))
  getwd()                                                           # last resort
}
source(file.path(.wrapper_dir(), "run_web_charts.R"))
