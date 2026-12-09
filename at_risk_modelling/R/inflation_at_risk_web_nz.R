## ===========================================================================
## inflation_at_risk_web_nz.R
##
## Web chart: the probability that NZ annual CPI inflation falls OUTSIDE the
## RBNZ 1-3% target band, at a 1-year and 2-year horizon -- using the REAL
## quarterly Inflation-at-Risk model (panel FE quantile regression + skew-t
## density), frozen on the cached historical sample and evaluated at the latest
## NZ forecast origin (R/nowcast_nz_q.R).
##
##   Downside : P(inflation < 1%)   (below the band floor)
##   Upside   : P(inflation > 3%)   (above the band ceiling)
##   Horizons : 4 quarters (1 year) and 8 quarters (2 years).
##
## Output: a "where we are now" grouped-bar snapshot tile (SVG + PNG).
## Usage : Rscript R/inflation_at_risk_web_nz.R
## Deps  : the quarterly at-risk pipeline (config, data_load_q, build_panel_q,
##         estimate_qr, fit_skewt, forecast, nowcast_nz_q) + ggplot2.
## ===========================================================================

suppressMessages({ library(data.table); library(ggplot2) })

CFG <- list(
  out_fig  = file.path("outputs", "figures", "nz_inflation_at_risk_web.png"),
  out_svg  = file.path("outputs", "figures", "nz_inflation_at_risk_web.svg"),
  out_table = file.path("outputs", "tables", "nz_inflation_at_risk_web.csv"),
  col_down = "#3E6DA6",   # downside  P(<1%)  steel blue
  col_up   = "#C8102E",   # upside    P(>3%)  red
  width_in = 9, height_in = 5, dpi = 200
)

.qlab <- function(dec) {   # decimal year (e.g. 2026.75) -> "2026Q4"
  y <- floor(dec + 1e-6); q <- round((dec - y) * 4) + 1L
  sprintf("%dQ%d", y, q)
}

#' Pull the real inflation band probabilities (1yr & 2yr) from the nowcast.
get_inflation_risk <- function() {
  for (f in c("config", "data_load_q", "build_panel_q", "estimate_qr",
              "fit_skewt", "forecast", "nowcast_nz_q"))
    source(file.path("R", paste0(f, ".R")))
  res <- nowcast_nz(verbose = FALSE)
  r <- res[model == "inflation_q" & horizon_q %in% c(1L, 4L, 8L),
           .(horizon_q, origin, forecast_dec, p_below = p_below_band, p_above = p_above_band)]
  setorder(r, horizon_q)
  r
}

make_snapshot <- function(r) {
  # The target is agg="mean": each probability is for the AVERAGE of annual CPI
  # inflation over the next h quarters, NOT a single endpoint quarter. Label the
  # windows so the averaging is explicit.
  hz <- c(`1` = "Next quarter", `4` = "Avg. next 4 qtrs (~1yr)", `8` = "Avg. next 8 qtrs (~2yr)")
  d <- rbind(
    data.table(horizon = hz[as.character(r$horizon_q)], tail = "Below 1% (downside)", p = r$p_below),
    data.table(horizon = hz[as.character(r$horizon_q)], tail = "Above 3% (upside)",   p = r$p_above))
  d[, horizon := factor(horizon, hz)]
  d[, tail := factor(tail, c("Below 1% (downside)", "Above 3% (upside)"))]
  origin <- r$origin[1]
  fy <- paste(sapply(sort(r$forecast_dec), .qlab), collapse = " / ")

  ggplot(d, aes(horizon, p, fill = tail)) +
    geom_col(position = position_dodge(width = 0.72), width = 0.62) +
    geom_text(aes(label = paste0(round(p * 100), "%")),
              position = position_dodge(width = 0.72), vjust = -0.45,
              size = 4.6, fontface = "bold", colour = "grey20") +
    scale_fill_manual(values = c("Below 1% (downside)" = CFG$col_down,
                                 "Above 3% (upside)" = CFG$col_up)) +
    scale_y_continuous(labels = function(x) paste0(round(x * 100), "%"),
                       limits = c(0, max(d$p) * 1.18), expand = expansion(mult = c(0, 0))) +
    labs(title = "New Zealand inflation at risk",
         subtitle = sprintf("Probability the AVERAGE of annual CPI inflation over the horizon is outside the 1-3%% band (forecast origin %s)",
                            origin),
         caption = sprintf("Each bar is the window mean of annual CPI inflation (not a single endpoint quarter); window end %s. Source: Authors' Inflation-at-Risk model (panel FE quantile regression + skew-t density).", fy),
         x = NULL, y = "Probability", fill = NULL) +
    theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          plot.title = element_text(face = "bold", size = 17),
          plot.subtitle = element_text(colour = "grey30", size = 10.5, margin = margin(b = 10)),
          plot.caption = element_text(colour = "grey45", hjust = 0, size = 7.5, margin = margin(t = 10)),
          axis.text.x = element_text(size = 12.5),
          legend.position = "top", legend.justification = "left",
          plot.margin = margin(14, 18, 10, 14),
          plot.background = element_rect(fill = "white", colour = NA))
}

# Find the project root (the folder containing R/config.R). Works when run via
# Rscript (--file=), and when source()'d or pasted into the console (climbs up
# from the current working directory).
.ia_find_root <- function() {
  climb <- function(start) {
    d <- normalizePath(start, mustWork = FALSE)
    for (i in 1:8) {
      if (file.exists(file.path(d, "R", "config.R"))) return(d)
      up <- dirname(d); if (identical(up, d)) break; d <- up
    }
    NA_character_
  }
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grep("^--file=", a)])
  for (s in c(if (length(f)) dirname(f), getwd())) {
    r <- climb(s); if (!is.na(r)) return(r)
  }
  NA_character_
}

if (sys.nframe() == 0L) {
  root <- .ia_find_root()
  if (is.na(root))
    stop("Could not find the project root (a folder containing R/config.R) from here. ",
         "setwd() to the econ_vitals project folder first, then re-run.", call. = FALSE)
  setwd(root)
  r <- get_inflation_risk()
  cat("NZ inflation-at-risk (real model):\n"); print(r, row.names = FALSE)
  dir.create(dirname(CFG$out_table), showWarnings = FALSE, recursive = TRUE)
  # target = mean of annual CPI inflation over t+1..t+horizon_q (agg="mean");
  # `window_end` is the last quarter in that average, not the only quarter.
  fwrite(r[, .(horizon_q, basis = "mean of annual CPI inflation over next horizon_q quarters",
               origin, window_end = sapply(forecast_dec, .qlab),
               p_below_1pct = round(p_below, 4), p_above_3pct = round(p_above, 4))],
         CFG$out_table)
  p <- make_snapshot(r)
  dir.create(dirname(CFG$out_fig), showWarnings = FALSE, recursive = TRUE)
  grDevices::png(CFG$out_fig, width = round(CFG$width_in*CFG$dpi), height = round(CFG$height_in*CFG$dpi),
                 res = CFG$dpi, type = "cairo", bg = "white"); print(p); dev.off()
  grDevices::svg(CFG$out_svg, width = CFG$width_in, height = CFG$height_in); print(p); dev.off()
  cat(sprintf("Wrote %s, %s, %s\n", CFG$out_fig, CFG$out_svg, CFG$out_table))
}
