# ---------------------------------------------------------------------------
# fiscal_deficit_debt_risk_nz.R
# One-to-four-year-ahead risk probabilities for the NZ fiscal position, using
# the annual panel FE quantile-regression at-risk models in R/config.R:
#   * Total Crown OBEGAL : P(OBEGAL > 0% of GDP, i.e. operating surplus) [MODELS$deficit + bridge]
#   * Core Crown Net Debt : P(CCND < 40% of GDP)                         [MODELS$debt + bridge]
# Thresholds/goals and direction live in R/config.R (MODELS$deficit/$debt).
#
# REPORTED MEASURES via BRIDGES. The peer panel only carries GMD's harmonized
# series -- GROSS general-government debt (debt_gdp) and the general-government
# BALANCE (govdef_GDP) -- so the models forecast those. The user's goals are two
# different Treasury measures not in the panel: Core Crown Net Debt (CCND, a NET
# debt measure) and Total Crown OBEGAL (operating balance before gains/losses).
# For each we learn the historical relationship on the overlapping actual years
#   CCND   = a + b*gross   (data/treasury_fiscal_numbers.csv vs GMD gross debt)
#   OBEGAL = a + b*govdef  (R/data/deficit_data.csv      vs GMD balance)
# and map the forecast DENSITY through the bridge, so P(CCND < 40%) and
# P(OBEGAL > 0%) propagate both the model's skew-t forecast uncertainty and the
# bridge's prediction uncertainty. The peer regressions and R/config.R are
# untouched; the Treasury-measure translations live in this file only.
# For each model it fits one local-projection quantile model per horizon
# h = 1..4 (target observed at t+h), smooths the NZ predictive quantiles to a
# skew-t density, and reads the threshold probability off that density. Peer
# panel + estimator + thresholds all come from R/config.R — nothing is
# hard-coded here.
#
# Reads the cached GMD release (data/cache/gmd_<version>.rds); no download and
# no API key. Prints the forecast origin and the NZ inputs that drive it (the
# values you would manually update to advance the origin), a probability table,
# and writes a chart + CSV.
#
# Run:  Rscript R/fiscal_deficit_debt_risk_nz.R [--quick]
#       --quick skips the block-bootstrap bands (faster).
#
# Depends: R/{config,data_load,build_panel,estimate_qr,fit_skewt,forecast,plots}.R
#          + data.table, ggplot2, quantreg, fixest, sn
# ---------------------------------------------------------------------------

suppressMessages({
  library(data.table); library(ggplot2)
  library(quantreg); library(fixest); library(sn)
})

CFG <- list(
  horizons  = 1:4,
  out_fig   = file.path("outputs", "figures", "nz_fiscal_deficit_debt_risk.png"),
  out_svg   = file.path("outputs", "figures", "nz_fiscal_deficit_debt_risk.svg"),
  out_table = file.path("outputs", "tables",  "nz_fiscal_deficit_debt_risk.csv"),
  out_inputs= file.path("outputs", "tables",  "nz_fiscal_risk_origin_inputs.csv"),
  width_in = 9, height_in = 4.8, dpi = 200,
  col_def = "#C8102E",   # deficit (red)
  col_debt= "#1f6feb"    # debt (blue)
)

# --- find the project root (folder with R/config.R); works via Rscript,
#     source() or console paste -----------------------------------------------
.find_root <- function() {
  climb <- function(start) {
    d <- normalizePath(start, mustWork = FALSE)
    for (i in 1:8) {
      if (file.exists(file.path(d, "R", "config.R"))) return(d)
      up <- dirname(d); if (identical(up, d)) break; d <- up
    }
    NA_character_
  }
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grep("^--file=", a)])
  for (s in c(if (length(f)) dirname(f), getwd())) { r <- climb(s); if (!is.na(r)) return(r) }
  NA_character_
}

# ===========================================================================
# Core Crown Net Debt (CCND) bridge
# The debt model forecasts GMD gross general-government debt. The user's goal is
# Core Crown Net Debt (Treasury) -- a different, NET measure not in the peer
# panel. Learn CCND = a + b*gross on the historical overlap, then map the gross-
# debt forecast density to CCND so P(CCND < 40%) carries both uncertainties.
# ===========================================================================
CCND_CSV   <- file.path("data", "treasury_fiscal_numbers.csv")
CCND_LABEL <- "Core Crown Net Debt"
CCND_NSIM  <- 200000L

#' Read Core Crown Net Debt (% of GDP) from the Treasury spreadsheet CSV. The
#' sheet has two header rows and a leading label column; the CCND column is the
#' one headed exactly "Core Crown Net Debt" (NOT "(Former) Core Crown Net Debt").
load_ccnd <- function(path = CCND_CSV) {
  if (!file.exists(path)) stop("Treasury fiscal file not found: ", path)
  raw <- data.table::fread(path, header = FALSE, fill = TRUE, colClasses = "character")
  hdr <- trimws(as.character(unlist(raw[2])))
  j <- which(hdr == "Core Crown Net Debt")
  if (length(j) != 1L)
    stop("Could not uniquely locate the 'Core Crown Net Debt' column in ", basename(path))
  yr   <- suppressWarnings(as.integer(raw[[2]]))
  frac <- suppressWarnings(as.numeric(raw[[j]]))
  keep <- is.finite(yr) & is.finite(frac)
  if (sum(keep) < 6L)
    stop("Only ", sum(keep), " usable CCND rows parsed from ", basename(path), ".")
  if (max(abs(frac[keep])) > 2)
    stop("CCND values in ", basename(path), " look like percent, not a fraction of GDP",
         " (max |value| = ", round(max(abs(frac[keep])), 3), "); expected fractions, e.g. 0.409.")
  out  <- data.table::data.table(year = yr[keep], ccnd = frac[keep] * 100)  # fraction -> percent
  if (anyDuplicated(out$year))
    stop("Duplicate year rows in ", basename(path), ": ",
         paste(sort(unique(out$year[duplicated(out$year)])), collapse = ", "))
  data.table::setorder(out, year)
  out[]
}

#' Fit the CCND bridge on the overlap of ACTUAL GMD gross debt (debt_gdp, capped
#' at last_actual so peer/NZ WEO projections are excluded) and Treasury CCND.
#' Returns the OLS line plus the pieces a prediction interval needs.
fit_debt_bridge <- function(d, ccnd = load_ccnd(), last_actual = LAST_ACTUAL_YEAR) {
  gmd <- d[iso == NZ_ISO & year <= last_actual & is.finite(debt_gdp),
           .(year, gross = debt_gdp)]
  br  <- merge(gmd, ccnd, by = "year")
  br  <- br[is.finite(gross) & is.finite(ccnd)]
  if (nrow(br) < 6L) stop("Too few overlapping years (", nrow(br), ") to fit the CCND bridge.")
  fit <- stats::lm(ccnd ~ gross, data = br)
  a <- unname(coef(fit)[1]); b <- unname(coef(fit)[2]); sig <- summary(fit)$sigma
  if (!is.finite(b) || b <= 0)
    stop("CCND bridge slope is non-positive (b = ", round(b, 3),
         "); expected CCND to rise with GMD gross debt. Check the overlap.", call. = FALSE)
  if (!is.finite(sig) || sig <= 0)
    stop("CCND bridge residual sd is not positive; the overlap has no spread.", call. = FALSE)
  if (length(unique(br$year)) < 8L)
    warning("CCND bridge fit on only ", length(unique(br$year)), " overlap years.")
  list(a = a, b = b, sigma = sig, n = nrow(br),
       xbar = mean(br$gross), Sxx = sum((br$gross - mean(br$gross))^2),
       r2 = summary(fit)$r.squared, years = range(br$year),
       gross_range = range(br$gross), data = br)
}

#' Point map GMD gross debt -> CCND (for translating reported quantile levels).
ccnd_point <- function(gross, br) br$a + br$b * gross

#' GMD gross-debt level equivalent to a given CCND threshold (point map inverse).
ccnd_gross_equiv <- function(threshold, br) (threshold - br$a) / br$b

#' P(CCND < threshold) by Monte Carlo over the gross-debt skew-t forecast,
#' adding the bridge's PREDICTION uncertainty (resid sd inflated by the usual
#' 1 + 1/n + (x - xbar)^2 / Sxx factor). Seeded, so the figure is reproducible.
p_ccnd_below <- function(threshold, params, br, nsim = CCND_NSIM, seed = 20260101L) {
  set.seed(seed)
  g   <- sn::rst(nsim, xi = params["xi"], omega = params["omega"],
                 alpha = params["alpha"], nu = params["nu"])
  mu  <- br$a + br$b * g
  sdp <- br$sigma * sqrt(1 + 1 / br$n + (g - br$xbar)^2 / br$Sxx)
  mean(stats::rnorm(nsim, mu, sdp) < threshold)
}

#' Translate one debt-model result from GMD gross debt to Core Crown Net Debt:
#' reported quantile LEVELS via the point map, the threshold PROBABILITY by
#' Monte Carlo (both uncertainties). Everything else in the result is untouched.
apply_ccnd_bridge <- function(r, br) {
  sp  <- r$skewt_panel
  thr <- MODELS$debt$threshold                 # 40 (interpreted as a CCND level)
  s   <- r$summary
  for (col in c("median", "at_risk", "at_risk_lo", "at_risk_hi", "nz_only_at_risk"))
    if (col %in% names(s)) s[[col]] <- ccnd_point(s[[col]], br)
  s$unit                 <- paste0(CCND_LABEL, ", % GDP")
  s$threshold            <- thr
  s$threshold_label      <- sprintf("P(%s < %g%% GDP)", CCND_LABEL, thr)
  s$threshold_prob       <- p_ccnd_below(thr, sp, br)
  s$ccnd_gross_threshold <- ccnd_gross_equiv(thr, br)
  r$summary <- s
  r
}

# ===========================================================================
# Total Crown OBEGAL bridge
# The deficit model forecasts the GMD general-government balance (via
# def_gdp = -govdef_GDP). The user's goal is Total Crown OBEGAL (Treasury), not
# in the peer panel. Learn OBEGAL = a + b*govdef on the overlap, then map the
# balance forecast density to OBEGAL so P(OBEGAL > 0) (an operating surplus)
# carries both the model and bridge uncertainties.
# ===========================================================================
OBEGAL_CSV   <- file.path("R", "data", "deficit_data.csv")
OBEGAL_LABEL <- "Total Crown OBEGAL"

#' Read Total Crown OBEGAL (% of GDP) from the Treasury deficit-measures CSV
#' (two header rows, footnote-marked year labels, Windows-1252 encoding).
load_obegal <- function(path = OBEGAL_CSV) {
  if (!file.exists(path)) stop("Deficit-measures file not found: ", path)
  # Source is Windows-1252 (footnote markers / smart punctuation). Transcode
  # explicitly to UTF-8 so non-ASCII cells cannot corrupt the parse (cp1252 and
  # latin1 differ over 0x80-0x9F, e.g. en-dashes and curly quotes).
  lines <- tryCatch(iconv(readLines(path, warn = FALSE), from = "WINDOWS-1252", to = "UTF-8"),
                    error = function(e) readLines(path, warn = FALSE))
  raw <- data.table::fread(text = paste(lines, collapse = "\n"), header = FALSE,
                           fill = TRUE, colClasses = "character")
  if (nrow(raw) < 3L) stop("Deficit-measures file has too few rows: ", basename(path))
  hdr <- trimws(as.character(unlist(raw[2])))
  j <- which(hdr == "Total Crown OBEGAL")
  if (length(j) != 1L)
    stop("Could not uniquely locate the 'Total Crown OBEGAL' column in ", basename(path))
  yr   <- suppressWarnings(as.integer(substr(gsub("[^0-9]", "", raw[[2]]), 1, 4)))
  frac <- suppressWarnings(as.numeric(raw[[j]]))
  keep <- is.finite(yr) & is.finite(frac)
  if (sum(keep) < 10L)
    stop("Only ", sum(keep), " usable OBEGAL rows parsed from ", basename(path),
         " -- check it is the Treasury fractions export.")
  if (max(abs(frac[keep])) > 0.5)
    stop("OBEGAL values in ", basename(path), " look like percent, not a fraction of GDP",
         " (max |value| = ", round(max(abs(frac[keep])), 3), "); expected fractions, e.g. -0.024.")
  out <- data.table::data.table(year = yr[keep], obegal = frac[keep] * 100)  # fraction -> percent
  if (anyDuplicated(out$year))
    stop("Duplicate year rows in ", basename(path), ": ",
         paste(sort(unique(out$year[duplicated(out$year)])), collapse = ", "))
  data.table::setorder(out, year)
  out[]
}

#' Fit the OBEGAL bridge on the overlap of ACTUAL GMD balance (govdef_GDP, capped
#' at last_actual) and Treasury Total Crown OBEGAL. Both are balances (+ = surplus).
fit_deficit_bridge <- function(d, obegal = load_obegal(), last_actual = LAST_ACTUAL_YEAR) {
  gmd <- d[iso == NZ_ISO & year <= last_actual & is.finite(govdef_GDP),
           .(year, govdef = govdef_GDP)]
  br  <- merge(gmd, obegal, by = "year")
  br  <- br[is.finite(govdef) & is.finite(obegal)]
  if (nrow(br) < 6L) stop("Too few overlapping years (", nrow(br), ") to fit the OBEGAL bridge.")
  fit <- stats::lm(obegal ~ govdef, data = br)
  a <- unname(coef(fit)[1]); b <- unname(coef(fit)[2]); sig <- summary(fit)$sigma
  if (!is.finite(b) || b <= 0)
    stop("OBEGAL bridge slope is non-positive (b = ", round(b, 3),
         "); expected OBEGAL to rise with the GMD balance. Check the overlap.", call. = FALSE)
  if (!is.finite(sig) || sig <= 0)
    stop("OBEGAL bridge residual sd is not positive; the overlap has no spread.", call. = FALSE)
  if (length(unique(br$year)) < 8L)
    warning("OBEGAL bridge fit on only ", length(unique(br$year)), " overlap years.")
  list(a = a, b = b, sigma = sig, n = nrow(br),
       xbar = mean(br$govdef), Sxx = sum((br$govdef - mean(br$govdef))^2),
       r2 = summary(fit)$r.squared, years = range(br$year),
       govdef_range = range(br$govdef), data = br)
}

#' Point map a def_gdp LEVEL (deficit, + = deficit) -> OBEGAL (+ = surplus):
#' OBEGAL = a + b*govdef and govdef = -def_gdp.
obegal_point <- function(def_gdp, br) br$a - br$b * def_gdp

#' GMD balance (govdef) level equivalent to a given OBEGAL threshold.
obegal_govdef_equiv <- function(threshold, br) (threshold - br$a) / br$b

#' P(OBEGAL > threshold) by Monte Carlo over the def_gdp skew-t forecast, adding
#' the bridge's PREDICTION uncertainty. threshold 0 => P(operating surplus).
p_obegal_above <- function(threshold, params, br, nsim = CCND_NSIM, seed = 20260101L) {
  set.seed(seed)
  def    <- sn::rst(nsim, xi = params["xi"], omega = params["omega"],
                    alpha = params["alpha"], nu = params["nu"])
  govdef <- -def
  mu     <- br$a + br$b * govdef
  sdp    <- br$sigma * sqrt(1 + 1 / br$n + (govdef - br$xbar)^2 / br$Sxx)
  mean(stats::rnorm(nsim, mu, sdp) > threshold)
}

#' Translate one deficit-model result from the GMD balance to Total Crown OBEGAL:
#' reported LEVELS via the point map (the map flips order, so re-sort the band),
#' the threshold PROBABILITY P(OBEGAL > 0), an operating surplus, by Monte Carlo.
apply_obegal_bridge <- function(r, br, threshold = 0) {
  sp <- r$skewt_panel
  s  <- r$summary
  for (col in c("median", "at_risk", "at_risk_lo", "at_risk_hi", "nz_only_at_risk"))
    if (col %in% names(s)) s[[col]] <- obegal_point(s[[col]], br)
  # at_risk was the 95th pct of def_gdp (worst deficit) -> now the LOW OBEGAL
  # (worst operating balance); keep the band ordered lo <= hi after the flip.
  if (all(c("at_risk_lo", "at_risk_hi") %in% names(s))) {
    lo <- pmin(s$at_risk_lo, s$at_risk_hi); hi <- pmax(s$at_risk_lo, s$at_risk_hi)
    s$at_risk_lo <- lo; s$at_risk_hi <- hi
  }
  s$unit                    <- paste0(OBEGAL_LABEL, ", % GDP")
  s$threshold               <- threshold
  s$threshold_label         <- sprintf("P(%s > %g%% GDP)", OBEGAL_LABEL, threshold)
  s$threshold_prob          <- p_obegal_above(threshold, sp, br)
  s$obegal_govdef_threshold <- obegal_govdef_equiv(threshold, br)
  r$summary <- s
  r
}

#' Build the annual panel from the cached GMD release. Returns TWO derived panels:
#'   $train : cache-only (NO override) -- used for model TRAINING and the bridge
#'            fits, so the peer panel and NZ's in-sample rows stay frozen on the
#'            pinned GMD release.
#'   $full  : with the optional NZ manual override (data/nz_fiscal_latest.csv)
#'            overlaid -- used ONLY to read the NZ forecast-origin row, so the
#'            origin can advance ahead of the cached release without altering
#'            anything in the training sample or the bridge overlap.
load_panel <- function() {
  for (f in c("config", "data_load", "build_panel", "estimate_qr",
              "fit_skewt", "forecast", "plots"))
    source(file.path("R", paste0(f, ".R")))
  raw <- load_gmd_panel()                   # reads data/cache/gmd_<version>.rds
  ov  <- apply_fiscal_override(raw)          # no-op if the override file is absent
  if (!is.na(ov$last_actual)) {
    new_cap <- max(NZ_LAST_ACTUAL_YEAR, ov$last_actual)
    assign("NZ_LAST_ACTUAL_YEAR", new_cap, envir = globalenv())
    if (ov$last_actual > LAST_ACTUAL_YEAR)
      message("Manual override advances the NZ fiscal ORIGIN to ", ov$last_actual,
              " (training and bridges stay frozen on the cache, capped at ",
              LAST_ACTUAL_YEAR, ").")
  }
  list(train = build_derived(raw), full = build_derived(ov$dt))
}

#' Run the deficit & debt at-risk models over horizons 1..4. When `bridge` is
#' supplied, the debt model's reported levels + threshold probability are mapped
#' from GMD gross debt to Core Crown Net Debt (see apply_ccnd_bridge).
run_deficit_debt <- function(d_train, d_origin, bridge = NULL, obegal_bridge = NULL,
                             horizons = CFG$horizons, do_boot = TRUE) {
  keys <- c("deficit", "debt")
  res <- list()
  for (mk in keys) for (h in horizons) {
    message("  ", MODELS[[mk]]$label, "  h=", h, " ...")
    r <- run_model(d_train, mk, h, do_boot = do_boot, origin_data = d_origin)
    if (mk == "debt" && !is.null(bridge)) r <- apply_ccnd_bridge(r, bridge)
    if (mk == "deficit" && !is.null(obegal_bridge)) r <- apply_obegal_bridge(r, obegal_bridge)
    res[[paste(mk, h, sep = "_h")]] <- r
  }
  s <- data.table::rbindlist(lapply(res, `[[`, "summary"), fill = TRUE)
  s[, forecast_year := origin_year + horizon]
  setorder(s, model, horizon)
  s[]
}

#' The NZ forecast-origin inputs that drive the two models (the data to update).
origin_inputs <- function(d) {
  preds <- unique(c(MODELS$deficit$predictors, MODELS$debt$predictors))
  org <- nz_forecast_origin(d, MODELS$deficit)      # same origin rule for both
  yr  <- org$year
  raw <- d[iso == NZ_ISO & year == yr]
  show <- c("govdef_GDP", "govdebt_GDP", "rGDP", "nGDP", "unemp", "infl", "ltrate",
            "bal_gdp", "def_gdp", "debt_gdp", "g_rGDP", "g_nGDP", "r_minus_g")
  show <- intersect(show, names(raw))
  list(year = yr,
       values = data.table::data.table(series = show,
                                        value = round(as.numeric(unlist(raw[, ..show])), 3)),
       predictors = preds)
}

#' Probability chart: P(threshold) by horizon, one facet per model.
make_plot <- function(s) {
  s2 <- data.table::copy(s)
  s2[, p := 100 * threshold_prob]
  def_facet  <- "Total Crown OBEGAL > 0%"
  debt_facet <- "Core Crown Net Debt < 40%"
  s2[, facet := factor(data.table::fifelse(model == "debt", debt_facet, def_facet),
                       levels = c(def_facet, debt_facet))]
  ggplot(s2, aes(factor(forecast_year), p, fill = facet)) +
    geom_col(width = 0.62, alpha = 0.9) +
    geom_text(aes(label = sprintf("%.0f%%", p)), vjust = -0.4,
              size = 4, fontface = "bold", colour = "grey20") +
    facet_wrap(~ facet, nrow = 1) +
    scale_fill_manual(values = setNames(c(CFG$col_def, CFG$col_debt),
                                        c(def_facet, debt_facet)), guide = "none") +
    scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
    labs(title = "New Zealand fiscal risk: one to four years ahead",
         subtitle = sprintf("P(Total Crown OBEGAL > 0%% of GDP) and P(Core Crown Net Debt < %g%% of GDP), forecast origin %d",
                            MODELS$debt$threshold, s$origin_year[1]),
         caption = "Annual panel FE quantile regression (Canay) + skew-t density; Treasury OBEGAL and Core Crown Net Debt via GMD bridges. Source: Authors' at-risk models (GMD peer panel; Treasury).",
         x = "Forecast year", y = "Probability, %") +
    theme_minimal(base_size = 12) +
    theme(panel.grid.minor = element_blank(), panel.grid.major.x = element_blank(),
          plot.title = element_text(face = "bold", size = 16),
          plot.subtitle = element_text(colour = "grey30", size = 10, margin = margin(b = 8)),
          plot.caption = element_text(colour = "grey45", hjust = 0, size = 7.5, margin = margin(t = 10)),
          strip.text = element_text(face = "bold", size = 12),
          plot.background = element_rect(fill = "white", colour = NA),
          plot.margin = margin(14, 16, 10, 14))
}

if (sys.nframe() == 0L) {
  root <- .find_root()
  if (is.na(root))
    stop("Could not find the project root (folder with R/config.R). setwd() to the ",
         "econ_vitals project first.", call. = FALSE)
  setwd(root)
  do_boot <- !("--quick" %in% commandArgs(trailingOnly = TRUE))

  message("Loading annual panel from the cached GMD release ...")
  lp      <- load_panel()
  d_train <- lp$train      # cache-only: training + bridge overlap (frozen)
  d_full  <- lp$full       # override overlaid: forecast origin only

  inp <- origin_inputs(d_full)
  cat(sprintf("\nForecast origin (NZ, last actual year <= %d): %d\n",
              NZ_LAST_ACTUAL_YEAR, inp$year))
  cat("NZ inputs at the origin that drive the models (update these to advance it):\n")
  print(inp$values, row.names = FALSE)

  # Treasury-measure bridges fit on the CACHE actual overlap (<= LAST_ACTUAL_YEAR),
  # so the bridge coefficients never move with a manual NZ override.
  ccnd  <- load_ccnd()
  brdg  <- fit_debt_bridge(d_train, ccnd)
  obeg  <- load_obegal()
  obrdg <- fit_deficit_bridge(d_train, obeg)
  o_ccnd <- ccnd[year == inp$year, ccnd]; o_ob <- obeg[year == inp$year, obegal]
  cat(sprintf("\nCCND bridge   (Core Crown Net Debt ~ GMD gross debt, %d-%d, n=%d):\n",
              brdg$years[1], brdg$years[2], brdg$n))
  cat(sprintf("   CCND = %.2f + %.3f * gross   R2 = %.3f   resid sd = %.2f pp\n",
              brdg$a, brdg$b, brdg$r2, brdg$sigma))
  cat(sprintf("   40%% CCND  <=>  %.1f%% GMD gross debt (point map).  Treasury CCND at origin %d = %s%%\n",
              ccnd_gross_equiv(MODELS$debt$threshold, brdg), inp$year,
              if (length(o_ccnd)) sprintf("%.1f", o_ccnd) else "NA"))
  cat(sprintf("OBEGAL bridge (Total Crown OBEGAL ~ GMD balance, %d-%d, n=%d):\n",
              obrdg$years[1], obrdg$years[2], obrdg$n))
  cat(sprintf("   OBEGAL = %.2f + %.3f * govdef   R2 = %.3f   resid sd = %.2f pp\n",
              obrdg$a, obrdg$b, obrdg$r2, obrdg$sigma))
  cat(sprintf("   OBEGAL=0  <=>  %.2f%% GMD balance (point map).  Treasury OBEGAL at origin %d = %s%%\n",
              obegal_govdef_equiv(0, obrdg), inp$year,
              if (length(o_ob)) sprintf("%.1f", o_ob) else "NA"))

  message("\nFitting deficit & debt models, h = 1..4 (train on cache, forecast at the override origin) ...")
  s <- run_deficit_debt(d_train, d_full, bridge = brdg, obegal_bridge = obrdg, do_boot = do_boot)

  out <- s[, .(model, label, horizon = paste0("t+", horizon), forecast_year,
               median = round(median, 2),
               worst_case = round(at_risk, 2),
               band = ifelse(is.na(at_risk_lo), "-",
                             sprintf("[%.1f, %.1f]", at_risk_lo, at_risk_hi)),
               threshold_label, probability = sprintf("%.0f%%", 100 * threshold_prob))]
  cat("\nNZ deficit & debt risk, 1-4 years ahead:\n")
  print(out, row.names = FALSE)
  cat("\n  median / worst_case / band are Treasury-measure LEVELS, point-mapped through the\n",
      "  bridge (deterministic). worst_case is the adverse tail: the LOW OBEGAL (worst\n",
      "  operating balance) for the deficit model, the HIGH net debt for CCND; band is its\n",
      "  90% block-bootstrap interval. probability carries BOTH the forecast and the\n",
      "  bridge-prediction uncertainty, so it is not a simple function of the level.\n", sep = "")

  dir.create(dirname(CFG$out_table), showWarnings = FALSE, recursive = TRUE)
  # Column note: *_level columns are point-mapped Treasury-measure LEVELS (the
  # bridge is applied deterministically); threshold_prob instead carries the
  # bridge PREDICTION uncertainty as well as the forecast uncertainty. worst_case
  # is the adverse tail (low OBEGAL / high CCND); worst_case_lo/hi is its 90%
  # block-bootstrap interval. skewt_ok flags a clean density fit.
  fwrite(s[, .(model, label, unit, horizon, origin_year, forecast_year,
               median_level = round(median, 3), worst_case_level = round(at_risk, 3),
               worst_case_lo = round(at_risk_lo, 3), worst_case_hi = round(at_risk_hi, 3),
               threshold, threshold_label, threshold_prob = round(threshold_prob, 4),
               ccnd_gross_threshold = round(ccnd_gross_threshold, 2),
               obegal_govdef_threshold = round(obegal_govdef_threshold, 2),
               skewt_ok)],
         CFG$out_table)
  fwrite(inp$values, CFG$out_inputs)

  p <- make_plot(s)
  dir.create(dirname(CFG$out_fig), showWarnings = FALSE, recursive = TRUE)
  grDevices::png(CFG$out_fig, width = round(CFG$width_in*CFG$dpi),
                 height = round(CFG$height_in*CFG$dpi), res = CFG$dpi,
                 type = "cairo", bg = "white"); print(p); dev.off()
  grDevices::svg(CFG$out_svg, width = CFG$width_in, height = CFG$height_in); print(p); dev.off()
  cat(sprintf("\nWrote %s, %s, %s, %s\n", CFG$out_fig, CFG$out_svg, CFG$out_table, CFG$out_inputs))
}
