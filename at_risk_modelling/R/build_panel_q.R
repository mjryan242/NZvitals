# ---------------------------------------------------------------------------
# build_panel_q.R
# Quarterly panel construction for the GaR/IaR track. Builds a complete
# quarterly grid per country (so period leads/lags align to the calendar),
# derives quarterly predictors + targets, and provides the quarterly analogues
# of add_target_lead / make_model_table / nz_forecast_origin keyed on the
# integer quarter index `t_idx` (so horizon h means h QUARTERS).
#
# Reuses the frequency-agnostic estimators in estimate_qr.R and the skew-t /
# backtest machinery unchanged (they are passed time_var = "t_idx").
#
# Depends: data.table + R/config.R
# ---------------------------------------------------------------------------

#' QoQ annualised growth (%) of an ordered series: 400 * dlog.
.dlog_q  <- function(x) 400 * (log(x) - data.table::shift(log(x), 1L))
#' Year-on-year growth (%) of a quarterly series: 100 * (log - log lag-4).
.dlog_yoy <- function(x) 100 * (log(x) - data.table::shift(log(x), 4L))

#' Hodrick-Prescott trend (lambda = 1600 for quarterly). Operates on the
#' non-NA span; interior gaps are linearly interpolated for the solve only.
.hpfilter <- function(x, lambda = 1600) {
  out <- rep(NA_real_, length(x))
  idx <- which(!is.na(x))
  if (length(idx) < 8L) return(out)
  a <- min(idx); b <- max(idx)
  xs <- x[a:b]
  if (anyNA(xs)) xs <- stats::approx(seq_along(xs), xs, seq_along(xs), rule = 2)$y
  n <- length(xs)
  D <- diff(diag(n), differences = 2)
  trend <- solve(diag(n) + lambda * crossprod(D), xs)
  out[a:b] <- trend
  out
}

#' Build the complete quarterly grid per country and derive columns.
build_derived_q <- function(dt) {
  d <- data.table::as.data.table(data.table::copy(dt))
  data.table::setorder(d, iso, t_idx)

  # ---- complete quarterly grid per country (fill calendar gaps with NA) ----
  grid <- d[, {
    rng <- seq(min(t_idx), max(t_idx))
    list(t_idx = rng)
  }, by = iso]
  grid[, `:=`(year = t_idx %/% 4L, quarter = (t_idx %% 4L) + 1L)]
  d <- merge(grid, d, by = c("iso", "year", "quarter", "t_idx"), all.x = TRUE)
  data.table::setorder(d, iso, t_idx)

  # ---- unified short rate: IFS T-bill, else BIS policy rate ----------------
  d[, short_rate := data.table::fcoalesce(strate, policy)]

  # ---- derived predictors & targets (within country) -----------------------
  d[, `:=`(
    g_rGDP_q = .dlog_q(rgdp),                 # annualised QoQ real growth (target + momentum)
    infl_q   = .dlog_yoy(cpi),                # YoY CPI inflation (seasonality-free)
    g_rHPI_q = .dlog_yoy(hpi_r),              # YoY real house-price growth
    g_reer_q = .dlog_yoy(reer),               # YoY real REER change
    d_credit_ratio = credit_ratio - data.table::shift(credit_ratio, 4L)  # YoY change in credit/GDP
  ), by = iso]

  d[, `:=`(
    term_spread = ltrate - short_rate,        # yield-curve slope
    real_srate  = short_rate - infl_q         # real short rate (YoY-infl deflated)
  )]

  # output gap: 100 * (log rGDP - HP trend of log rGDP), per country
  d[, output_gap := {
    lg <- log(rgdp)
    100 * (lg - .hpfilter(lg))
  }, by = iso]

  # one-quarter-lagged output gap: the IaR predictor. Using last quarter's gap
  # lets the inflation origin advance one quarter past the latest GDP release
  # (GDP lags CPI by a quarter), since the gap at the origin no longer needs
  # current-quarter rGDP. shift(,1L) is a true calendar lag on the dense grid.
  d[, output_gap_l1 := data.table::shift(output_gap, 1L), by = iso]

  # world oil-price inflation (YoY): a single global series broadcast to every
  # country, so the within-country YoY equals the common global change.
  if ("oil" %in% names(d))
    d[, oil_infl_q := .dlog_yoy(oil), by = iso]

  d[]
}

#' Add the h-QUARTER-ahead target `y_lead` (reuses the agg semantics of the
#' annual add_target_lead, but shifts over the complete quarterly grid).
add_target_lead_q <- function(d, target, h, agg = c("mean", "level")) {
  agg <- match.arg(agg)
  d <- data.table::copy(d)
  data.table::setorder(d, iso, t_idx)
  if (agg == "level") {
    d[, y_lead := data.table::shift(get(target), h, type = "lead"), by = iso]
  } else {
    leads <- lapply(seq_len(h), function(k)
      d[, data.table::shift(get(target), k, type = "lead"), by = iso]$V1)
    d[, y_lead := Reduce(`+`, leads) / h]
  }
  d
}

#' Assemble a quarterly estimation table for one model x horizon.
#' Training rows: outcome quarter actual (t_idx + h <= last_idx) and year >=
#' the model's sample_start. complete.cases self-trims countries lacking a
#' predictor (e.g. GaR drops countries with no long-yield / term spread).
make_model_table_q <- function(d, model, h, last_idx = NULL) {
  if (is.null(last_idx)) last_idx <- max(d$t_idx, na.rm = TRUE)
  start_year <- if (!is.null(model$sample_start)) model$sample_start else SAMPLE_START
  dd <- add_target_lead_q(d, model$target, h, model$agg)
  keep <- c("iso", "year", "quarter", "t_idx", "y_lead", model$predictors)
  tab <- dd[, ..keep]
  tab <- tab[year >= start_year & (t_idx + h) <= last_idx]
  tab[stats::complete.cases(tab[, c("y_lead", model$predictors), with = FALSE])]
}

#' NZ forecast-origin row: latest quarter with all predictors observed.
nz_forecast_origin_q <- function(d, model, nz = NZ_ISO, last_idx = NULL) {
  if (is.null(last_idx)) last_idx <- max(d$t_idx, na.rm = TRUE)
  cols <- c("iso", "year", "quarter", "t_idx", model$predictors)
  nzd <- d[iso == nz & t_idx <= last_idx, ..cols]
  nzd <- nzd[stats::complete.cases(nzd[, model$predictors, with = FALSE])]
  nzd[which.max(t_idx)]
}
