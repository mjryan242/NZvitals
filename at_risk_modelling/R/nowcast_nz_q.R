# ---------------------------------------------------------------------------
# nowcast_nz_q.R
# Up-to-date NZ Growth-/Inflation-at-Risk nowcast from MANUALLY supplied latest
# NZ data, using the HISTORICAL (cached, ~to-2025) estimated relationships.
#
# Why this exists: the DBnomics IMF/IFS + BIS feed lags live NZ releases by
# ~5 quarters, which pins the pipeline's forecast origin back to 2024 Q4. This
# script lets you paste the latest published NZ numbers and read off a current
# forecast WITHOUT re-estimating the model — the panel FE-QR and NZ-only
# coefficients stay frozen on the cached historical sample; your figures are
# used only to build the forecast origin.
#
# Workflow:
#   1. Rscript R/nowcast_nz_q.R init      -> writes data/nz_latest.csv (a
#      template pre-filled with the last cached NZ quarters so you can see the
#      units and simply extend the series).
#   2. Edit data/nz_latest.csv: add one row per new quarter with the latest
#      published NZ values. Leave a cell blank if you have no update for it.
#   3. Rscript R/nowcast_nz_q.R run       -> prints the nowcast table.
#
# Splicing: the INDEX/level series (rgdp, cpi, reer, hpi_r, oil) are chain-linked
# onto the cached level at the latest quarter that appears in BOTH the cache and
# your file, so your source's base-year/units need not match IFS/BIS/IMF. Rates &
# ratios (unemp, strate, policy, ltrate, credit_gap, credit_ratio) are used as-is
# (%). oil is the world Brent price (USD/bbl) and feeds the IaR predictor
# oil_infl_q (YoY); supply it to let the inflation origin advance past 2025 Q2.
#
# Depends: R/{config,data_load_q,build_panel_q,estimate_qr,fit_skewt}.R
# ---------------------------------------------------------------------------

suppressMessages({library(data.table); library(quantreg); library(fixest); library(sn)})

# Raw NZ columns the user can supply (feed build_derived_q + direct predictors).
# `oil` is the world Brent price (USD/bbl); it is global, but supplying it on the
# NZ rows lets the IaR origin advance past the cached oil vintage (oil_infl_q is a
# predictor). Enter the published quarterly-average Brent for each new quarter.
NOWCAST_RAW_COLS <- c("rgdp", "cpi", "unemp", "strate", "policy", "ltrate",
                      "reer", "credit_gap", "credit_ratio", "hpi_r", "oil")
# Index/level series that need chain-splicing (log-level transforms / output gap /
# YoY). oil enters oil_infl_q as a YoY log change, so rebasing it at the overlap
# keeps a different source base from corrupting the YoY that straddles the join.
NOWCAST_INDEX_COLS <- c("rgdp", "cpi", "reer", "hpi_r", "oil")
NOWCAST_CSV <- file.path("data", "nz_latest.csv")

#' Load the most recent cached quarterly panel (dated snapshot).
.nowcast_load_cache <- function() {
  f <- list.files("data/cache", pattern = "^qmd_.*\\.rds$", full.names = TRUE)
  f <- f[!grepl("manifest", f)]
  if (!length(f)) stop("No quarterly cache in data/cache/. Run the pipeline first.")
  readRDS(f[which.max(file.mtime(f))])
}

#' Write a template CSV pre-filled with the last `n` cached NZ quarters.
nowcast_nz_template <- function(path = NOWCAST_CSV, n = 8L) {
  raw <- .nowcast_load_cache()
  nz  <- raw[iso == NZ_ISO][order(t_idx)]
  tail_nz <- utils::tail(nz, n)
  have <- intersect(NOWCAST_RAW_COLS, names(tail_nz))
  out <- tail_nz[, c("year", "quarter", ..have)]
  # append two blank future-quarter rows as a hint
  last <- tail_nz[.N]
  for (k in 1:2) {
    nk <- last$year * 4L + (last$quarter - 1L) + k
    blank <- as.list(rep(NA, length(have))); names(blank) <- have
    out <- rbind(out, data.table(year = nk %/% 4L, quarter = (nk %% 4L) + 1L,
                                 as.data.table(blank)))
  }
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  data.table::fwrite(out, path)
  message("Wrote template with last ", n, " cached NZ quarters -> ", path,
          "\nEdit it (add/extend rows with latest NZ data), then: Rscript R/nowcast_nz_q.R run")
  invisible(path)
}

#' Splice user index series onto the cached NZ level at the latest overlap.
.nowcast_splice <- function(cache_nz, user) {
  for (v in intersect(NOWCAST_INDEX_COLS, names(user))) {
    user[, (v) := as.numeric(get(v))]          # avoid integer-truncation on rescale
    uk <- user[!is.na(get(v)), .(t_idx, uv = get(v))]
    ck <- cache_nz[!is.na(get(v)), .(t_idx, cv = get(v))]
    ov <- merge(uk, ck, by = "t_idx")
    if (nrow(ov)) {
      anchor <- ov[which.max(t_idx)]
      factor <- anchor$cv / anchor$uv            # multiplicative (log) rebase
      if (is.finite(factor) && abs(log(factor)) > 1e-8)
        user[!is.na(get(v)), (v) := get(v) * factor]
    }
  }
  user
}

#' Build the extended NZ raw panel (cache + spliced manual rows).
.nowcast_extend <- function(path = NOWCAST_CSV) {
  if (!file.exists(path))
    stop("No ", path, " — run `Rscript R/nowcast_nz_q.R init` first.")
  raw  <- .nowcast_load_cache()
  user <- data.table::fread(path)
  if (!all(c("year", "quarter") %in% names(user)))
    stop("Template must have `year` and `quarter` columns.")
  user[, t_idx := year * 4L + (quarter - 1L)]
  cache_nz <- raw[iso == NZ_ISO]
  user <- .nowcast_splice(cache_nz, user)

  # overwrite / append NZ rows: for each (t_idx, col) take the user value when
  # present, else the cached value. Non-NZ countries are untouched.
  ucols <- intersect(NOWCAST_RAW_COLS, names(user))
  nz_ext <- merge(cache_nz, user[, c("t_idx", ..ucols)], by = "t_idx",
                  all = TRUE, suffixes = c("", ".u"))
  for (v in ucols) {
    uu <- paste0(v, ".u")
    if (uu %in% names(nz_ext)) {
      if (v %in% names(nz_ext)) nz_ext[, (v) := as.numeric(get(v))]  # match double RHS
      nz_ext[!is.na(get(uu)), (v) := get(uu)]
      nz_ext[, (uu) := NULL]
    }
  }
  nz_ext[, `:=`(iso = NZ_ISO, year = t_idx %/% 4L, quarter = (t_idx %% 4L) + 1L)]
  # align columns to the cached schema, then recombine with the other countries
  miss <- setdiff(names(raw), names(nz_ext)); for (m in miss) nz_ext[, (m) := NA]
  nz_ext <- nz_ext[, names(raw), with = FALSE]
  rbind(raw[iso != NZ_ISO], nz_ext)
}

#' Core: fit frozen models on the cache, predict at the manual NZ origin.
nowcast_nz <- function(path = NOWCAST_CSV, estimator = PRIMARY_ESTIMATOR,
                       taus = TAUS, verbose = TRUE) {
  raw_cache <- .nowcast_load_cache()
  raw_ext   <- .nowcast_extend(path)
  d_fit <- build_derived_q(raw_cache)          # FROZEN estimation data (cache only)
  d_org <- build_derived_q(raw_ext)            # origin predictors (incl. manual rows)
  last_fit <- max(d_fit$t_idx, na.rm = TRUE)
  efun <- .estimator_fun(estimator)

  rows <- list()
  for (mk in names(MODELS_Q)) {
    m <- MODELS_Q[[mk]]
    # latest NZ quarter in the extended data with ALL predictors present
    org <- nz_forecast_origin_q(d_org, m, last_idx = max(d_org$t_idx, na.rm = TRUE))
    if (!nrow(org)) { warning("No complete origin for ", mk); next }
    tail_alpha <- if (m$tail == "lower") 0.05 else 0.95
    prob_dir <- if (!is.null(m$prob_dir)) m$prob_dir else if (m$tail == "lower") "below" else "above"
    prob_fun <- if (prob_dir == "below") prob_below else prob_above

    if (verbose) {
      cat(sprintf("\n[%s] origin = %dQ%d  (predictors at origin:)\n",
                  mk, org$year, org$quarter))
      print(org[, c(m$predictors), with = FALSE])
    }

    for (h in HORIZONS_Q) {
      tab <- make_model_table_q(d_fit, m, h, last_idx = last_fit)   # frozen fit table
      fit_p <- efun(tab, "y_lead", m$predictors, taus)
      fit_n <- qr_nz(tab, "y_lead", m$predictors, taus)
      qp <- rearrange_quantiles(as.numeric(predict_quantiles(fit_p, org)))
      qn <- rearrange_quantiles(as.numeric(predict_quantiles(fit_n, org)))
      st_p <- fit_skewt(taus, qp, fit_probs = SKEWT_FIT_PROBS)
      st_n <- tryCatch(fit_skewt(taus, qn, fit_probs = SKEWT_FIT_PROBS),
                       error = function(e) NULL)
      odec <- org$year + (org$quarter - 1) / 4
      rows[[length(rows) + 1L]] <- data.table(
        model = mk, label = m$label, horizon_q = h,
        origin = sprintf("%dQ%d", org$year, org$quarter),
        forecast_dec = odec + h / 4,
        tail = m$tail,
        at_risk = at_risk(tail_alpha, st_p$params),
        median  = at_risk(0.50, st_p$params),
        nz_only_at_risk = if (!is.null(st_n)) at_risk(tail_alpha, st_n$params) else NA_real_,
        threshold_label = m$threshold_label,
        threshold_prob  = prob_fun(m$threshold, st_p$params),
        p_below_band = if (!is.null(m$band)) prob_below(m$band[["lo"]], st_p$params) else NA_real_,
        p_above_band = if (!is.null(m$band)) prob_above(m$band[["hi"]], st_p$params) else NA_real_,
        n_train = nrow(tab), n_countries = length(unique(tab$iso)))
    }
  }
  res <- data.table::rbindlist(rows)
  if (verbose) {
    cat("\n== NZ nowcast (frozen historical relationships) ==\n")
    print(res[, .(model, horizon_q, origin, forecast_dec,
                  at_risk = round(at_risk, 2), median = round(median, 2),
                  nz_only = round(nz_only_at_risk, 2),
                  thr_pct = round(100 * threshold_prob), n_train, n_countries)])
    if (any(!is.na(res$p_below_band))) {
      cat("\n== Inflation vs RBNZ 1-3% target band ==\n")
      print(res[!is.na(p_below_band),
                .(model, horizon_q, origin,
                  `P(infl<1%)` = round(100 * p_below_band),
                  `P(infl>3%)` = round(100 * p_above_band),
                  `P(out of band)` = round(100 * (p_below_band + p_above_band)))])
    }
  }
  invisible(res)
}

# --- CLI --------------------------------------------------------------------
if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  # resolve project root: this file lives in <root>/R/
  here <- tryCatch(dirname(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))),
                   error = function(e) "R")
  root <- normalizePath(file.path(if (length(here)) here else "R", ".."))
  setwd(root)
  for (f in c("config", "data_load_q", "build_panel_q", "estimate_qr", "fit_skewt",
              "forecast"))
    source(file.path("R", paste0(f, ".R")))
  mode <- if (length(args)) args[1] else "run"
  if (mode == "init") nowcast_nz_template()
  else                nowcast_nz(if (length(args) > 1) args[2] else NOWCAST_CSV)
}
