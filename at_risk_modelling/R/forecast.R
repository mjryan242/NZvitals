# ---------------------------------------------------------------------------
# forecast.R
# Orchestration: for each model x horizon, fit the panel (primary) and NZ-only
# estimators, produce NZ predictive quantiles, smooth to a skew-t density,
# compute at-risk statistics with block-bootstrap bands, and assemble the
# in-sample NZ conditional-quantile path for the time-series fan chart.
#
# Depends: data.table + R/{estimate_qr,fit_skewt,build_panel,config}.R
# ---------------------------------------------------------------------------

#' Pick an estimator fitting function by name.
.estimator_fun <- function(name) {
  switch(name,
    canay = qr_panel_canay,
    dummy = qr_panel_dummy,
    mmqr  = qr_mmqr,
    stop("Unknown estimator: ", name))
}

#' Run one model at one horizon, looking the spec up in MODELS.
#' `origin_data` (default `d`) supplies the NZ forecast-origin row; pass a different
#' panel to train on `d` (e.g. cache-only, frozen) while conditioning the forecast
#' on an override-derived origin. See run_model_spec.
run_model <- function(d, model_key, h,
                      estimator = PRIMARY_ESTIMATOR,
                      taus = TAUS, boot_R = BOOT_R, do_boot = TRUE,
                      origin_data = d) {
  run_model_spec(d, MODELS[[model_key]], model_key, h,
                 estimator = estimator, taus = taus, boot_R = boot_R, do_boot = do_boot,
                 origin_data = origin_data)
}

#' Run one model at one horizon from an explicit spec `m` (list with label,
#' unit, target, agg, tail, predictors, threshold, threshold_label, optional
#' prob_dir). Returns a list of tidy results.
run_model_spec <- function(d, m, model_key, h,
                           estimator = PRIMARY_ESTIMATOR,
                           taus = TAUS, boot_R = BOOT_R, do_boot = TRUE,
                           origin_data = d) {
  tab <- make_model_table(d, m, h)        # TRAINING panel (frozen when d is cache-only)
  efun <- .estimator_fun(estimator)

  fit_panel <- efun(tab, "y_lead", m$predictors, taus)
  fit_nz    <- qr_nz(tab, "y_lead", m$predictors, taus)

  org <- nz_forecast_origin(origin_data, m)   # forecast origin (may be override-derived)
  pq_panel <- as.numeric(predict_quantiles(fit_panel, org))
  pq_nz     <- as.numeric(predict_quantiles(fit_nz, org))
  pq_panel <- rearrange_quantiles(pq_panel)
  pq_nz     <- rearrange_quantiles(pq_nz)

  st_panel <- fit_skewt(taus, pq_panel, fit_probs = SKEWT_FIT_PROBS)
  st_nz    <- tryCatch(fit_skewt(taus, pq_nz, fit_probs = SKEWT_FIT_PROBS),
                       error = function(e) NULL)
  # Surface an unusable headline fit instead of silently reporting its parameters.
  skewt_ok <- isTRUE(st_panel$converged) && is.finite(st_panel$sse) && st_panel$sse < 1e6
  if (!skewt_ok)
    warning(sprintf("skew-t fit for %s h=%d did not converge cleanly (sse=%.3g); interpret with care.",
                    model_key, h, st_panel$sse))

  tail_alpha <- if (m$tail == "lower") 0.05 else 0.95
  # Threshold-probability direction: defaults to the tail, but can be set
  # independently (e.g. a fiscal balance is a lower-tail risk, yet we report
  # P(surplus) = P(balance > 0), an upper-tail probability).
  prob_dir <- if (!is.null(m$prob_dir)) m$prob_dir else if (m$tail == "lower") "below" else "above"
  prob_fun <- if (prob_dir == "below") prob_below else prob_above

  # Block-bootstrap bands for the headline at-risk quantile. Bootstrap the SAME
  # statistic that is published (the at-risk quantile of the fitted skew-t
  # density), not the raw QR quantile column, so the band and the point estimate
  # refer to one object. Each replication is rearranged and re-smoothed.
  boot_ci <- c(NA_real_, NA_real_)
  if (do_boot) {
    fit_fun <- function(dboot) efun(dboot, "y_lead", m$predictors, taus)
    bb <- block_bootstrap_nz(tab, fit_fun, org, taus,
                             R = boot_R, block = BOOT_BLOCK)
    if (nrow(bb) > 10) {
      stat_r <- apply(bb, 1L, function(q) {
        qr <- rearrange_quantiles(as.numeric(q))
        st <- tryCatch(fit_skewt(taus, qr, fit_probs = SKEWT_FIT_PROBS),
                       error = function(e) NULL)
        if (is.null(st) || !isTRUE(st$converged)) NA_real_ else at_risk(tail_alpha, st$params)
      })
      stat_r <- stat_r[is.finite(stat_r)]
      if (length(stat_r) > 10L)
        boot_ci <- stats::quantile(stat_r, c(0.05, 0.95), na.rm = TRUE)
    }
  }

  # ---- tidy outputs -------------------------------------------------------
  quantiles <- data.table::data.table(
    model = model_key, horizon = h, tau = taus,
    panel = pq_panel, nz_only = pq_nz)

  dens_grid <- seq(min(pq_panel, pq_nz) - 3 * (pq_panel[length(taus)] - pq_panel[1]) / 6,
                   max(pq_panel, pq_nz) + 3 * (pq_panel[length(taus)] - pq_panel[1]) / 6,
                   length.out = 400)
  density <- data.table::data.table(
    model = model_key, horizon = h, x = dens_grid,
    pdf_panel = skewt_pdf(dens_grid, st_panel$params),
    pdf_nz    = if (!is.null(st_nz)) skewt_pdf(dens_grid, st_nz$params) else NA_real_)

  summary <- data.table::data.table(
    model = model_key, label = m$label, unit = m$unit, horizon = h,
    origin_year = org$year, forecast_year = org$year + h,
    tail = m$tail, estimator = estimator,
    at_risk = at_risk(tail_alpha, st_panel$params),
    at_risk_lo = boot_ci[1], at_risk_hi = boot_ci[2],
    median = at_risk(0.50, st_panel$params),
    nz_only_at_risk = if (!is.null(st_nz)) at_risk(tail_alpha, st_nz$params) else NA_real_,
    threshold = m$threshold, threshold_label = m$threshold_label,
    threshold_prob = prob_fun(m$threshold, st_panel$params),
    skewt_sse = st_panel$sse, skewt_ok = skewt_ok)

  coef_by_tau <- NULL
  if (estimator == "canay") {
    cf <- fit_panel$coef
    rownames(cf) <- c("(Intercept)", m$predictors)
    coef_by_tau <- data.table::as.data.table(cf, keep.rownames = "term")
    coef_by_tau[, `:=`(model = model_key, horizon = h)]
  }

  # In-sample NZ conditional-quantile path (for the time-series fan chart)
  nz_rows <- d[iso == NZ_ISO]
  nz_rows <- nz_rows[stats::complete.cases(nz_rows[, m$predictors, with = FALSE])]
  pq_path <- predict_quantiles(fit_panel, nz_rows)
  fan <- data.table::data.table(model = model_key, horizon = h,
                                origin_year = nz_rows$year,
                                target_year = nz_rows$year + h)
  for (j in seq_along(taus)) fan[[paste0("q", taus[j])]] <- pq_path[, j]

  list(summary = summary, quantiles = quantiles, density = density,
       coef_by_tau = coef_by_tau, fan = fan,
       fit_panel = fit_panel, fit_nz = fit_nz, origin = org,
       skewt_panel = st_panel$params,
       skewt_nz = if (!is.null(st_nz)) st_nz$params else NULL)
}

#' Run every model across every horizon; bind tidy tables for reporting.
run_all <- function(d, model_keys = names(MODELS), horizons = HORIZONS,
                    estimator = PRIMARY_ESTIMATOR, do_boot = TRUE) {
  res <- list()
  for (mk in model_keys) for (h in horizons) {
    key <- paste(mk, h, sep = "_h")
    message("Running ", MODELS[[mk]]$label, " (h=", h, ") ...")
    res[[key]] <- run_model(d, mk, h, estimator = estimator, do_boot = do_boot)
  }
  bind <- function(x) data.table::rbindlist(lapply(res, `[[`, x), fill = TRUE)
  list(
    results   = res,
    summary   = bind("summary"),
    quantiles = bind("quantiles"),
    density   = bind("density"),
    coef_by_tau = bind("coef_by_tau"),
    fan       = bind("fan"))
}
