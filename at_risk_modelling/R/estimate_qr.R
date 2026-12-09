# ---------------------------------------------------------------------------
# estimate_qr.R
# Quantile-regression estimators for the at-risk models.
#
#   qr_nz()            NZ-only time-series quantile regression (benchmark)
#   qr_panel_canay()   Canay (2011) two-step fixed-effects panel QR  [PRIMARY]
#   qr_panel_dummy()   pooled QR with country dummies                [robustness]
#   qr_mmqr()          Machado & Santos Silva (2019) MM-QR with FE    [robustness]
#   predict_quantiles() common prediction interface
#   block_bootstrap_nz() within-country block bootstrap -> NZ quantile bands
#
# Conditional quantile target is y_{i,t+h}; predictors x_{i,t} are supplied
# already aligned (see build_panel.R). Fixed effects enter as a location shift,
# consistent with the panel GaR literature (IMF WP/18/180).
#
# Depends: quantreg, fixest, data.table
# ---------------------------------------------------------------------------

#' Fit pooled rq over a grid of taus. Returns a (p+1) x ntau coefficient matrix
#' (rows = intercept + predictors).
.rq_grid <- function(X, y, taus) {
  df <- as.data.frame(X)
  preds <- names(df)
  df[[".y"]] <- y
  f <- stats::as.formula(paste(".y ~", paste(sprintf("`%s`", preds), collapse = " + ")))
  # method = "fn" (Frisch-Newton interior point): same LP optimum as the default
  # "br" simplex but robust and fast on repeated refits. "br" can cycle/hang in
  # its Fortran inner loop on degenerate (collinear / heavily NA-trimmed) training
  # subsets — observed in the quarterly expanding-window backtest at h=4q/8q.
  fit <- quantreg::rq(f, tau = taus, data = df, method = "fn")
  cf <- coef(fit)
  if (is.null(dim(cf))) cf <- matrix(cf, ncol = length(taus))
  colnames(cf) <- paste0("tau", taus)
  list(coef = cf, preds = preds)
}

# --- NZ-only time-series benchmark -----------------------------------------
qr_nz <- function(dt, yvar, xvars, taus, iso_var = "iso", nz = "NZL") {
  d <- dt[get(iso_var) == nz]
  d <- d[stats::complete.cases(d[, c(yvar, xvars), with = FALSE])]
  if (nrow(d) < (length(xvars) + 5L))
    warning("Very few NZ observations (", nrow(d), ") for ", yvar, " QR.")
  g <- .rq_grid(d[, ..xvars], d[[yvar]], taus)
  structure(list(type = "nz", taus = taus, xvars = xvars,
                 coef = g$coef, n = nrow(d)), class = "qrmod")
}

# --- Canay (2011) two-step FE panel QR  [PRIMARY] --------------------------
qr_panel_canay <- function(dt, yvar, xvars, taus, group = "iso") {
  d <- dt[stats::complete.cases(dt[, c(yvar, xvars), with = FALSE])]
  f1 <- stats::as.formula(
    paste0("`", yvar, "` ~ ", paste(sprintf("`%s`", xvars), collapse = " + "),
           " | ", group))
  fe <- fixest::feols(f1, data = d)
  ahat <- fixest::fixef(fe)[[group]]              # country location effects
  d[, .ytil := get(yvar) - ahat[as.character(get(group))]]
  g <- .rq_grid(d[, ..xvars], d$.ytil, taus)
  structure(list(type = "canay", taus = taus, xvars = xvars, group = group,
                 coef = g$coef, country_fe = ahat, n = nrow(d)),
            class = "qrmod")
}

# --- Pooled QR with country dummies  [robustness] --------------------------
qr_panel_dummy <- function(dt, yvar, xvars, taus, group = "iso") {
  d <- dt[stats::complete.cases(dt[, c(yvar, xvars), with = FALSE])]
  d[[group]] <- factor(d[[group]])
  f <- stats::as.formula(
    paste0("`", yvar, "` ~ ", paste(sprintf("`%s`", xvars), collapse = " + "),
           " + ", group))
  fit <- quantreg::rq(f, tau = taus, data = as.data.frame(d), method = "fn")
  structure(list(type = "dummy", taus = taus, xvars = xvars, group = group,
                 fit = fit, levels = levels(d[[group]]), n = nrow(d)),
            class = "qrmod")
}

# --- Machado & Santos Silva (2019) MM-QR with FE  [robustness] -------------
# Location-scale model: Q_y(tau|x,i) = (a_i + d_i*q(tau)) + x'(b + g*q(tau)),
# with scale (d_i + x'g) > 0 and q(tau) the empirical tau-quantile of the
# standardized residuals.
qr_mmqr <- function(dt, yvar, xvars, taus, group = "iso") {
  d <- dt[stats::complete.cases(dt[, c(yvar, xvars), with = FALSE])]
  Xform <- paste(sprintf("`%s`", xvars), collapse = " + ")
  # Location step (within FE)
  loc <- fixest::feols(stats::as.formula(paste0("`", yvar, "` ~ ", Xform, " | ", group)),
                       data = d)
  a_i <- fixest::fixef(loc)[[group]]
  b   <- stats::coef(loc)
  d[, .resid := stats::residuals(loc)]
  d[, .absres := abs(.resid)]
  # Scale step (within FE on |resid|)
  sca <- fixest::feols(stats::as.formula(paste0(".absres ~ ", Xform, " | ", group)),
                       data = d)
  dd_i <- fixest::fixef(sca)[[group]]
  g    <- stats::coef(sca)
  Xmat <- as.matrix(d[, ..xvars])
  scale_hat <- dd_i[as.character(d[[group]])] + as.vector(Xmat %*% g)
  scale_hat[scale_hat <= 0] <- NA_real_         # guard against non-positive scale
  U <- d$.resid / scale_hat
  qtau <- stats::quantile(U, probs = taus, na.rm = TRUE, names = FALSE)
  structure(list(type = "mmqr", taus = taus, xvars = xvars, group = group,
                 a_i = a_i, b = b, d_i = dd_i, g = g, qtau = qtau, n = nrow(d)),
            class = "qrmod")
}

# --- Prediction interface ---------------------------------------------------
#' Predict conditional quantiles for rows of `newdata` (must contain the
#' predictor columns and, for panel models, the group/iso column).
#' Returns a matrix [nrow(newdata) x length(taus)].
predict_quantiles <- function(model, newdata, group = "iso") {
  taus  <- model$taus
  xvars <- model$xvars
  X <- as.matrix(as.data.frame(newdata)[, xvars, drop = FALSE])
  X1 <- cbind(`(Intercept)` = 1, X)

  if (model$type %in% c("nz")) {
    out <- X1 %*% model$coef                      # rows share common coef
    colnames(out) <- paste0("tau", taus); return(out)
  }
  if (model$type == "canay") {
    iso <- as.character(newdata[[group]])
    base <- X1 %*% model$coef                      # intercept + x'beta(tau)
    fe   <- model$country_fe[iso]
    out  <- sweep(base, 1, fe, "+")
    colnames(out) <- paste0("tau", taus); return(out)
  }
  if (model$type == "dummy") {
    # Build newdata with the right factor level and use predict.rq
    nd <- as.data.frame(newdata)
    nd[[group]] <- factor(nd[[group]], levels = model$levels)
    out <- stats::predict(model$fit, newdata = nd)
    out <- as.matrix(out); colnames(out) <- paste0("tau", taus); return(out)
  }
  if (model$type == "mmqr") {
    iso <- as.character(newdata[[group]])
    loc <- model$a_i[iso] + as.vector(X %*% model$b)
    scl <- model$d_i[iso] + as.vector(X %*% model$g)
    out <- outer(loc, rep(1, length(taus))) + outer(scl, model$qtau)
    colnames(out) <- paste0("tau", taus); return(out)
  }
  stop("Unknown model type: ", model$type)
}

#' Within-country block bootstrap for NZ predictive-quantile uncertainty.
#' Resamples contiguous time blocks within each country, refits `fit_fun`, and
#' returns a [R x ntau] matrix of predicted NZ quantiles at `nz_newdata`.
block_bootstrap_nz <- function(dt, fit_fun, nz_newdata, taus,
                               R = 500L, block = 4L, group = "iso",
                               time_var = "year", seed = 1L) {
  set.seed(seed)
  isos <- unique(dt[[group]])
  boot <- matrix(NA_real_, nrow = R, ncol = length(taus))
  for (r in seq_len(R)) {
    parts <- vector("list", length(isos))
    for (k in seq_along(isos)) {
      di <- dt[get(group) == isos[k]][order(get(time_var))]
      n <- nrow(di); if (n < block) { parts[[k]] <- di; next }
      nb <- ceiling(n / block)
      starts <- sample.int(n - block + 1L, nb, replace = TRUE)
      idx <- as.vector(vapply(starts, function(s) s:(s + block - 1L), integer(block)))
      parts[[k]] <- di[idx[seq_len(n)]]
    }
    dboot <- data.table::rbindlist(parts)
    m <- tryCatch(fit_fun(dboot), error = function(e) NULL)
    if (is.null(m)) next
    pq <- tryCatch(predict_quantiles(m, nz_newdata, group = group),
                   error = function(e) NULL)
    if (!is.null(pq)) boot[r, ] <- pq[1, ]
  }
  colnames(boot) <- paste0("tau", taus)
  boot[stats::complete.cases(boot), , drop = FALSE]
}
