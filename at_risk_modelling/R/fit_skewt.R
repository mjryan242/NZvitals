# ---------------------------------------------------------------------------
# fit_skewt.R
# Turn a set of fitted conditional quantiles into a smooth predictive density
# by fitting Azzalini's skew-t, following Adrian, Boyarchenko & Giannone (2019,
# "Vulnerable Growth") and Adrian et al. (IMF WP/18/180). The skew-t has four
# direct parameters: xi (location), omega (scale), alpha (slant), nu (d.o.f.),
# which pin down the first four moments of the predictive distribution.
#
# Depends: sn
# ---------------------------------------------------------------------------

#' Enforce monotone (non-crossing) quantiles via rearrangement
#' (Chernozhukov, Fernandez-Val & Galichon 2010).
rearrange_quantiles <- function(q) {
  sort(q, na.last = NA)
}

#' Objective: squared distance between skew-t quantiles and target quantiles.
#' Parameters are passed on an unconstrained scale and transformed here.
.skewt_obj <- function(par, probs, qtarget) {
  xi    <- par[1]
  omega <- exp(par[2])            # > 0
  alpha <- par[3]
  nu    <- 1 + exp(par[4])        # > 1 (keep a defined mean)
  qhat  <- tryCatch(
    sn::qst(probs, xi = xi, omega = omega, alpha = alpha, nu = nu,
            method = 2, tol = 1e-6),
    error = function(e) rep(NA_real_, length(probs))
  )
  if (anyNA(qhat) || any(!is.finite(qhat))) return(1e10)
  sum((qhat - qtarget)^2)
}

#' Fit a skew-t to a vector of conditional quantiles.
#'
#' @param probs numeric vector of probabilities (e.g. c(.05,.25,.5,.75,.95))
#' @param qvals fitted quantile values at those probabilities (same length)
#' @param fit_probs optional subset of `probs` to fit on (ABG use
#'   c(.05,.25,.75,.95)); default uses all supplied quantiles (overidentified,
#'   more robust).
#' @return list(params = c(xi, omega, alpha, nu), converged, sse, probs_fit)
fit_skewt <- function(probs, qvals, fit_probs = NULL) {
  stopifnot(length(probs) == length(qvals))
  ok <- is.finite(probs) & is.finite(qvals)
  probs <- probs[ok]; qvals <- qvals[ok]
  qvals <- rearrange_quantiles(qvals)
  probs <- sort(probs)

  if (!is.null(fit_probs)) {
    sel   <- probs %in% fit_probs
    pf    <- probs[sel]; qf <- qvals[sel]
  } else {
    pf <- probs; qf <- qvals
  }
  if (length(pf) < 4L)
    stop("Need at least 4 quantiles to identify the skew-t (location, scale, slant, df).")

  # Starting values from the target quantiles
  med   <- stats::approx(probs, qvals, xout = 0.5, rule = 2)$y
  iqr   <- diff(stats::approx(probs, qvals, xout = c(0.25, 0.75), rule = 2)$y)
  s0    <- max(iqr / 1.35, 1e-3)

  # Multi-start over slant and d.o.f. to avoid local minima (small grid: the
  # objective is smooth and fitting to 4 quantiles is well-behaved).
  alpha_grid <- c(-3, 0, 3)
  nu_grid    <- c(4, 12)
  best <- NULL
  for (a0 in alpha_grid) for (n0 in nu_grid) {
    start <- c(med, log(s0), a0, log(max(n0 - 1, 0.1)))
    fit <- tryCatch(
      stats::optim(start, .skewt_obj, probs = pf, qtarget = qf,
                   method = "Nelder-Mead",
                   control = list(maxit = 600, reltol = 1e-8)),
      error = function(e) NULL)
    if (!is.null(fit) && is.finite(fit$value)) {
      if (is.null(best) || fit$value < best$value) best <- fit
    }
    if (!is.null(best) && best$value < 1e-6) break   # essentially exact
  }
  if (is.null(best)) stop("skew-t fit failed to converge from all starts.")

  params <- c(xi    = best$par[1],
              omega = exp(best$par[2]),
              alpha = best$par[3],
              nu    = 1 + exp(best$par[4]))
  list(params = params,
       converged = best$convergence == 0,
       sse = best$value,
       probs_fit = pf)
}

#' Density, CDF, quantile and tail-probability helpers for a fitted skew-t.
skewt_pdf <- function(x, params)
  sn::dst(x, xi = params["xi"], omega = params["omega"],
          alpha = params["alpha"], nu = params["nu"])

skewt_cdf <- function(x, params)
  sn::pst(x, xi = params["xi"], omega = params["omega"],
          alpha = params["alpha"], nu = params["nu"], method = 2)

skewt_quantile <- function(p, params)
  sn::qst(p, xi = params["xi"], omega = params["omega"],
          alpha = params["alpha"], nu = params["nu"], method = 2)

#' P(Y <= threshold) under the fitted density (left-tail risk, e.g. growth).
prob_below <- function(threshold, params) skewt_cdf(threshold, params)

#' P(Y >= threshold) under the fitted density (right-tail risk, e.g. inflation,
#' deficit, debt).
prob_above <- function(threshold, params) 1 - skewt_cdf(threshold, params)

#' "Value at Risk" style quantile: the alpha-quantile of the predictive density
#' (e.g. 5% Growth-at-Risk = skewt_quantile(0.05); 95% Debt-at-Risk =
#' skewt_quantile(0.95)).
at_risk <- function(alpha, params) skewt_quantile(alpha, params)

#' Expected shortfall below (mean of the tail), computed by numeric integration.
expected_shortfall_below <- function(alpha, params) {
  var_a <- skewt_quantile(alpha, params)
  f <- function(x) x * skewt_pdf(x, params)
  num <- tryCatch(stats::integrate(f, -Inf, var_a)$value, error = function(e) NA_real_)
  num / alpha
}
