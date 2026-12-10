# ---------------------------------------------------------------------------
# Fiscal risk attribution at the current (2026) origin.
# For the deficit (OBEGAL) and debt (CCND) at-risk models, decompose TODAY's
# risk into per-predictor contributions, three complementary ways:
#   (1) level_contrib  exact additive split of the adverse-tail LEVEL (tau=0.95),
#                       in Treasury units (OBEGAL pp / CCND pp), vs a peer-mean baseline
#   (2) risk_contrib   tail-vs-median slice: (x0-xbar)*(beta(0.95)-beta(0.5)) -- the
#                       part that fattens/skews the bad tail rather than shifting the level
#   (3) shapley_pp     Shapley attribution of the headline PROBABILITY (skew-t + bridge
#                       Monte Carlo), in percentage points; sums to actual - baseline prob
# Reuses the frozen panel, bridges and MC probability from the shipped driver.
# ---------------------------------------------------------------------------
suppressMessages({ library(data.table); library(quantreg) })
OUT_CSV <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(OUT_CSV)) OUT_CSV <- "fiscal_risk_attribution.csv"

# Run from the repo root (beside at_risk_modelling/) or from inside the bundle.
# Anchor outputs at the invocation directory and stay in the bundle so both R/
# and data/cache (read later by load_panel) resolve. The top-level R/ is used
# when present (e.g. the dev tree), otherwise the shipped at_risk_modelling/.
invoke_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (!grepl("^(/|[A-Za-z]:)", OUT_CSV)) OUT_CSV <- file.path(invoke_dir, OUT_CSV)
if (!file.exists(file.path("R", "config.R"))) {
  if (file.exists(file.path("at_risk_modelling", "R", "config.R"))) setwd("at_risk_modelling")
  else stop("Cannot find the model pipeline: run from the repo root or at_risk_modelling/.")
}
for (f in c("config","data_load","build_panel","estimate_qr","fit_skewt","forecast","plots"))
  source(file.path("R", paste0(f, ".R")))
source(file.path("R","fiscal_deficit_debt_risk_nz.R"))   # guarded; defines bridges + MC
suppressMessages(try(fixest::setFixest_notes(FALSE), silent = TRUE))
NSIM_ATTR <- 50000L   # MC size for the (many) Shapley evals; seeded, consistent

p <- load_panel(); d_train <- p$train; d_full <- p$full
br_debt <- fit_debt_bridge(d_train)
br_def  <- fit_deficit_bridge(d_train)

HS <- 1:4
# linear predicted quantile vector for a predictor vector x (named by preds)
pq_of <- function(cf, fe, preds, x) {
  as.numeric(cf["(Intercept)", ] + fe + colSums(x[preds] * cf[preds, , drop = FALSE]))
}

attr_model <- function(mk) {
  m <- MODELS[[mk]]; preds <- m$predictors
  org <- nz_forecast_origin(d_full, m)
  x0  <- vapply(preds, function(p) as.numeric(org[[p]]), numeric(1)); names(x0) <- preds
  is_debt <- mk == "debt"
  br  <- if (is_debt) br_debt else br_def
  prob_fun <- if (is_debt) function(par) p_ccnd_below(MODELS$debt$threshold, par, br, nsim = NSIM_ATTR)
              else         function(par) p_obegal_above(0, par, br, nsim = NSIM_ATTR)
  # Treasury slope on a GMD-quantile contribution: CCND = a + b*gross ; OBEGAL = a - b*def
  tsl <- if (is_debt) br$b else -br$b
  ti  <- which(abs(TAUS - 0.95) < 1e-9); mi <- which(abs(TAUS - 0.5) < 1e-9)

  out <- list()
  for (h in HS) {
    tab <- make_model_table(d_train, m, h)
    fit <- qr_panel_canay(tab, "y_lead", preds, TAUS)
    cf  <- fit$coef; rownames(cf) <- c("(Intercept)", preds)
    fe  <- as.numeric(fit$country_fe["NZL"])
    xbar <- vapply(preds, function(p) mean(tab[[p]], na.rm = TRUE), numeric(1)); names(xbar) <- preds

    # (1)+(2) level and risk contributions in Treasury units
    b95 <- cf[preds, ti]; b50 <- cf[preds, mi]
    dev <- x0[preds] - xbar[preds]
    level_c <- tsl * dev * b95
    risk_c  <- tsl * dev * (b95 - b50)

    # actual + baseline quantile/prob
    pq_full <- rearrange_quantiles(pq_of(cf, fe, preds, x0))
    pq_base <- rearrange_quantiles(pq_of(cf, fe, preds, xbar))
    st_full <- fit_skewt(TAUS, pq_full, fit_probs = SKEWT_FIT_PROBS)
    st_base <- fit_skewt(TAUS, pq_base, fit_probs = SKEWT_FIT_PROBS)
    prob_full <- prob_fun(st_full$params); prob_base <- prob_fun(st_base$params)
    lvl_full  <- if (is_debt) ccnd_point(at_risk(0.95, st_full$params), br)
                 else         obegal_point(at_risk(0.95, st_full$params), br)
    lvl_base  <- if (is_debt) ccnd_point(at_risk(0.95, st_base$params), br)
                 else         obegal_point(at_risk(0.95, st_base$params), br)

    # (3) Shapley over predictors for the probability
    P <- length(preds); subs <- 0:(2^P - 1)
    vmemo <- new.env()
    vof <- function(mask) {
      key <- as.character(mask)
      if (!is.null(vmemo[[key]])) return(vmemo[[key]])
      sel <- as.logical(bitwAnd(mask, 2^(seq_len(P) - 1)) > 0)
      x <- xbar; x[preds[sel]] <- x0[preds[sel]]
      st <- tryCatch(fit_skewt(TAUS, rearrange_quantiles(pq_of(cf, fe, preds, x)),
                               fit_probs = SKEWT_FIT_PROBS), error = function(e) NULL)
      # Use best-effort params (consistent with how the headline prob is computed);
      # do not gate on $converged, or one flagged subset poisons every Shapley sum.
      v <- if (is.null(st) || is.null(st$params)) NA_real_ else prob_fun(st$params)
      assign(key, v, envir = vmemo); v
    }
    shap <- setNames(numeric(P), preds)
    fact <- factorial(0:P)
    for (k in seq_len(P)) {
      bit <- 2^(k - 1); tot <- 0
      for (mask in subs) {
        if (bitwAnd(mask, bit) != 0) next          # subsets WITHOUT k
        s_size <- sum(as.logical(bitwAnd(mask, 2^(seq_len(P) - 1)) > 0))
        w <- fact[s_size + 1] * fact[P - s_size] / fact[P + 1]
        tot <- tot + w * (vof(bitwOr(mask, bit)) - vof(mask))
      }
      shap[preds[k]] <- tot
    }

    out[[h]] <- data.table(
      model = mk, horizon = h, forecast_year = org$year + h, predictor = preds,
      x0 = round(x0[preds], 3), peer_mean = round(xbar[preds], 3), dev = round(dev, 3),
      beta95 = round(b95, 4),
      level_contrib = round(level_c, 3), risk_contrib = round(risk_c, 3),
      shapley_pp = round(100 * shap[preds], 2))
    # attach per-horizon scalars as attributes via a header row
    attr(out[[h]], "hdr") <- data.table(model=mk, horizon=h, forecast_year=org$year+h,
      atrisk_level = round(lvl_full,2), baseline_level = round(lvl_base,2),
      prob_pct = round(100*prob_full,1), baseline_prob_pct = round(100*prob_base,1),
      bridge_slope = round(br$b,3))
  }
  out
}

all_rows <- list(); hdrs <- list()
for (mk in c("deficit","debt")) {
  res <- attr_model(mk)
  for (h in HS) { all_rows[[length(all_rows)+1L]] <- res[[h]]
                  hdrs[[length(hdrs)+1L]] <- attr(res[[h]], "hdr") }
}
A <- rbindlist(all_rows); H <- rbindlist(hdrs)
fwrite(A, OUT_CSV)
fwrite(H, sub("\\.csv$", "_summary.csv", OUT_CSV))

## ---- console report -------------------------------------------------------
lab <- c(deficit="Total Crown OBEGAL  P(surplus)=P(OBEGAL>0)",
         debt="Core Crown Net Debt  P(CCND<40%)")
for (mk in c("deficit","debt")) {
  cat("\n========================================================================\n")
  cat(mk, " -- ", lab[[mk]], "\n", sep="")
  cat("========================================================================\n")
  for (h in HS) {
    hd <- H[model==mk & horizon==h]
    cat(sprintf("\n  t+%d (%d):  at-risk level = %.2f  (peer-mean baseline %.2f) ; headline prob = %.1f%%  (baseline %.1f%%)\n",
                h, hd$forecast_year, hd$atrisk_level, hd$baseline_level, hd$prob_pct, hd$baseline_prob_pct))
    sub <- A[model==mk & horizon==h][order(-abs(shapley_pp))]
    cat(sprintf("    %-11s %8s %8s %8s %12s %12s %10s\n",
                "predictor","x0","peer","dev","level(ppT)","risk(ppT)","shapley(pp)"))
    for (i in seq_len(nrow(sub)))
      cat(sprintf("    %-11s %8.3f %8.3f %8.3f %12.3f %12.3f %10.2f\n",
                  sub$predictor[i], sub$x0[i], sub$peer_mean[i], sub$dev[i],
                  sub$level_contrib[i], sub$risk_contrib[i], sub$shapley_pp[i]))
  }
}
cat("\nWrote", OUT_CSV, "and", sub("\\.csv$","_summary.csv",OUT_CSV), "\n")
cat("level/risk in Treasury pp (OBEGAL: + = toward surplus; CCND: + = higher net debt).\n")
cat("shapley_pp: contribution to the headline probability in points (sums to prob - baseline).\n")
