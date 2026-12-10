# Extract panel-QR (Canay) coefficients beta(tau) for every documented at-risk
# model and emit a LaTeX appendix fragment, with within-country block-bootstrap
# significance stars. Frozen training panels only (cache-only), horizon h = 1.
# Run from the project root.  Stars: ** sig at 5%, * at 10% (two-sided), from a
# block bootstrap (R reps, 4-year blocks) of the Canay coefficients -- a cell is
# starred when 0 lies outside the corresponding bootstrap percentile interval.
suppressMessages({ library(data.table); library(quantreg) })

TEX_OUT <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(TEX_OUT)) TEX_OUT <- "coef_appendix.tex"
# BOOT_R and BOOT_BLOCK come from config.R (sourced below), matching the
# resampling used for the headline at-risk bands.

# Run from the repo root (beside at_risk_modelling/) or from inside the bundle.
# Write the output at the invocation directory; read the pipeline + caches from
# the bundle (the top-level R/ is used when present, e.g. the dev tree).
invoke_dir <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (!grepl("^(/|[A-Za-z]:)", TEX_OUT)) TEX_OUT <- file.path(invoke_dir, TEX_OUT)
if (!file.exists(file.path("R", "config.R"))) {
  if (file.exists(file.path("at_risk_modelling", "R", "config.R"))) setwd("at_risk_modelling")
  else stop("Cannot find the model pipeline: run from the repo root or at_risk_modelling/.")
}

esc <- function(s) {                               # escape LaTeX specials
  s <- gsub("\\\\", "\\\\textbackslash{}", s)
  for (ch in c("_", "%", "&", "#")) s <- gsub(ch, paste0("\\", ch), s, fixed = TRUE)
  s
}
sg  <- function(x) ifelse(is.na(x), "", formatC(signif(x, 3), format = "g"))

## ---- annual pipeline ------------------------------------------------------
for (f in c("config", "data_load", "build_panel", "estimate_qr"))
  source(file.path("R", paste0(f, ".R")))
suppressMessages(try(fixest::setFixest_notes(FALSE), silent = TRUE))

da <- build_derived(load_gmd_panel())             # cache-only frozen panel

## ---- quarterly pipeline (shares config) -----------------------------------
for (f in c("data_load_q", "build_panel_q"))
  source(file.path("R", paste0(f, ".R")))
qf <- list.files(file.path("data", "cache"), pattern = "^qmd_.*\\.rds$", full.names = TRUE)
raw_q <- readRDS(qf[which.max(file.mtime(qf))])   # newest cached quarterly panel
d_fit_q <- build_derived_q(raw_q)
last_fit_q <- max(d_fit_q$t_idx, na.rm = TRUE)

## ---- block bootstrap of the Canay coefficients ----------------------------
# Resamples contiguous time blocks within each country (mirrors block_bootstrap_nz),
# refits, and returns a [npred x ntau x R] array of predictor-slope draws.
boot_coef <- function(tab, preds, taus, time_var, R = BOOT_R, block = BOOT_BLOCK, seed = 1L) {
  set.seed(seed)
  isos <- unique(tab$iso)
  arr  <- array(NA_real_, dim = c(length(preds), length(taus), R),
                dimnames = list(preds, NULL, NULL))
  for (r in seq_len(R)) {
    parts <- vector("list", length(isos))
    for (k in seq_along(isos)) {
      di <- tab[iso == isos[k]][order(get(time_var))]
      n <- nrow(di); if (n < block) { parts[[k]] <- di; next }
      nb <- ceiling(n / block)
      starts <- sample.int(n - block + 1L, nb, replace = TRUE)
      idx <- as.vector(vapply(starts, function(s) s:(s + block - 1L), integer(block)))
      parts[[k]] <- di[idx[seq_len(n)]]
    }
    db <- data.table::rbindlist(parts)
    fit <- tryCatch(qr_panel_canay(db, "y_lead", preds, taus), error = function(e) NULL)
    if (is.null(fit)) next
    cf <- fit$coef; rownames(cf) <- c("(Intercept)", preds)
    arr[, , r] <- cf[preds, , drop = FALSE]
  }
  arr
}

# Percentile-based two-sided significance stars from the bootstrap draws.
star_of <- function(draws) {                       # draws: numeric vector over R
  d <- draws[is.finite(draws)]
  if (length(d) < 50L) return("")
  q <- stats::quantile(d, c(0.025, 0.05, 0.95, 0.975), names = FALSE)
  if (q[1] > 0 || q[4] < 0) return("**")           # 0 outside 95% interval
  if (q[2] > 0 || q[3] < 0) return("*")            # 0 outside 90% interval
  ""
}

## ---- collect one coefficient table per model ------------------------------
make_tab <- function(scope, mk, m, tab, time_var) {
  fit <- qr_panel_canay(tab, "y_lead", m$predictors, TAUS)
  cf  <- fit$coef; rownames(cf) <- c("(Intercept)", m$predictors)
  cf  <- cf[m$predictors, , drop = FALSE]
  sds <- vapply(m$predictors, function(p) stats::sd(tab[[p]], na.rm = TRUE), numeric(1))
  bc  <- boot_coef(tab, m$predictors, TAUS, time_var)
  stars <- matrix("", nrow = length(m$predictors), ncol = length(TAUS),
                  dimnames = list(m$predictors, NULL))
  for (i in seq_along(m$predictors)) for (j in seq_along(TAUS))
    stars[i, j] <- star_of(bc[i, j, ])
  list(scope = scope, key = mk, label = m$label, unit = m$unit,
       tail = m$tail, taus = TAUS, coef = cf, sd = sds, stars = stars,
       n = nrow(tab), nc = length(unique(tab$iso)),
       tail_tau = if (m$tail == "lower") 0.05 else 0.95)
}

tabs <- list()
for (mk in names(MODELS)) {
  m <- MODELS[[mk]]
  tabs[[length(tabs) + 1L]] <- make_tab("Annual", mk, m, make_model_table(da, m, 1L), "year")
}
for (mk in names(MODELS_Q)) {
  m <- MODELS_Q[[mk]]
  tabs[[length(tabs) + 1L]] <- make_tab("Quarterly", mk, m,
                                        make_model_table_q(d_fit_q, m, 1L, last_idx = last_fit_q),
                                        "t_idx")
}

## ---- emit LaTeX -----------------------------------------------------------
con <- file(TEX_OUT, open = "wt")
wl  <- function(...) cat(..., "\n", sep = "", file = con)
cell <- function(v, st, bold) {
  t <- if (nzchar(st)) paste0(v, "$^{", st, "}$") else v
  if (bold) paste0("\\textbf{", t, "}") else t
}

for (T in tabs) {
  taus <- T$taus; ntau <- length(taus)
  colspec <- paste0("l r ", paste(rep("r", ntau), collapse = " "))
  tailcol <- which(abs(taus - T$tail_tau) < 1e-9)
  dn <- sub(" \\(quarterly\\)$", "", T$label)
  wl("\\begin{table}[htbp]")
  wl("\\centering\\small")
  wl("\\caption{", esc(dn), " (", tolower(T$scope),
     ", $h=1$): panel quantile-regression slopes $\\hat\\beta(\\tau)$ by quantile. ",
     "Frozen cache panel, Canay FE estimator; $n=", T$n, "$ over ", T$nc,
     " countries. Target: \\texttt{", esc(T$unit), "}. The adverse tail is the ",
     T$tail, " tail ($\\tau=", sg(T$tail_tau),
     "$); multiply a slope by the predictor's SD to rank economic magnitude. ",
     "$^{**}$/$^{*}$: significant at 5\\%/10\\% (block bootstrap).}")
  wl("\\label{tab:coef-", T$key, "}")
  wl("\\begin{tabular}{", colspec, "}")
  wl("\\toprule")
  hdr <- c("Predictor", "SD", vapply(taus, function(t) {
    lab <- paste0("$\\tau{=}", sg(t), "$")
    if (abs(t - T$tail_tau) < 1e-9) paste0("\\textbf{", lab, "}") else lab
  }, character(1)))
  wl(paste(hdr, collapse = " & "), " \\\\")
  wl("\\midrule")
  for (i in seq_len(nrow(T$coef))) {
    pname <- rownames(T$coef)[i]
    cells <- vapply(seq_len(ntau), function(j)
      cell(sg(T$coef[i, j]), T$stars[i, j], j == tailcol), character(1))
    wl(paste(c(paste0("\\texttt{", esc(pname), "}"), sg(T$sd[i]), cells),
             collapse = " & "), " \\\\")
  }
  wl("\\bottomrule")
  wl("\\end{tabular}")
  wl("\\end{table}")
  wl("")
}
close(con)
cat("Wrote", TEX_OUT, "with", length(tabs), "tables (R =", BOOT_R, "bootstrap reps).\n")
