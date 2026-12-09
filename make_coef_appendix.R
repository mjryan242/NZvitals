# Extract panel-QR (Canay) coefficients beta(tau) for every documented at-risk
# model and emit a LaTeX appendix fragment. Frozen training panels only
# (cache-only), horizon h = 1. Run from the project root.
suppressMessages({ library(data.table); library(quantreg) })

TEX_OUT <- commandArgs(trailingOnly = TRUE)[1]
if (is.na(TEX_OUT)) TEX_OUT <- "coef_appendix.tex"

esc <- function(s) {                               # escape LaTeX specials
  s <- gsub("\\\\", "\\\\textbackslash{}", s)
  for (ch in c("_", "%", "&", "#")) s <- gsub(ch, paste0("\\", ch), s, fixed = TRUE)
  s
}
sg  <- function(x) ifelse(is.na(x), "", formatC(signif(x, 3), format = "g"))

## ---- annual pipeline ------------------------------------------------------
for (f in c("config", "data_load", "build_panel", "estimate_qr"))
  source(file.path("R", paste0(f, ".R")))

da <- build_derived(load_gmd_panel())             # cache-only frozen panel

## ---- quarterly pipeline (shares config) -----------------------------------
for (f in c("data_load_q", "build_panel_q"))
  source(file.path("R", paste0(f, ".R")))
qf <- list.files(file.path("data", "cache"), pattern = "^qmd_.*\\.rds$", full.names = TRUE)
raw_q <- readRDS(qf[which.max(file.mtime(qf))])   # newest cached quarterly panel
d_fit_q <- build_derived_q(raw_q)
last_fit_q <- max(d_fit_q$t_idx, na.rm = TRUE)

## ---- collect one coefficient table per model ------------------------------
make_tab <- function(scope, mk, m, tab) {
  fit <- qr_panel_canay(tab, "y_lead", m$predictors, TAUS)
  cf  <- fit$coef                                  # (1+p) x ntau: intercept + predictors
  rownames(cf) <- c("(Intercept)", m$predictors)
  cf  <- cf[m$predictors, , drop = FALSE]          # drop intercept
  sds <- vapply(m$predictors, function(p) stats::sd(tab[[p]], na.rm = TRUE), numeric(1))
  list(scope = scope, key = mk, label = m$label, unit = m$unit,
       tail = m$tail, taus = TAUS, coef = cf, sd = sds,
       n = nrow(tab), nc = length(unique(tab$iso)),
       tail_tau = if (m$tail == "lower") 0.05 else 0.95)
}

tabs <- list()
for (mk in names(MODELS)) {
  m <- MODELS[[mk]]
  tabs[[length(tabs) + 1L]] <- make_tab("Annual", mk, m, make_model_table(da, m, 1L))
}
for (mk in names(MODELS_Q)) {
  m <- MODELS_Q[[mk]]
  tabs[[length(tabs) + 1L]] <- make_tab("Quarterly", mk, m,
                                        make_model_table_q(d_fit_q, m, 1L, last_idx = last_fit_q))
}

## ---- emit LaTeX -----------------------------------------------------------
con <- file(TEX_OUT, open = "wt")
wl  <- function(...) cat(..., "\n", sep = "", file = con)

for (T in tabs) {
  taus <- T$taus; ntau <- length(taus)
  colspec <- paste0("l r ", paste(rep("r", ntau), collapse = " "))
  tailcol <- which(abs(taus - T$tail_tau) < 1e-9)
  wl("\\begin{table}[htbp]")
  wl("\\centering\\small")
  dn <- sub(" \\(quarterly\\)$", "", T$label)      # label already may carry the scope
  wl("\\caption{", esc(dn), " (", tolower(T$scope),
     ", $h=1$): panel quantile-regression slopes $\\hat\\beta(\\tau)$ by quantile. ",
     "Frozen cache panel, Canay FE estimator; $n=", T$n, "$ over ", T$nc,
     " countries. Target: \\texttt{", esc(T$unit), "}. The adverse tail is the ",
     T$tail, " tail ($\\tau=", sg(T$tail_tau),
     "$); multiply a slope by the predictor's SD to rank economic magnitude.}")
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
    cells <- vapply(seq_len(ntau), function(j) {
      v <- sg(T$coef[i, j])
      if (j == tailcol) paste0("\\textbf{", v, "}") else v
    }, character(1))
    wl(paste(c(paste0("\\texttt{", esc(pname), "}"), sg(T$sd[i]), cells),
             collapse = " & "), " \\\\")
  }
  wl("\\bottomrule")
  wl("\\end{tabular}")
  wl("\\end{table}")
  wl("")
}
close(con)
cat("Wrote", TEX_OUT, "with", length(tabs), "tables.\n")
