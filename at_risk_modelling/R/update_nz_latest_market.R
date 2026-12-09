# ============================================================================
#  update_nz_latest_market.R
#  Helper for the quarterly refresh of data/nz_latest.csv (market columns).
#
#  Reads the three market source files in data/raw/ (RBNZ wholesale rates, RBNZ
#  real TWI, FRED WTI), collapses the daily data to quarterly averages, and
#  prints — for every quarter NOT yet in data/nz_latest.csv — the values ready
#  to paste into the market columns:
#        strate  policy  ltrate  reer  oil
#
#  * strate / policy / ltrate are entered AS-IS (percent).
#  * reer and oil are chain-spliced onto the existing nz_latest column so the
#    new quarters continue the same scale as the rows already in the file
#    (the RBNZ real-TWI base and the WTI level differ from the historical
#    BIS/Brent series, but the level is rebased at the latest overlap quarter;
#    only quarter-to-quarter changes matter to the model).
#
#  It does NOT touch rgdp / cpi / unemp — those come from Stats NZ and are
#  entered by hand (see RA_DATA_UPDATE_INSTRUCTIONS.md).
#
#  RUN:
#    Rscript R/update_nz_latest_market.R
#  If R reports that 'readxl'/'data.table' is not found, install them once:
#    install.packages(c("readxl","data.table"))
#  (In the main econ_vitals project, whose renv profile can hide user-library
#  packages, add --vanilla:  Rscript --vanilla R/update_nz_latest_market.R.
#  In the standalone at_risk_modelling bundle there is no renv, so plain
#  Rscript works.)
#
#  Source files expected in data/raw/ (download each quarter, overwrite):
#    hb2ir.xlsx  RBNZ table B2 "Wholesale interest rates" (daily), sheet "Data"
#                 col 2  Official Cash Rate (OCR)            id INM.MP1.N.nae   -> policy
#                 col 8  90-day bank bill yield              id INM.MB03.NZZF   -> strate
#                 col 12 10-year govt bond yield (secondary) id INM.MG110.NZZCF -> ltrate
#    twi.xlsx    RBNZ exchange-rate table (daily), sheet "Data"
#                 col 3  Real TWI                            id EXRT.MR41.NZB17 -> reer
#    wti_oil.csv FRED series DCOILWTICO (daily WTI spot, USD/bbl)
#                 columns: observation_date, DCOILWTICO                        -> oil
# ============================================================================

suppressMessages({
  ok <- requireNamespace("readxl", quietly = TRUE) &&
        requireNamespace("data.table", quietly = TRUE)
})
if (!ok) stop("Need packages 'readxl' and 'data.table'. Install with ",
              "install.packages(c(\"readxl\",\"data.table\")) and re-run with ",
              "Rscript --vanilla.", call. = FALSE)
suppressMessages({library(readxl); library(data.table)})

# --- locate the project root (folder that holds data/nz_latest.csv) ---------
# Walk up from a starting dir until we find data/nz_latest.csv (the project root).
.climb_for <- function(start) {
  d <- normalizePath(start, mustWork = FALSE)
  for (i in 1:8) {
    if (file.exists(file.path(d, "data", "nz_latest.csv"))) return(d)
    up <- dirname(d)
    if (identical(up, d)) break            # reached filesystem root
    d <- up
  }
  NA_character_
}
.root <- {
  a <- commandArgs(FALSE)
  f <- sub("^--file=", "", a[grep("^--file=", a)])
  cand <- c(if (length(f)) dirname(f), getwd())   # try script dir, then cwd
  hit  <- NA_character_
  for (s in cand) { hit <- .climb_for(s); if (!is.na(hit)) break }
  hit
}
if (is.na(.root))
  stop("Could not find data/nz_latest.csv in this folder or any parent. ",
       "Run from inside the econ_vitals project (the folder that contains ",
       "data/nz_latest.csv), e.g.  Rscript --vanilla R/update_nz_latest_market.R",
       call. = FALSE)
RAW <- file.path(.root, "data", "raw")
CSV <- file.path(.root, "data", "nz_latest.csv")
if (!dir.exists(RAW))
  stop("Found the project at ", .root, " but no ", RAW,
       " — put hb2ir.xlsx, twi.xlsx and wti_oil.csv in data/raw/.", call. = FALSE)

# --- column map for the two RBNZ workbooks (1-based worksheet columns) -------
COL_OCR    <- 2L    # INM.MP1.N.nae
COL_BILL90 <- 8L    # INM.MB03.NZZF
COL_BOND10 <- 12L   # INM.MG110.NZZCF
COL_RTWI   <- 3L    # EXRT.MR41.NZB17 (real TWI, in twi.xlsx)

# --- helpers ----------------------------------------------------------------
.tidx <- function(d) { y <- as.integer(format(d, "%Y"))
                       q <- (as.integer(format(d, "%m")) - 1L) %/% 3L + 1L
                       data.table(year = y, quarter = q, t = y * 4L + (q - 1L)) }
# quarterly mean of a daily series, with an observation count for completeness
.qavg <- function(dates, vals, nm) {
  ti <- .tidx(dates)
  dt <- data.table(ti, v = as.numeric(vals))[is.finite(v)]
  out <- dt[, .(v = mean(v), n = .N), by = .(t, year, quarter)][order(t)]
  setnames(out, c("v", "n"), c(nm, paste0("n_", nm)))
  out
}
.read_rbnz <- function(path, col, nm) {
  x <- as.data.frame(suppressMessages(
         read_excel(path, sheet = "Data", col_names = FALSE)))[-(1:5), ]
  d <- as.Date(as.numeric(x[[1]]), origin = "1899-12-30")
  .qavg(d, x[[col]], nm)
}

# --- read the three sources -------------------------------------------------
policy <- .read_rbnz(file.path(RAW, "hb2ir.xlsx"), COL_OCR,    "policy")
strate <- .read_rbnz(file.path(RAW, "hb2ir.xlsx"), COL_BILL90, "strate")
ltrate <- .read_rbnz(file.path(RAW, "hb2ir.xlsx"), COL_BOND10, "ltrate")
rtwi   <- .read_rbnz(file.path(RAW, "twi.xlsx"),   COL_RTWI,   "rtwi")
o   <- fread(file.path(RAW, "wti_oil.csv"))
wti <- .qavg(as.Date(o$observation_date), o[[2]], "wti")

mkt <- Reduce(function(a, b) merge(a, b, by = c("t", "year", "quarter"), all = TRUE),
              list(policy[, .(t, year, quarter, policy, n_policy)],
                   strate[, .(t, year, quarter, strate, n_strate)],
                   ltrate[, .(t, year, quarter, ltrate, n_ltrate)],
                   rtwi[,   .(t, year, quarter, rtwi,   n_rtwi)],
                   wti[,    .(t, year, quarter, wti,    n_wti)]))[order(t)]

# --- existing file: find the splice anchor and the quarters already present --
cur <- fread(CSV)
cur[, t := year * 4L + (quarter - 1L)]
last_t <- max(cur$t)

# NOTE ON SUBSTITUTE SERIES: `reer` is trained on the BIS real effective exchange
# rate and `oil` on Brent, but the live updates come from the RBNZ real TWI and
# FRED WTI respectively. They are chain-spliced by a SINGLE multiplicative ratio
# at the latest overlap quarter, so only the LEVEL matches at the join -- relative
# moves of the substitute can diverge from what the trained series would show.
# The checks below reject a one-point anchor and warn when the level ratio drifts.
splice_factor <- function(col_cur, col_raw, label) {
  cc <- cur[!is.na(get(col_cur)), .(t, cv = as.numeric(get(col_cur)))]
  rr <- mkt[!is.na(get(col_raw)), .(t, rv = get(col_raw))]
  ov <- merge(cc, rr, by = "t")
  if (nrow(ov) < 4L)
    stop("Only ", nrow(ov), " overlap quarter(s) to splice ", label,
         " (need >= 4 so the rebasing anchor is not a single-point fluke).", call. = FALSE)
  a <- ov[which.max(t)]
  tail_ov <- ov[order(-t)][seq_len(min(8L, .N))]      # recent level-ratio stability
  rr_ratio <- range(tail_ov$cv / tail_ov$rv)
  drift <- 100 * (rr_ratio[2] / rr_ratio[1] - 1)
  if (drift > 5)
    warning(sprintf("%s splice ratio drifts %.1f%% over the last %d overlap quarters; ",
                    label, drift, nrow(tail_ov)),
            "the substitute tracks the trained series only loosely -- interpret recent moves with care.")
  list(factor = a$cv / a$rv, at = cur[t == a$t, sprintf("%dQ%d", year, quarter)], drift = drift)
}
fr <- splice_factor("reer", "rtwi", "real TWI -> BIS REER")
fo <- splice_factor("oil",  "wti",  "WTI -> Brent")

mkt[, reer := round(rtwi * fr$factor, 3)]
mkt[, oil  := round(wti  * fo$factor, 4)]

# --- report -----------------------------------------------------------------
cat("project root : ", .root, "\n", sep = "")
cat("nz_latest ends: ", cur[t == last_t, sprintf("%dQ%d", year, quarter)], "\n", sep = "")
cat(sprintf("reer spliced onto %s (x%.5f, recent ratio drift %.1f%%); oil spliced onto %s (x%.5f, drift %.1f%%)\n",
            fr$at, fr$factor, fr$drift, fo$at, fo$factor, fo$drift))
cat("  (reer<-RBNZ real TWI stands in for BIS REER; oil<-FRED WTI for Brent; only the LEVEL is matched at the join.)\n\n")

# sanity: helper's spliced value at the anchor should equal the file's value
chk <- merge(cur[, .(t, year, quarter, reer, oil)],
             mkt[, .(t, reer_new = reer, oil_new = oil)], by = "t")
cat("Overlap check (file vs helper — should match on the last filled quarters):\n")
print(chk[t >= last_t - 3L, .(q = sprintf("%dQ%d", year, quarter),
                              reer, reer_new, oil, oil_new)])

new <- mkt[t > last_t & !is.na(policy) & !is.na(strate) & !is.na(ltrate) &
           !is.na(reer) & !is.na(oil)]
cat("\n================  NEW QUARTERS TO ADD  ================\n")
if (!nrow(new)) {
  cat("None — no complete new quarter in data/raw beyond ",
      cur[t == last_t, sprintf("%dQ%d", year, quarter)], ".\n", sep = "")
} else {
  cat("(n_* = daily obs in the quarter; a low count means the quarter is not",
      "complete yet — do not paste a partial quarter.)\n\n")
  print(new[, .(year, quarter,
                strate = round(strate, 3), policy = round(policy, 3),
                ltrate = round(ltrate, 3), reer, oil,
                n = pmin(n_policy, n_strate, n_ltrate, n_rtwi, n_wti))])
  cat("\nPaste-ready rows (fill rgdp,cpi,unemp from Stats NZ; leave",
      "credit_gap,credit_ratio,hpi_r blank):\n")
  cat("year,quarter,rgdp,cpi,unemp,strate,policy,ltrate,reer,",
      "credit_gap,credit_ratio,hpi_r,oil\n", sep = "")
  for (i in seq_len(nrow(new)))
    cat(sprintf("%d,%d,,,,%.3f,%.3f,%.3f,%.3f,,,,%.4f\n",
                new$year[i], new$quarter[i], new$strate[i], new$policy[i],
                new$ltrate[i], new$reer[i], new$oil[i]))
}
cat("\nDone.\n")
