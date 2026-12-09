# ---------------------------------------------------------------------------
# build_panel.R
# Construct the analysis panel: derived predictors (growth rates, spreads, real
# rates, fiscal transforms) and h-ahead targets, all keyed by (iso, year).
#
# Sign note: GMD's `govdef_GDP` is a fiscal BALANCE (positive = surplus; corr
# +0.91 with revenue-expenditure). We define def_gdp = -govdef_GDP so a large
# DEFICIT is a large positive number and its risk sits in the UPPER tail.
#
# Depends: data.table
# ---------------------------------------------------------------------------

#' 100 * first difference of logs within an ordered series (annual growth %).
.dlog <- function(x) 100 * (log(x) - data.table::shift(log(x), 1L))

#' Build derived columns on the raw GMD panel.
build_derived <- function(dt) {
  d <- data.table::copy(dt)
  data.table::setorder(d, iso, year)

  d[, `:=`(
    g_rGDP = .dlog(rGDP),
    g_nGDP = .dlog(nGDP),
    g_rHPI = .dlog(rHPI),
    g_REER = .dlog(REER),
    g_M    = .dlog(M2)                       # M2 (broader coverage than M3)
  ), by = iso]

  # Unified short rate (coalesce short-term and policy rate to fill gaps)
  d[, short_rate := data.table::fcoalesce(strate, cbrate)]

  d[, `:=`(
    term_spread = ltrate - short_rate,       # slope of the yield curve
    real_srate  = short_rate - infl,         # real short rate
    real_M      = g_M - infl,                # real broad-money growth
    bal_gdp     = govdef_GDP,                # fiscal balance (+ = surplus)
    def_gdp     = -govdef_GDP,               # DEFICIT (+ = deficit)
    debt_gdp    = govdebt_GDP,
    r_minus_g   = ltrate - g_nGDP            # interest-growth differential
  )]

  d
}

#' Add the h-ahead target column `y_lead` for a given model spec.
#'   agg = "mean"  -> mean of target over t+1 .. t+h  (flows: growth, inflation)
#'   agg = "level" -> target value at t+h             (stocks: deficit, debt)
#' The lead is formed on a DENSE iso x year grid, so a row-shift always maps to the
#' exact calendar year t+h even when a country's panel has a gap year (a gap then
#' yields a missing outcome, which make_model_table drops, rather than silently
#' pulling the wrong year and defeating the t+h <= cutoff cap).
add_target_lead <- function(d, target, h, agg = c("mean", "level")) {
  agg <- match.arg(agg)
  d <- data.table::copy(d)
  grid <- data.table::CJ(iso = unique(d$iso),
                         year = seq.int(min(d$year), max(d$year)))
  dd <- merge(grid, d[, c("iso", "year", target), with = FALSE],
              by = c("iso", "year"), all.x = TRUE)
  data.table::setorder(dd, iso, year)
  if (agg == "level") {
    dd[, y_lead := data.table::shift(get(target), h, type = "lead"), by = iso]
  } else {
    # mean of leads 1..h (NA if any lead in the window is missing)
    leads <- lapply(seq_len(h), function(k)
      dd[, data.table::shift(get(target), k, type = "lead"), by = iso]$V1)
    dd[, y_lead := Reduce(`+`, leads) / h]
  }
  d <- merge(d, dd[, .(iso, year, y_lead)], by = c("iso", "year"), all.x = TRUE)
  data.table::setorder(d, iso, year)
  d
}

#' Assemble an estimation table for one model at one horizon:
#' columns iso, year, y_lead (target), the predictors, and the crisis dummies.
#' Training rows are restricted so the OUTCOME year is actual (t+h <= last_actual)
#' and to the configured sample window.
make_model_table <- function(d, model, h,
                             last_actual = LAST_ACTUAL_YEAR,
                             sample_start = SAMPLE_START) {
  dd <- add_target_lead(d, model$target, h, model$agg)
  keep <- c("iso", "year", "y_lead", model$predictors,
            intersect(c("BankingCrisis","SovDebtCrisis","CurrencyCrisis"), names(dd)))
  tab <- dd[, ..keep]
  tab <- tab[year >= sample_start & (year + h) <= last_actual]
  tab[stats::complete.cases(tab[, c("y_lead", model$predictors), with = FALSE])]
}

#' The forecast-origin row for NZ: latest ACTUAL year with all predictors
#' observed. Capped at `last_actual` so the forecast conditions only on actual
#' data, not IMF projection years, and is consistent across models. Uses
#' NZ_LAST_ACTUAL_YEAR (>= LAST_ACTUAL_YEAR when a manual override supplies newer
#' NZ actuals) so the NZ origin can advance without moving the training cap.
nz_forecast_origin <- function(d, model, nz = NZ_ISO, last_actual = NZ_LAST_ACTUAL_YEAR) {
  cols <- c("iso", "year", model$predictors)
  nzd <- d[iso == nz & year <= last_actual, ..cols]
  nzd <- nzd[stats::complete.cases(nzd[, model$predictors, with = FALSE])]
  nzd[which.max(year)]
}

#' Overlay a manual override of NZ's latest annual figures onto the raw GMD panel
#' BEFORE build_derived(). Lets the NZ fiscal forecast origin advance ahead of the
#' cached GMD release using official data (Treasury / Stats NZ / RBNZ), without a
#' GMD re-download.
#'
#' File (data/nz_fiscal_latest.csv): one row per year, columns `year` plus any of
#'   govdef_GDP, govdebt_GDP  (% GDP, as-is)
#'   unemp, infl, ltrate       (%, as-is)
#'   rGDP, nGDP                (levels; chain-spliced onto the GMD scale)
#' Level series need not match GMD's base year: they are multiplicatively rebased
#' at the latest year they overlap GMD actuals (<= LAST_ACTUAL_YEAR), so only the
#' year-on-year change you supply matters. Enter each level column as ONE
#' consistent source series across its rows (don't mix sources mid-column).
#'
#' Returns list(dt = overlaid panel, last_actual = latest overridden year with all
#' seven series present, or NA if no override).
apply_fiscal_override <- function(dt, path = FISCAL_OVERRIDE_CSV,
                                  orig_last_actual = LAST_ACTUAL_YEAR, nz = NZ_ISO) {
  if (is.null(path) || !file.exists(path))
    return(list(dt = dt, last_actual = NA_integer_))
  u <- data.table::fread(path)
  if (!"year" %in% names(u))
    stop("nz_fiscal_latest.csv must have a `year` column.", call. = FALSE)
  u <- u[!is.na(year)]
  if (!nrow(u)) return(list(dt = dt, last_actual = NA_integer_))
  if (anyDuplicated(u$year))
    stop("nz_fiscal_latest.csv has duplicate `year` rows: ",
         paste(sort(unique(u$year[duplicated(u$year)])), collapse = ", "),
         ". Keep one row per year.", call. = FALSE)

  d <- data.table::copy(data.table::as.data.table(dt))
  level_cols <- intersect(c("rGDP", "nGDP"), names(u))
  asis_cols  <- intersect(c("govdef_GDP", "govdebt_GDP", "unemp", "infl",
                            "ltrate", "cbrate", "strate"), names(u))
  all_cols <- c(level_cols, asis_cols)
  for (v in all_cols) u[[v]] <- suppressWarnings(as.numeric(u[[v]]))

  # chain-splice level series onto the GMD NZ level at the latest overlap year
  nzd <- d[iso == nz]
  for (v in level_cols) {
    uk <- u[is.finite(get(v)), .(year, uv = get(v))]
    ck <- nzd[is.finite(get(v)), .(year, cv = get(v))]
    ov <- merge(uk, ck, by = "year")
    anc <- ov[year <= orig_last_actual]
    if (!nrow(anc)) anc <- ov
    if (nrow(anc)) {
      a <- anc[which.max(year)]; f <- a$cv / a$uv
      if (is.finite(f)) u[is.finite(get(v)), (v) := get(v) * f]
    }
  }

  # upsert NZ values (append the row first if that year is absent)
  for (y in u$year) {
    if (!nrow(d[iso == nz & year == y]))
      d <- rbind(d, data.table::data.table(iso = nz, year = y), fill = TRUE)
    for (v in all_cols) {
      val <- u[year == y, get(v)]
      if (length(val) && is.finite(val)) d[iso == nz & year == y, (v) := val]
    }
  }
  data.table::setorder(d, iso, year)

  # New NZ-origin cap: the origin may advance beyond the actual cutoff ONLY for a
  # year where ALL SEVEN fiscal inputs are present AND finite in the override file.
  # (Intersecting with only the columns present would let a partial override, e.g.
  # just `year,infl`, advance the origin onto cached IMF/WEO projections.)
  required <- c("govdef_GDP", "govdebt_GDP", "rGDP", "nGDP", "unemp", "infl", "ltrate")
  missing_cols <- setdiff(required, names(u))
  if (length(missing_cols)) {
    message("Override will NOT advance the NZ origin beyond ", orig_last_actual,
            ": the file is missing column(s) ", paste(missing_cols, collapse = ", "),
            ". All of {", paste(required, collapse = ", "),
            "} are required to advance the origin.")
    cy <- integer(0)
  } else {
    ok <- stats::complete.cases(u[, ..required])
    cy <- u[ok, year]
    # Report exactly which inputs block the latest override year, if incomplete.
    top <- max(u$year)
    if (!(top %in% cy)) {
      row <- u[year == top]
      blk <- required[!vapply(required, function(v) is.finite(row[[v]][1]), logical(1))]
      message("Override year ", top, " does NOT advance the origin (origin stays <= ",
              orig_last_actual, "): non-finite input(s) ", paste(blk, collapse = ", "), ".")
    }
  }
  list(dt = d, last_actual = if (length(cy)) max(cy) else NA_integer_)
}
