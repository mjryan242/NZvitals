# ---------------------------------------------------------------------------
# data_load_q.R
# Quarterly data ingestion from DBnomics (rdbnomics) for the quarterly GaR/IaR
# track. Pulls IMF/IFS (GDP, CPI, unemployment, rates) and BIS (credit-to-GDP
# gap & ratio, real residential property prices, real REER, policy rate) per
# country, harmonises to (iso, year, quarter), and caches a date-stamped
# snapshot. DBnomics serves latest-vintage data (revised), so unlike the annual
# GMD track there is no pinned version: reproducibility rests on the snapshot
# cache + a manifest of the series pulled and the pull date.
#
# Depends: rdbnomics, data.table + R/config.R
# ---------------------------------------------------------------------------

#' Parse a DBnomics `original_period` vector ("1987-Q2" or "1994-01") -> y, q.
.qmd_yq <- function(op) {
  yr <- as.integer(substr(op, 1L, 4L))
  if (any(grepl("-Q", op))) {
    q <- as.integer(sub(".*-Q", "", op))
  } else {                                   # monthly "YYYY-MM"
    mo <- as.integer(substr(op, 6L, 7L))
    q  <- ((mo - 1L) %/% 3L) + 1L
  }
  list(year = yr, quarter = q)
}

#' Fetch one series spec for one ISO2 country; returns data.table(year,quarter,
#' value) or NULL. Handles IFS masks, BIS named dimensions, monthly->quarterly
#' aggregation, and index-vs-change selection for BIS property prices.
.qmd_fetch_one <- function(spec, iso2) {
  df <- tryCatch({
    if (spec$kind == "ifs") {
      rdbnomics::rdb(spec$provider, spec$dataset,
                     mask = paste("Q", iso2, spec$indicator, sep = "."))
    } else {
      dims <- c(spec$dims, stats::setNames(list(iso2), spec$country_dim))
      rdbnomics::rdb(spec$provider, spec$dataset, dimensions = dims)
    }
  }, error = function(e) NULL)
  if (is.null(df) || !nrow(df)) return(NULL)
  dt <- data.table::as.data.table(df)
  dt <- dt[!is.na(value)]
  if (!nrow(dt)) return(NULL)

  # Select a single series when the pull returns several (e.g. BIS WS_SPP
  # returns both a price index and a YoY %-change series). Keep the index:
  # index levels are strictly positive and large; %-changes go negative.
  if (length(unique(dt$series_code)) > 1L) {
    if (identical(spec$select, "index")) {
      pick <- dt[, .(score = stats::median(value, na.rm = TRUE),
                     neg = any(value < 0, na.rm = TRUE), n = .N), by = series_code]
      pick <- pick[neg == FALSE][order(-score, -n)]
      keep <- if (nrow(pick)) pick$series_code[1] else dt[, .N, by = series_code][order(-N)]$series_code[1]
    } else {
      keep <- dt[, .N, by = series_code][order(-N)]$series_code[1]   # longest
    }
    dt <- dt[series_code == keep]
  }

  yq <- .qmd_yq(dt$original_period)
  out <- data.table::data.table(year = yq$year, quarter = yq$quarter,
                                value = as.numeric(dt$value))
  if (!is.null(spec$monthly_agg)) {          # monthly -> quarterly mean
    out <- out[, .(value = mean(value, na.rm = TRUE)), by = .(year, quarter)]
  } else {
    out <- out[, .(value = value[1]), by = .(year, quarter)]         # de-dupe
  }
  out[order(year, quarter)]
}

#' Fetch one GLOBAL series (no country dimension) by its DBnomics id; returns
#' data.table(year, quarter, value) or NULL. Broadcast to all countries by the
#' caller. Monthly ids are averaged to quarterly when `monthly_agg` is set.
.qmd_fetch_global <- function(spec) {
  df <- tryCatch(rdbnomics::rdb(ids = spec$id), error = function(e) NULL)
  if (is.null(df) || !nrow(df)) return(NULL)
  dt <- data.table::as.data.table(df)[!is.na(value)]
  if (!nrow(dt)) return(NULL)
  yq  <- .qmd_yq(dt$original_period)
  out <- data.table::data.table(year = yq$year, quarter = yq$quarter,
                                value = as.numeric(dt$value))
  if (!is.null(spec$monthly_agg)) {
    out <- out[, .(value = mean(value, na.rm = TRUE)), by = .(year, quarter)]
  } else {
    out <- out[, .(value = value[1]), by = .(year, quarter)]
  }
  out[order(year, quarter)]
}

#' Load the full quarterly panel from DBnomics (or a dated cache).
#' Caches to data/cache/qmd_<YYYY-MM-DD>.rds and writes a manifest.
load_qmd_panel <- function(countries = PANEL_COUNTRIES_Q,
                           series = QMD_SERIES, iso2_map = QMD_ISO2,
                           cache_dir = PATHS$cache,
                           snapshot = format(Sys.Date()),
                           refresh = FALSE) {
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  cache_file <- file.path(cache_dir, sprintf("qmd_%s.rds", snapshot))
  if (file.exists(cache_file) && !refresh) return(readRDS(cache_file))

  is_global <- vapply(series, function(s) isTRUE(s$kind == "global"), logical(1))
  per_country <- series[!is_global]
  globals     <- series[is_global]

  long <- list()
  for (iso in countries) {
    iso2 <- iso2_map[[iso]]
    for (vn in names(per_country)) {
      s <- .qmd_fetch_one(per_country[[vn]], iso2)
      if (is.null(s)) next
      s[, `:=`(iso = iso, variable = vn)]
      long[[length(long) + 1L]] <- s
    }
  }
  # global series: pull once, broadcast the same values to every country
  for (vn in names(globals)) {
    g <- .qmd_fetch_global(globals[[vn]])
    if (is.null(g)) next
    for (iso in countries) {
      gi <- data.table::copy(g)[, `:=`(iso = iso, variable = vn)]
      long[[length(long) + 1L]] <- gi
    }
  }
  L <- data.table::rbindlist(long, use.names = TRUE)
  wide <- data.table::dcast(L, iso + year + quarter ~ variable, value.var = "value")
  wide[, t_idx := year * 4L + (quarter - 1L)]        # integer quarter counter
  data.table::setorder(wide, iso, t_idx)

  saveRDS(wide, cache_file)
  manifest <- data.table::data.table(
    snapshot = snapshot, pulled_at = as.character(Sys.time()),
    variable = names(series),
    source = vapply(series, function(s) paste(s$provider, s$dataset, sep = "/"), character(1)))
  data.table::fwrite(manifest, file.path(cache_dir, sprintf("qmd_%s_manifest.csv", snapshot)))
  wide[]
}

#' Coverage report: per variable, per country, first/last quarter and n obs.
#' Drives the PANEL_COUNTRIES_Q trimming decision.
qmd_coverage <- function(d, vars = names(QMD_SERIES)) {
  present <- intersect(vars, names(d))
  m <- data.table::melt(d, id.vars = c("iso", "year", "quarter", "t_idx"),
                        measure.vars = present, variable.name = "var")
  m <- m[!is.na(value)]
  cov <- m[, .(n = .N, first = min(year + (quarter - 1) / 4),
               last = max(year + (quarter - 1) / 4)), by = .(iso, var)]
  data.table::dcast(cov, iso ~ var, value.var = "n")
}
