# ---------------------------------------------------------------------------
# data_load.R
# Download a pinned GMD version for the peer panel and cache it locally, so the
# pipeline is reproducible and re-runnable on a new release.
#
# Depends: globalmacrodata, data.table
# ---------------------------------------------------------------------------

#' Load the raw GMD panel for the configured countries & variables.
#' Caches to data/cache/gmd_<version>.rds; set refresh = TRUE to re-download.
load_gmd_panel <- function(version = GMD_VERSION,
                           countries = PANEL_COUNTRIES,
                           variables = RAW_VARS,
                           cache_dir = PATHS$cache,
                           refresh = FALSE) {
  if (!dir.exists(cache_dir)) dir.create(cache_dir, recursive = TRUE)
  cache_file <- file.path(cache_dir, sprintf("gmd_%s.rds", version))

  if (file.exists(cache_file) && !refresh) {
    dt <- readRDS(cache_file)
  } else {
    raw <- globalmacrodata::gmd(country = countries,
                                variables = variables,
                                version = version)
    dt <- data.table::as.data.table(raw)
    saveRDS(dt, cache_file)
  }

  # Standardise key column names (GMD uses ISO3 + year)
  nm <- names(dt)
  if (!"iso"  %in% nm && "ISO3"      %in% nm) data.table::setnames(dt, "ISO3", "iso")
  if (!"iso"  %in% nm && "countrycode" %in% nm) data.table::setnames(dt, "countrycode", "iso")
  if (!"year" %in% nm && "Year"      %in% nm) data.table::setnames(dt, "Year", "year")

  data.table::setkey(dt, iso, year)
  dt[order(iso, year)]
}

#' Quick coverage report: non-missing counts per variable, overall and for NZ.
gmd_coverage <- function(dt, variables = RAW_VARS) {
  present <- intersect(variables, names(dt))
  overall <- vapply(present, function(v) sum(!is.na(dt[[v]])), integer(1))
  nz <- dt[iso == NZ_ISO]
  nz_cnt <- vapply(present, function(v) sum(!is.na(nz[[v]])), integer(1))
  nz_rng <- vapply(present, function(v) {
    yy <- nz$year[!is.na(nz[[v]])]
    if (length(yy)) paste0(min(yy), "-", max(yy)) else "none"
  }, character(1))
  data.table::data.table(variable = present, n_all = overall,
                         n_nz = nz_cnt, nz_range = nz_rng)
}
