# ---------------------------------------------------------------------------
# statsnz_download.R
# Standalone, reusable downloader for two New Zealand macro series that are NOT
# (yet) in the keyed Aotearoa Data Explorer (ADE) API -- they remain published
# only as release CSVs on stats.govt.nz:
#
#   * Production GDP  -- real (chain volume), seasonally adjusted, quarterly,
#                        total economy (production measure).
#   * Net migration   -- estimated net migration (12/16-month rule), monthly,
#                        all citizenships / all ages / both sexes, + quarterly.
#   * Labour market   -- HLFS unemployment / participation / employment rates +
#                        employed persons (SA); LCI wage-rate index; QES average
#                        ordinary-time hourly earnings. (quarterly)
#   * Retail sales    -- total retail sales, value and volume, seasonally adj.
#   * CPI non-tradables -- non-tradables (and tradables) CPI index + inflation.
#
# Every series is pulled out of its release CSV by its Series_reference code, so
# adding more is just another row in STATSNZ_SERIES (see README_statsnz.txt).
# Labour & retail ship as release ZIPs (handled transparently); the HLFS CSV is
# large (~430MB unzipped) so that read is the slow one -- we read only 4 columns.
#
# It resolves the CURRENT release automatically from the durable Stats NZ
# "CSV files for download" index page (which always points at the latest GDP and
# International-migration CSVs), caches the raw CSV to data/cache/statsnz/ with a
# dated filename, parses the one series we want, and writes tidy CSVs to
# outputs/tables/ with a manifest. Re-running serves from the dated cache unless
# refresh = TRUE.
#
# This route needs NO API key -- the files are public downloads. (Your ADE
# subscription key, read elsewhere, is only for the keyed SDMX API, which carries
# census / productivity / population data but, as of 2026, NOT GDP or migration.
# When those migrate into ADE ~2027, swap these resolvers for ADE queries.)
#
# Deps: httr2, data.table.
# Usage:
#   Rscript R/statsnz_download.R            # pull everything, write tidy CSVs
#   Rscript R/statsnz_download.R --refresh  # force re-download (ignore cache)
#   Rscript R/statsnz_download.R --list     # just print the resolved source URLs
# Or source() it and call statsnz_production_gdp(), statsnz_net_migration(),
# statsnz_labour_market(), statsnz_retail_sales(), statsnz_cpi_nontradables().
# ---------------------------------------------------------------------------

suppressMessages({
  library(httr2)
  library(data.table)
})

# --- config -----------------------------------------------------------------
STATSNZ_HOST  <- "https://www.stats.govt.nz"
STATSNZ_INDEX <- paste0(STATSNZ_HOST, "/large-datasets/csv-files-for-download/")
# Fallback topic pages that link the latest release when the index page misses.
STATSNZ_TOPIC <- c(
  gdp       = paste0(STATSNZ_HOST, "/topics/gross-domestic-product/"),
  migration = paste0(STATSNZ_HOST, "/topics/migration")
)
STATSNZ_CACHE <- file.path("data", "cache", "statsnz")
STATSNZ_OUT   <- file.path("outputs", "tables")
STATSNZ_UA    <- "econ_vitals research data client"

# The one series we keep from each (large) release CSV.
#   GDP: Series_reference for "GDP(P), Chain volume, Seasonally adjusted, Total".
GDP_SERIES_REF <- "SNEQ.SG01RSC00B01"
GDP_GROUP_FALLBACK <- "Series, GDP(P), Chain volume, Seasonally adjusted, Total"

# --- extra themed series (labour / retail / CPI non-tradables) ---------------
# Each "dataset" resolves on the index page to a release ZIP or a direct CSV.
STATSNZ_DATASETS <- list(
  labour = list(pattern = "/assets/[^\"']*Labour-market-statistics[^\"']*/Download-data/[^\"']*\\.zip",  archive = TRUE),
  retail = list(pattern = "/assets/[^\"']*Retail-trade-survey[^\"']*/Download-data/[^\"']*\\.zip",        archive = TRUE),
  cpi    = list(pattern = "/assets/[^\"']*Consumers-price-index[^\"']*tradeables-and-non-tradeables\\.csv", archive = FALSE),
  # GDP as a standalone dataset so a GDP-only consumer (the fiscal macro helper)
  # never depends on resolving the unrelated migration release.
  gdp    = list(pattern = "/assets/[^\"']*Gross-domestic-product[^\"']*/Download-data/[^\"']*gross-domestic-product[^\"']*\\.csv",
                archive = FALSE,
                exclude = c("visualisation", "regional", "current-price", "supplementary")))

# Series we keep, by theme. ref = Series_reference (the only thing we filter on);
# member = regex for the CSV inside the release ZIP (NA for a direct-CSV dataset);
# yoy = add a 4-quarter %-change column (for levels/indexes; FALSE for rates).
STATSNZ_SERIES <- data.table::data.table(
  theme   = c(rep("labour_market", 6), rep("retail_sales", 2), rep("cpi_nontradables", 2)),
  name    = c("unemployment_rate_sa", "participation_rate_sa", "employment_rate_sa",
              "employed_persons_000_sa", "lci_all_salary_wage_index", "qes_avg_ord_hourly_nzd",
              "retail_sales_value_sa_nzdm", "retail_sales_volume_sa_nzdm",
              "cpi_nontradables_index", "cpi_tradables_index"),
  dataset = c(rep("labour", 6), rep("retail", 2), rep("cpi", 2)),
  member  = c(rep("hlfs-.*\\.csv", 4), "lci-.*\\.csv", "qes-.*\\.csv",
              rep("retail-trade-survey-.*\\.csv", 2), NA_character_, NA_character_),
  ref     = c("HLFQ.S1F3S", "HLFQ.S1E3S", "HLFQ.S1H3S", "HLFQ.S1A3S",
              "LCIQ.SD53Z9", "QEMQ.SAAZ9A", "RTTQ.SF91CS", "RTTQ.SF91KS",
              "CPIQ.SE9NS6500", "CPIQ.SE9NS6000"),
  yoy     = c(FALSE, FALSE, FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE))

# --- low-level HTTP ---------------------------------------------------------
.statsnz_req <- function(url) {
  req <- request(url)
  req <- req_headers(req, `User-Agent` = STATSNZ_UA)
  req <- req_retry(req, max_tries = 4, backoff = function(i) min(2^i, 20))
  req
}

.statsnz_get_text <- function(url) {
  resp <- req_perform(.statsnz_req(url))
  resp_body_string(resp)
}

# Decode the HTML-entity-escaped JSON that Stats NZ embeds in the page shell.
.statsnz_decode <- function(html) {
  html <- gsub("&quot;", '"', html, fixed = TRUE)
  html <- gsub("\\/",   "/",  html, fixed = TRUE)
  html
}

# --- resolve current release CSV URLs --------------------------------------
#' Return absolute URLs (and release labels) for the latest GDP and net-migration
#' download CSVs, resolved from the durable CSV index page (topic-page fallback).
statsnz_resolve <- function(verbose = TRUE) {
  idx <- tryCatch(.statsnz_decode(.statsnz_get_text(STATSNZ_INDEX)),
                  error = function(e) "")

  pick <- function(html, regex, exclude = character()) {
    hits <- unique(regmatches(html, gregexpr(regex, html, perl = TRUE))[[1]])
    for (ex in exclude) hits <- hits[!grepl(ex, hits, ignore.case = TRUE)]
    if (length(hits)) hits[1] else NA_character_
  }

  gdp <- pick(idx,
    "/assets/[^\"']*Gross-domestic-product[^\"']*/Download-data/[^\"']*gross-domestic-product[^\"']*\\.csv",
    exclude = c("visualisation", "regional", "current-price", "supplementary"))
  mig <- pick(idx,
    "/assets/[^\"']*International-migration[^\"']*/Download-data/[^\"']*estimated-migration-by-age-and-sex\\.csv")

  # Fallback: walk the topic page to the latest release, then its Download-data.
  resolve_via_topic <- function(topic_url, rel_regex, file_regex, exclude = character()) {
    html <- tryCatch(.statsnz_decode(.statsnz_get_text(topic_url)), error = function(e) "")
    rel  <- unique(regmatches(html, gregexpr(rel_regex, html, perl = TRUE))[[1]])
    if (!length(rel)) return(NA_character_)
    rel_html <- tryCatch(.statsnz_decode(.statsnz_get_text(paste0(STATSNZ_HOST, rel[1]))),
                         error = function(e) "")
    hits <- unique(regmatches(rel_html, gregexpr(file_regex, rel_html, perl = TRUE))[[1]])
    for (ex in exclude) hits <- hits[!grepl(ex, hits, ignore.case = TRUE)]
    if (length(hits)) hits[1] else NA_character_
  }
  if (is.na(gdp)) gdp <- resolve_via_topic(STATSNZ_TOPIC[["gdp"]],
    "/information-releases/gross-domestic-product-[^\"']*",
    "/assets/[^\"']*Gross-domestic-product[^\"']*\\.csv",
    exclude = c("visualisation", "regional", "current-price", "supplementary"))
  if (is.na(mig)) mig <- resolve_via_topic(STATSNZ_TOPIC[["migration"]],
    "/information-releases/international-migration-[^\"']*",
    "/assets/[^\"']*International-migration[^\"']*estimated-migration-by-age-and-sex\\.csv")

  if (is.na(gdp)) stop("Could not resolve the latest GDP CSV from stats.govt.nz.")
  if (is.na(mig)) stop("Could not resolve the latest international-migration CSV from stats.govt.nz.")

  rel_label <- function(u) {
    m <- regmatches(u, regexpr("/Uploads/[^/]+/([^/]+)/Download-data", u, perl = TRUE))
    if (length(m)) sub(".*/Uploads/[^/]+/([^/]+)/Download-data", "\\1", m) else NA_character_
  }
  out <- list(
    gdp = paste0(STATSNZ_HOST, gdp), migration = paste0(STATSNZ_HOST, mig),
    gdp_release = rel_label(gdp), migration_release = rel_label(mig))
  if (verbose) {
    cat("Resolved GDP       :", out$gdp_release, "\n  ", out$gdp, "\n")
    cat("Resolved migration :", out$migration_release, "\n  ", out$migration, "\n")
  }
  out
}

# --- dated-cache download ----------------------------------------------------
.statsnz_cache_csv <- function(url, refresh = FALSE) {
  if (!dir.exists(STATSNZ_CACHE)) dir.create(STATSNZ_CACHE, recursive = TRUE)
  base <- sub("\\.csv$", "", basename(url))
  dest <- file.path(STATSNZ_CACHE, sprintf("%s_%s.csv", base, format(Sys.Date())))
  if (file.exists(dest) && !refresh) return(dest)
  resp <- req_perform(.statsnz_req(url), path = dest)
  if (resp_status(resp) != 200L) {
    if (file.exists(dest)) unlink(dest)
    stop("Download failed (", resp_status(resp), "): ", url)
  }
  dest
}

# --- GDP ---------------------------------------------------------------------
#' Real (chain-volume), seasonally adjusted, quarterly production GDP (NZ total).
#' Returns data.table(date, year, quarter, series_reference, gdp_chainvol_sa_nzdmillion,
#' qoq_pct_ann, yoy_pct, status).
statsnz_production_gdp <- function(refresh = FALSE, url = NULL) {
  if (is.null(url)) url <- statsnz_resolve(verbose = FALSE)$gdp
  path <- .statsnz_cache_csv(url, refresh = refresh)
  raw  <- fread(path)
  d <- raw[Series_reference == GDP_SERIES_REF]
  if (!nrow(d)) d <- raw[Group == GDP_GROUP_FALLBACK]      # survive a ref re-code
  if (!nrow(d)) stop("GDP series not found in ", basename(path),
                     " (ref ", GDP_SERIES_REF, ").")
  # Period is numeric YYYY.MM with MM in {03,06,09,12} (quarter-end month).
  per <- as.numeric(d$Period)
  yr  <- as.integer(floor(per))
  mm  <- as.integer(round((per - yr) * 100))
  d[, `:=`(year = yr, quarter = mm %/% 3L,
           date = as.Date(sprintf("%d-%02d-01", yr, mm)),
           value = as.numeric(Data_value))]
  out <- d[, .(date, year, quarter, series_reference = Series_reference,
               gdp_chainvol_sa_nzdmillion = value, status = STATUS)]
  setorder(out, date)
  out[, qoq_pct_ann := 400 * (log(gdp_chainvol_sa_nzdmillion) -
                              shift(log(gdp_chainvol_sa_nzdmillion), 1L))]
  out[, yoy_pct := 100 * (log(gdp_chainvol_sa_nzdmillion) -
                          shift(log(gdp_chainvol_sa_nzdmillion), 4L))]
  attr(out, "source_url") <- url
  out[]
}

# --- net migration -----------------------------------------------------------
#' Estimated NET migration (12/16-month rule), all citizenships/ages/sexes.
#' Returns list(monthly = data.table(date, year, month, net, status),
#'              quarterly = data.table(year, quarter, date, net, nmonths)).
statsnz_net_migration <- function(refresh = FALSE, url = NULL) {
  if (is.null(url)) url <- statsnz_resolve(verbose = FALSE)$migration
  path <- .statsnz_cache_csv(url, refresh = refresh)
  raw  <- fread(path)
  net <- raw[direction == "Net" & sex == "TOTAL" & age == "TOTAL"]
  if (!nrow(net)) stop("Net/TOTAL/TOTAL rows not found in ", basename(path), ".")
  # If multiple release vintages ever appear for a month, keep the latest.
  setorder(net, year_month, month_of_release)
  net <- net[, .SD[.N], by = year_month]
  net[, `:=`(year  = as.integer(substr(year_month, 1, 4)),
             month = as.integer(substr(year_month, 6, 7)),
             date  = as.Date(paste0(year_month, "-01")),
             net   = as.numeric(estimate))]
  monthly <- net[, .(date, year, month, net, status)]
  setorder(monthly, date)
  monthly[, series := "net_migration_12_16_rule"]

  qd <- copy(monthly)
  qd[, quarter := (month - 1L) %/% 3L + 1L]
  quarterly <- qd[, .(net = sum(net), nmonths = .N), by = .(year, quarter)][nmonths == 3L]
  quarterly[, date := as.Date(sprintf("%d-%02d-01", year, quarter * 3L))]
  setorder(quarterly, date)

  res <- list(monthly = monthly[], quarterly = quarterly[])
  attr(res, "source_url") <- url
  res
}

# --- themed series: resolve / unzip / extract --------------------------------
# Memoise the index page so one run resolves it once.
.statsnz_idx_env <- new.env(parent = emptyenv())
.statsnz_index <- function(refresh = FALSE) {
  if (is.null(.statsnz_idx_env$html) || refresh)
    .statsnz_idx_env$html <- tryCatch(.statsnz_decode(.statsnz_get_text(STATSNZ_INDEX)),
                                      error = function(e) "")
  .statsnz_idx_env$html
}

#' Resolve a dataset key (see STATSNZ_DATASETS) to its current download URL.
.statsnz_resolve_dataset <- function(key) {
  spec <- STATSNZ_DATASETS[[key]]
  if (is.null(spec)) stop("Unknown dataset: ", key)
  html <- .statsnz_index()
  hits <- unique(regmatches(html, gregexpr(spec$pattern, html, perl = TRUE))[[1]])
  if (!is.null(spec$exclude))
    for (ex in spec$exclude) hits <- hits[!grepl(ex, hits, ignore.case = TRUE)]
  if (!length(hits)) stop("Could not resolve dataset '", key, "' on the index page.")
  u <- hits[1]
  m <- regmatches(u, regexpr("/Uploads/[^/]+/([^/]+)/Download-data", u, perl = TRUE))
  list(url = paste0(STATSNZ_HOST, u), archive = isTRUE(spec$archive),
       release = if (length(m)) sub(".*/Uploads/[^/]+/([^/]+)/Download-data", "\\1", m) else NA_character_)
}

#' Download a release ZIP (dated cache) and extract just the member CSV we need.
.statsnz_cache_member <- function(url, member_regex, refresh = FALSE) {
  if (!dir.exists(STATSNZ_CACHE)) dir.create(STATSNZ_CACHE, recursive = TRUE)
  base  <- sub("\\.zip$", "", basename(url))
  zipf  <- file.path(STATSNZ_CACHE, sprintf("%s_%s.zip", base, format(Sys.Date())))
  exdir <- file.path(STATSNZ_CACHE, sprintf("%s_%s", base, format(Sys.Date())))
  if (!file.exists(zipf) || refresh) {
    resp <- req_perform(.statsnz_req(url), path = zipf)
    if (resp_status(resp) != 200L) { unlink(zipf); stop("ZIP download failed (", resp_status(resp), "): ", url) }
  }
  inner <- utils::unzip(zipf, list = TRUE)$Name
  inner <- inner[grepl(member_regex, basename(inner), ignore.case = TRUE)]
  if (!length(inner)) stop("No member matching /", member_regex, "/ in ", basename(zipf))
  target <- file.path(exdir, inner[1])
  if (!file.exists(target) || refresh) utils::unzip(zipf, files = inner[1], exdir = exdir)
  target
}

#' Extract quarterly series by Series_reference from any Stats NZ release CSV.
#' Reads only the 4 shared columns, so it stays light even on the 430MB HLFS CSV.
.yoy <- function(x) 100 * (x / data.table::shift(x, 4L) - 1)
.statsnz_extract <- function(path, refs) {
  raw <- fread(path, select = c("Series_reference", "Period", "Data_value", "STATUS"))
  d <- raw[Series_reference %chin% refs]
  if (!nrow(d)) stop("None of the requested refs found in ", basename(path))
  per <- as.numeric(d$Period)
  yr  <- as.integer(floor(per)); mm <- as.integer(round((per - yr) * 100))
  d[, `:=`(year = yr, quarter = mm %/% 3L,
           date = as.Date(sprintf("%d-%02d-01", yr, mm)), value = as.numeric(Data_value))]
  d[, .(series_reference = Series_reference, date, year, quarter, value, status = STATUS)]
}

#' Build a wide quarterly table for one theme in STATSNZ_SERIES, reading each
#' source file once and adding a *_yoy_pct column where flagged.
statsnz_theme <- function(theme, refresh = FALSE) {
  th <- theme
  spec <- STATSNZ_SERIES[theme == th]
  if (!nrow(spec)) stop("Unknown theme: ", theme)
  resolved <- lapply(unique(spec$dataset), .statsnz_resolve_dataset)
  names(resolved) <- unique(spec$dataset)

  grp <- unique(spec[, .(dataset, member)])
  parts <- vector("list", nrow(grp))
  for (i in seq_len(nrow(grp))) {
    ds <- grp$dataset[i]; mb <- grp$member[i]; r <- resolved[[ds]]
    path <- if (r$archive) .statsnz_cache_member(r$url, mb, refresh)
            else           .statsnz_cache_csv(r$url, refresh)
    refs <- spec[dataset == ds & (if (is.na(mb)) is.na(member) else member == mb)]$ref
    long <- .statsnz_extract(path, refs)
    long[, name := spec$name[match(series_reference, spec$ref)]]
    parts[[i]] <- long
  }
  long <- rbindlist(parts)
  wide <- dcast(long, date + year + quarter ~ name, value.var = "value")
  setorder(wide, date)
  for (i in seq_len(nrow(spec)))
    if (isTRUE(spec$yoy[i]) && spec$name[i] %in% names(wide))
      wide[, (paste0(spec$name[i], "_yoy_pct")) := .yoy(get(spec$name[i]))]
  setattr(wide, "source_url", resolved[[1]]$url)
  setattr(wide, "release",    resolved[[1]]$release)
  wide[]
}

statsnz_labour_market    <- function(refresh = FALSE) statsnz_theme("labour_market", refresh)
statsnz_retail_sales     <- function(refresh = FALSE) statsnz_theme("retail_sales", refresh)
statsnz_cpi_nontradables <- function(refresh = FALSE) statsnz_theme("cpi_nontradables", refresh)

# --- writers / manifest ------------------------------------------------------
.statsnz_manifest <- function(name, url, release, dt) {
  if (!dir.exists(STATSNZ_OUT)) dir.create(STATSNZ_OUT, recursive = TRUE)
  dcol <- if ("date" %in% names(dt)) as.character(range(dt$date)) else c(NA, NA)
  row <- data.table(dataset = name, source_url = url, release = release,
                    pulled_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                    n_obs = nrow(dt), date_from = dcol[1], date_to = dcol[2])
  mf <- file.path(STATSNZ_OUT, "statsnz_manifest.csv")
  old <- if (file.exists(mf))
    fread(mf, colClasses = list(character = c("date_from", "date_to"))) else NULL
  old <- if (!is.null(old)) old[dataset != name] else NULL   # replace this dataset's row
  fwrite(rbindlist(list(old, row), use.names = TRUE, fill = TRUE), mf)
}

statsnz_write <- function(dt, name, url = attr(dt, "source_url"), release = NA_character_) {
  if (!dir.exists(STATSNZ_OUT)) dir.create(STATSNZ_OUT, recursive = TRUE)
  f <- file.path(STATSNZ_OUT, sprintf("statsnz_%s.csv", name))
  fwrite(dt, f)
  .statsnz_manifest(name, url, release, dt)
  f
}

# --- CLI --------------------------------------------------------------------
if (sys.nframe() == 0L) {
  args <- commandArgs(trailingOnly = TRUE)
  here <- tryCatch(dirname(sub("^--file=", "",
            grep("^--file=", commandArgs(FALSE), value = TRUE))),
            error = function(e) "R")
  root <- normalizePath(file.path(if (length(here)) here else "R", ".."))
  setwd(root)

  refresh <- "--refresh" %in% args
  src <- statsnz_resolve(verbose = TRUE)
  if ("--list" %in% args) { cat("\n(--list: resolved only, nothing downloaded)\n"); quit(save = "no") }

  cat("\nDownloading production GDP ...\n")
  gdp <- statsnz_production_gdp(refresh = refresh, url = src$gdp)
  fg <- statsnz_write(gdp, "production_gdp", url = src$gdp, release = src$gdp_release)
  cat("  ", nrow(gdp), "quarters,", as.character(min(gdp$date)), "->", as.character(max(gdp$date)),
      "| latest level", tail(gdp$gdp_chainvol_sa_nzdmillion, 1),
      "($m, chain-vol SA) ->", fg, "\n")

  cat("\nDownloading net migration ...\n")
  mig <- statsnz_net_migration(refresh = refresh, url = src$migration)
  fm <- statsnz_write(mig$monthly,   "net_migration_monthly",   url = src$migration, release = src$migration_release)
  fq <- statsnz_write(mig$quarterly, "net_migration_quarterly", url = src$migration, release = src$migration_release)
  cat("  monthly:", nrow(mig$monthly), "months ->", fm, "\n")
  cat("  quarterly:", nrow(mig$quarterly), "quarters | latest net",
      tail(mig$quarterly$net, 1), "->", fq, "\n")

  for (th in c("labour_market", "retail_sales", "cpi_nontradables")) {
    cat("\nDownloading", th, "...\n")
    w <- statsnz_theme(th, refresh = refresh)
    f <- statsnz_write(w, th, url = attr(w, "source_url"), release = attr(w, "release"))
    cat("  ", nrow(w), "quarters,", as.character(min(w$date)), "->", as.character(max(w$date)),
        "| cols:", paste(setdiff(names(w), c("date", "year", "quarter")), collapse = ", "), "\n  ->", f, "\n")
  }
  cat("\nDone. Manifest: outputs/tables/statsnz_manifest.csv\n")
}
