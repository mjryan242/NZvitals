# ---------------------------------------------------------------------------
# update_nz_fiscal_latest.R
# Auto-fill the four Stats NZ series in data/nz_fiscal_latest.csv (the annual
# fiscal override for the Deficit/Debt-at-Risk models):
#     rGDP   real GDP, chain volume, SA, total       (annual = sum of 4 quarters)
#     nGDP   nominal GDP(E), SA, total               (annual = sum of 4 quarters)
#     infl   CPI all-groups inflation, %             (annual mean index, YoY %)
#     unemp  HLFS unemployment rate, SA, %           (annual mean of 4 quarters)
# All pulled from Stats NZ's public release CSVs via R/statsnz_download.R — the
# same keyless CSV route used elsewhere. No API key, no manual copying.
#
# It does NOT touch the columns that come from other sources — govdef_GDP,
# govdebt_GDP (Treasury / IMF WEO) and ltrate (RBNZ): fill those by hand
# (see RA_FISCAL_UPDATE_INSTRUCTIONS.md).
#
# Series references (confirmed against the 2026 releases):
#   rGDP  SNEQ.SG01RSC00B01   "Series, GDP(P), Chain volume, Seasonally adjusted, Total"
#   nGDP  SNEQ.SG02NSC00B15   "Series, GDP(E), Nominal, Seasonally adjusted, Total"
#   infl  CPIQ.SE9A           "CPI All Groups for New Zealand"
#   unemp HLFQ.S1F3S          "HLFS unemployment rate, seasonally adjusted"
#                             (via statsnz_labour_market(); the HLFS file is large,
#                              so this step is the slow one)
# Only complete calendar years (4 quarters) are produced. The real/nominal LEVELS
# are chain-spliced by the model onto the GMD scale, so only their year-on-year
# change matters; infl is an annual % used as-is. These are Stats NZ's latest
# vintage and may differ slightly from GMD's harmonised snapshot (that's expected).
#
# Run (from the project root):
#   Rscript R/update_nz_fiscal_latest.R            # dry run: print what it would write
#   Rscript R/update_nz_fiscal_latest.R --write    # update data/nz_fiscal_latest.csv
#   Rscript R/update_nz_fiscal_latest.R --refresh  # force re-download (ignore cache)
#
# Depends: R/statsnz_download.R + httr2, data.table.
# ---------------------------------------------------------------------------

suppressMessages({ library(httr2); library(data.table) })

REF_RGDP <- "SNEQ.SG01RSC00B01"
REF_NGDP <- "SNEQ.SG02NSC00B15"
REF_CPI  <- "CPIQ.SE9A"
FISCAL_CSV_REL <- file.path("data", "nz_fiscal_latest.csv")
# column order kept when (re)writing the override file
FISCAL_COLS <- c("year","govdef_GDP","govdebt_GDP","rGDP","nGDP","unemp","infl","ltrate")

.find_root <- function() {
  climb <- function(start) {
    d <- normalizePath(start, mustWork = FALSE)
    for (i in 1:8) {
      if (file.exists(file.path(d, "R", "statsnz_download.R"))) return(d)
      up <- dirname(d); if (identical(up, d)) break; d <- up
    }
    NA_character_
  }
  a <- commandArgs(FALSE); f <- sub("^--file=", "", a[grep("^--file=", a)])
  for (s in c(if (length(f)) dirname(f), getwd())) { r <- climb(s); if (!is.na(r)) return(r) }
  NA_character_
}

#' Pull the three Stats NZ series and aggregate to complete calendar years.
fetch_fiscal_statsnz <- function(refresh = FALSE) {
  gdp_ds   <- .statsnz_resolve_dataset("gdp")   # GDP-only: never blocked by the migration release
  gdp_url  <- gdp_ds$url
  gdp_path <- .statsnz_cache_csv(gdp_url, refresh = refresh)
  gq <- .statsnz_extract(gdp_path, c(REF_RGDP, REF_NGDP))

  cpi_ds   <- .statsnz_resolve_dataset("cpi")
  cpi_path <- .statsnz_cache_csv(cpi_ds$url, refresh = refresh)
  cq <- .statsnz_extract(cpi_path, REF_CPI)

  message("Downloading Stats NZ HLFS (labour market) for the unemployment rate — ",
          "the HLFS file is large, so this step is the slow one ...")
  lab <- statsnz_labour_market(refresh = refresh)

  realA <- gq[series_reference == REF_RGDP, .(rGDP = sum(value), n = .N), by = year][n == 4L]
  nomA  <- gq[series_reference == REF_NGDP, .(nGDP = sum(value), n = .N), by = year][n == 4L]
  cpiA  <- cq[, .(cpi = mean(value), n = .N), by = year][n == 4L][order(year)]
  cpiA[, infl := 100 * (cpi / shift(cpi) - 1)]
  unA   <- lab[is.finite(unemployment_rate_sa),
               .(unemp = mean(unemployment_rate_sa), n = .N), by = year][n == 4L]

  a <- Reduce(function(x, y) merge(x, y, by = "year", all = TRUE),
              list(realA[, .(year, rGDP)], nomA[, .(year, nGDP)],
                   cpiA[, .(year, infl)], unA[, .(year, unemp)]))
  setorder(a, year)
  a <- a[is.finite(rGDP)]                        # keep complete-GDP years (1987+)
  a[, `:=`(rGDP = round(rGDP, 1), nGDP = round(nGDP, 1),
           infl = round(infl, 3), unemp = round(unemp, 3))]
  list(annual = a[], gdp_url = gdp_url, cpi_url = cpi_ds$url,
       gdp_release = basename(gdp_url), cpi_release = basename(cpi_ds$url),
       labour_release = attr(lab, "release"))
}

#' Merge the Stats NZ annual values into the override CSV (rGDP, nGDP, infl only).
#' Overwrites those three columns for every year the Stats NZ data covers (so the
#' level columns stay one consistent series), preserves the manual columns, and
#' appends rows for new complete years.
merge_into_override <- function(annual, path) {
  cur <- if (file.exists(path)) data.table::fread(path, colClasses = list(numeric = "year"))
         else data.table::data.table(year = integer(0))
  for (cc in setdiff(FISCAL_COLS, names(cur))) cur[, (cc) := NA_real_]
  cur[, year := as.integer(year)]
  # only touch years already in the file, or new complete years beyond its range
  # (never prepend years older than the file's earliest row)
  floor_year <- if (nrow(cur)) min(cur$year, na.rm = TRUE) else -Inf
  for (y in annual[year >= floor_year, year]) {
    row <- annual[year == y]
    if (!nrow(cur[year == y]))
      cur <- rbind(cur, data.table::data.table(year = y), fill = TRUE)
    cur[year == y, `:=`(rGDP = row$rGDP, nGDP = row$nGDP)]
    if (is.finite(row$infl))  cur[year == y, infl  := row$infl]
    if (is.finite(row$unemp)) cur[year == y, unemp := row$unemp]
  }
  extra <- setdiff(names(cur), FISCAL_COLS)          # keep period_basis etc.
  setcolorder(cur, c(FISCAL_COLS, extra))
  setorder(cur, year)
  cur[]
}

#' TRUE if the override file flags any row as a non-calendar period basis
#' (e.g. year-ended-June), via an optional `period_basis` column.
.has_noncalendar_rows <- function(path) {
  if (!file.exists(path)) return(FALSE)
  cur <- data.table::fread(path)
  if (!"period_basis" %in% names(cur)) return(FALSE)
  pb <- tolower(trimws(as.character(cur$period_basis)))
  any(!(pb %in% c("", "calendar", "na")) & !is.na(pb))
}

if (sys.nframe() == 0L) {
  root <- .find_root()
  if (is.na(root))
    stop("Could not find the project root (folder with R/statsnz_download.R). ",
         "Run from inside the econ_vitals project.", call. = FALSE)
  setwd(root)
  source(file.path("R", "statsnz_download.R"))
  args     <- commandArgs(trailingOnly = TRUE)
  refresh  <- "--refresh"   %in% args
  do_write <- "--write"     %in% args
  do_cand  <- "--candidate" %in% args
  force    <- "--force"     %in% args
  path     <- FISCAL_CSV_REL
  cand_path<- sub("\\.csv$", "_candidate.csv", path)

  message("Resolving & downloading Stats NZ GDP and CPI release CSVs ...")
  f <- fetch_fiscal_statsnz(refresh = refresh)
  cat("GDP source   :", f$gdp_release, "\nCPI source   :", f$cpi_release,
      "\nLabour source:", f$labour_release, "\n\n")
  cat("Annual Stats NZ values (complete years only):\n")
  print(f$annual, row.names = FALSE)

  merged <- merge_into_override(f$annual, path)
  cat("\nResulting data/nz_fiscal_latest.csv (rGDP/nGDP/infl/unemp filled; other columns kept):\n")
  print(merged, row.names = FALSE)

  # These Stats NZ aggregates are CALENDAR-year. If the live override holds
  # non-calendar rows (e.g. a year-ended-June origin), overwriting them would
  # silently mix period bases, so refuse --write and divert to a candidate file.
  noncal <- .has_noncalendar_rows(path)

  if (do_cand || (do_write && noncal && !force)) {
    cand <- data.table::copy(merged)
    if ("period_basis" %in% names(cand)) cand[, period_basis := "calendar"]
    data.table::fwrite(cand, cand_path)
    if (do_write && noncal && !force) {
      cat("\nThe live override contains non-calendar (e.g. year-ended-June) rows.\n",
          "Refusing to overwrite it with calendar-year Stats NZ data (that would mix bases).\n", sep = "")
    }
    cat("Wrote the calendar-year CANDIDATE to ", cand_path, ".\n",
        "Review it and merge the rows you want by hand, or re-run with --write --force to overwrite the live file.\n", sep = "")
  } else if (do_write) {
    data.table::fwrite(merged, path)
    cat("\nWrote", path, "\n")
    cat("Still fill by hand for each year: govdef_GDP, govdebt_GDP, ltrate.\n")
  } else {
    cat("\n(dry run — nothing written. Re-run with --write to update ", path,
        ", or --candidate to write ", cand_path, ".)\n", sep = "")
  }
}
