# ---------------------------------------------------------------------------
# run_web_charts.R   (SELF-CONTAINED WEB BUNDLE)
#
# Everything needed to build the web charts lives in THIS folder:
#   run_web_charts.R   <- this script
#   bnf_fcns.R         <- Beveridge-Nelson filter (sourced locally)
# Data is downloaded at run time into ./data/cache/ and outputs are written to
# ./outputs/ , all relative to this folder. Nothing outside the folder is read
# or written, so you can copy the folder anywhere and run it.
#
# It produces two web-ready outputs (vector SVG + high-res PNG each):
#   1. Output gap  -- Beveridge-Nelson gap on current GDP (thin) blended at the
#      recent end to an unemployment-implied, revision-robust gap (bold red).
#   2. Potential GDP growth -- annual-average % change in BN potential output.
# It downloads real production GDP and the unemployment rate directly from the
# public Stats NZ release CSVs (no API key). It does NOT upload anything.
#
# Usage (from anywhere):
#   Rscript /path/to/web_charts/run_web_charts.R            # cached download + build
#   Rscript /path/to/web_charts/run_web_charts.R --refresh  # force re-download
# Or in R:  setwd("web_charts"); source("run_web_charts.R")
#
# Deps: httr2, data.table, ggplot2 (SVG/PNG via base cairo devices -- no svglite).
#       Install once:  install.packages(c("httr2","data.table","ggplot2"))
# ---------------------------------------------------------------------------

# --- dependencies: httr2, data.table, ggplot2 (base cairo devices for SVG/PNG) ---
.need <- c("httr2", "data.table", "ggplot2")
.miss <- .need[!vapply(.need, requireNamespace, logical(1), quietly = TRUE)]
if (length(.miss))
  stop("Missing R package(s): ", paste(.miss, collapse = ", "),
       "\n  Install once with:  install.packages(c(",
       paste(sprintf('\"%s\"', .miss), collapse = ", "), "))", call. = FALSE)
suppressMessages({
  library(httr2)
  library(data.table)
})

# ===========================================================================
# CONFIG  (edit here; nothing below should need changing for routine updates)
# ===========================================================================
CFG <- list(
  # --- data sources (public Stats NZ release CSVs) ---
  host        = "https://www.stats.govt.nz",
  index_path  = "/large-datasets/csv-files-for-download/",
  cache_dir   = file.path("data", "cache", "statsnz"),
  user_agent  = "econ_vitals research data client",
  ref_gdp     = "SNEQ.SG01RSC00B01",   # real GDP(P), chain vol, SA, total ($m)
  ref_unemp   = "HLFQ.S1F3S",          # unemployment rate, SA (%)
  bnf_path    = "bnf_fcns.R",          # bundled alongside this script

  # --- method ---
  start_year  = 2001L,     # estimation sample for the Okun mapping
  nairu_lambda = 25600,    # HP lambda for the slow (structural) NAIRU trend
  gap_smooth  = 4L,        # trailing MA on the BN gap used to estimate the mapping
  max_lead    = 4L,        # search leads k = 0..max_lead (gap leads unemployment)

  # --- composite blend (BN history -> unemployment-implied at the recent end) ---
  blend_quarters = 8L,     # length of the transition window (last 2 years)
  blend_decay    = 0.90,   # geometric decay rho in (0,1): weight on the implied gap
                           # is ~ rho^(quarters before present), normalised so the
                           # join is pure BN and the latest quarter is pure implied.
                           # Smaller rho -> handoff concentrated in the last few qtrs.

  # --- chart ---
  out_dir     = file.path("outputs", "figures"),
  out_table   = file.path("outputs", "tables", "nz_output_gap_web.csv"),
  out_base    = "nz_output_gap_web",   # -> nz_output_gap_web.svg / .png
  plot_from   = as.Date("2001-01-01"),
  y_limits    = c(-4, 4),              # visible y-axis range (clips, does not drop points)
  width_in    = 10, height_in = 5.5, dpi = 200,
  col_bn      = "#9AA7B2",             # current BN gap            (muted, thin)
  col_impl    = "#3E6DA6",             # unemployment-implied gap  (steel blue, dashed)
  col_blend   = "#C8102E",             # composite measure         (red, BOLD)
  title       = "New Zealand output gap",
  subtitle    = NULL,
  source_line = "Source: Authors' calculation using GDP and the unemployment rate from Stats NZ.",

  # --- second web output: annual-average potential GDP growth (Beveridge-Nelson) ---
  pot_out_base    = "nz_potential_growth_web",   # -> nz_potential_growth_web.svg / .png
  pot_out_table   = file.path("outputs", "tables", "nz_potential_growth_web.csv"),
  pot_from_year   = NA_integer_,                 # earliest calendar year to show (NA = full history)
  pot_title       = "New Zealand potential GDP growth",
  pot_source_line = "Source: Authors' calculation (Beveridge-Nelson decomposition) using GDP from Stats NZ. Complete calendar years only."
)

# ===========================================================================
# 1. Self-contained downloader (public CSVs; no API key)
# ===========================================================================
.sg_req <- function(url) {
  req <- request(url); req <- req_headers(req, `User-Agent` = CFG$user_agent)
  req_retry(req, max_tries = 4, backoff = function(i) min(2^i, 20))
}
.sg_text <- function(url) resp_body_string(req_perform(.sg_req(url)))
.sg_decode <- function(h) gsub("\\/", "/", gsub("&quot;", '"', h, fixed = TRUE), fixed = TRUE)

.sg_idx_env <- new.env(parent = emptyenv())
.sg_index <- function(refresh = FALSE) {
  if (is.null(.sg_idx_env$html) || refresh) {
    .sg_idx_env$err <- NULL
    .sg_idx_env$html <- tryCatch(.sg_decode(.sg_text(paste0(CFG$host, CFG$index_path))),
                                 error = function(e) { .sg_idx_env$err <- conditionMessage(e); "" })
  }
  .sg_idx_env$html
}

# Resolve a source ("gdp" direct CSV, "labour" release ZIP) to its current URL.
.sg_resolve <- function(key) {
  spec <- switch(key,
    gdp    = list(pattern = "/assets/[^\"']*Gross-domestic-product[^\"']*/Download-data/[^\"']*gross-domestic-product[^\"']*\\.csv",
                  archive = FALSE, member = NA_character_,
                  exclude = c("visualisation", "regional", "current-price", "supplementary")),
    labour = list(pattern = "/assets/[^\"']*Labour-market-statistics[^\"']*/Download-data/[^\"']*\\.zip",
                  archive = TRUE, member = "hlfs-.*\\.csv", exclude = character()),
    stop("Unknown source: ", key))
  html <- .sg_index()
  hits <- unique(regmatches(html, gregexpr(spec$pattern, html, perl = TRUE))[[1]])
  for (ex in spec$exclude) hits <- hits[!grepl(ex, hits, ignore.case = TRUE)]
  if (!length(hits)) {
    err <- .sg_idx_env$err   # surface the underlying fetch failure, not an empty page
    stop("Could not resolve '", key, "' on the Stats NZ index page",
         if (!is.null(err)) paste0(" (index fetch failed: ", err, ")")
         else " (index fetched but the pattern did not match -- the page layout may have changed)",
         ".", call. = FALSE)
  }
  list(url = paste0(CFG$host, hits[1]), archive = isTRUE(spec$archive), member = spec$member)
}

# --- source manifest: which release/vintage each series actually came from ----
# Persisted so a run is auditable even on a warm (cache-hit) run, and so a
# deliberate offline mode could pin a known vintage by cache_file + md5.
.sg_manifest_env <- new.env(parent = emptyenv())
.sg_record_source <- function(key, ref, url, path) {
  .sg_manifest_env$rows[[key]] <- data.table::data.table(
    series = key, series_reference = ref, release_url = url,
    cache_file = basename(path), resolved_at = as.character(Sys.time()),
    bytes = file.size(path), md5 = tools::md5sum(path)[[1]])
}
.sg_write_manifest <- function() {
  rows <- .sg_manifest_env$rows
  if (length(rows)) {
    mf <- file.path(CFG$cache_dir, "_source_manifest.csv")
    data.table::fwrite(data.table::rbindlist(rows, fill = TRUE), mf)
    cat("Source manifest written: ", mf, "\n", sep = "")
  }
}

# Reuse newest existing cache file matching a stem when a fresh download fails.
.sg_newest_cache <- function(stem, ext) {
  fs <- list.files(CFG$cache_dir, pattern = sprintf("^%s_.*\\.%s$", stem, ext), full.names = TRUE)
  if (length(fs)) fs[which.max(file.mtime(fs))] else NA_character_
}

.sg_cache_csv <- function(url, refresh = FALSE) {
  if (!dir.exists(CFG$cache_dir)) dir.create(CFG$cache_dir, recursive = TRUE)
  stem <- sub("\\.csv$", "", basename(url))
  dest <- file.path(CFG$cache_dir, sprintf("%s_%s.csv", stem, format(Sys.Date())))
  if (file.exists(dest) && !refresh) return(dest)
  # Download to a temp file and publish the dated cache only on success, so a
  # failed refresh never truncates or clobbers a good same-day file.
  tmp <- tempfile(tmpdir = CFG$cache_dir, fileext = ".csv.part")
  ok <- tryCatch({ r <- req_perform(.sg_req(url), path = tmp)
                   resp_status(r) == 200L && file.exists(tmp) && file.size(tmp) > 0L },
                 error = function(e) FALSE)
  if (ok) { if (file.exists(dest)) unlink(dest); ok <- isTRUE(file.rename(tmp, dest)) }
  if (file.exists(tmp)) unlink(tmp)
  if (!ok) {
    fb <- .sg_newest_cache(stem, "csv")
    if (!is.na(fb)) { message("Download failed; using cached ", basename(fb)); return(fb) }
    stop("Download failed and no cache for: ", url)
  }
  dest
}

.sg_cache_member <- function(url, member_regex, refresh = FALSE) {
  if (!dir.exists(CFG$cache_dir)) dir.create(CFG$cache_dir, recursive = TRUE)
  stem <- sub("\\.zip$", "", basename(url))
  zipf <- file.path(CFG$cache_dir, sprintf("%s_%s.zip", stem, format(Sys.Date())))
  if (!file.exists(zipf) || refresh) {
    # Download to a temp file, verify it is a real archive, then publish atomically.
    tmp <- tempfile(tmpdir = CFG$cache_dir, fileext = ".zip.part")
    ok <- tryCatch({ r <- req_perform(.sg_req(url), path = tmp)
                     resp_status(r) == 200L && file.exists(tmp) && file.size(tmp) > 0L &&
                       nrow(utils::unzip(tmp, list = TRUE)) > 0L },
                   error = function(e) FALSE)
    if (ok) { if (file.exists(zipf)) unlink(zipf); ok <- isTRUE(file.rename(tmp, zipf)) }
    if (file.exists(tmp)) unlink(tmp)
    if (!ok) {
      fb <- .sg_newest_cache(stem, "zip")
      if (is.na(fb)) stop("ZIP download failed and no cache for: ", url)
      message("ZIP download failed; using cached ", basename(fb)); zipf <- fb
    }
  }
  exdir <- sub("\\.zip$", "", zipf)
  inner <- utils::unzip(zipf, list = TRUE)$Name
  inner <- inner[grepl(member_regex, basename(inner), ignore.case = TRUE)]
  if (!length(inner)) stop("No member matching /", member_regex, "/ in ", basename(zipf))
  target <- file.path(exdir, inner[1])
  if (!file.exists(target)) utils::unzip(zipf, files = inner[1], exdir = exdir)
  target
}

# Extract ONE quarterly series by Series_reference (reads only 4 columns).
.sg_series <- function(key, ref, refresh = FALSE) {
  r <- .sg_resolve(key)
  path <- if (r$archive) .sg_cache_member(r$url, r$member, refresh)
          else           .sg_cache_csv(r$url, refresh)
  .sg_record_source(key, ref, r$url, path)
  raw <- fread(path, select = c("Series_reference", "Period", "Data_value", "STATUS"))
  d <- raw[Series_reference == ref]
  if (!nrow(d)) stop("Series_reference ", ref, " not found in ", basename(path))
  per <- as.numeric(d$Period); yr <- as.integer(floor(per)); mm <- as.integer(round((per - yr) * 100))
  d[, `:=`(date = as.Date(sprintf("%d-%02d-01", yr, mm)), value = as.numeric(Data_value))]
  d <- d[is.finite(value), .(date, value)]
  setorder(d, date); unique(d, by = "date")
}

# ===========================================================================
# 2. Filters / mapping
# ===========================================================================
.hp_S <- function(n, lambda) { D <- diff(diag(n), differences = 2); solve(diag(n) + lambda * crossprod(D)) }
.hp_trend <- function(x, lambda) {
  out <- rep(NA_real_, length(x)); idx <- which(!is.na(x))
  if (length(idx) < 8L) return(out)
  a <- min(idx); b <- max(idx); xs <- x[a:b]
  if (anyNA(xs)) xs <- stats::approx(seq_along(xs), xs, seq_along(xs), rule = 2)$y
  out[a:b] <- as.numeric(.hp_S(length(xs), lambda) %*% xs); out
}

#' BN output gap (Kamber-Morley-Wong), sourced from the local filter code.
#' Input y = 100*log(real GDP); returns $cycle in percent units.
.gap_bn <- function(y100) {
  if (!file.exists(CFG$bnf_path)) stop("BN filter not found at ", CFG$bnf_path)
  n <- length(y100); gap <- rep(NA_real_, n); ok <- which(is.finite(y100))
  ys <- y100[min(ok):max(ok)]
  env <- new.env(); sys.source(CFG$bnf_path, envir = env)
  method <- "dynamic-demean + iterative BN (delta_select=2)"
  cyc <- tryCatch(as.numeric(env$bnf(as.vector(ys), delta_select = 2, demean = "dm",
                   iterative = 100, dynamic_bands = FALSE, adjusted_bands = FALSE,
                   window = 40, ib = TRUE)$cycle),
                  error = function(e) {
                    method <<- "sample-mean demean, non-iterative (FALLBACK)"
                    as.numeric(env$bnf(as.vector(ys), delta_select = 2,
                     demean = "sm", iterative = 0, dynamic_bands = FALSE, ib = TRUE)$cycle)
                  })
  gap[min(ok):max(ok)] <- cyc
  attr(gap, "bn_method") <- method
  gap
}

# ===========================================================================
# 3. Build the two gap series
# ===========================================================================
build_series <- function(refresh = FALSE) {
  cat("Downloading Stats NZ release CSVs (public, no key) ...\n")
  gdp <- .sg_series("gdp",    CFG$ref_gdp,   refresh)
  unr <- .sg_series("labour", CFG$ref_unemp, refresh)
  cat(sprintf("  GDP        : %d q, %s -> %s\n  Unemployment: %d q, %s -> %s\n",
              nrow(gdp), min(gdp$date), max(gdp$date), nrow(unr), min(unr$date), max(unr$date)))

  d <- merge(gdp[, .(date, rgdp = value)], unr[, .(date, u = value)], by = "date", all = TRUE)
  setorder(d, date)
  # Densify to a full quarterly grid so the row-shift leads/MAs below align to
  # calendar quarters even if a quarter were missing from both source series.
  all_q <- seq(min(d$date), max(d$date), by = "quarter")
  if (length(all_q) != nrow(d)) {
    warning("Quarterly date grid had gap(s); densifying to a complete quarterly index.")
    d <- merge(data.table(date = all_q), d, by = "date", all.x = TRUE)
    setorder(d, date)
  }
  d[, year := as.integer(format(date, "%Y"))]

  # BN gap on current GDP (record which demeaning actually succeeded)
  d[, y100 := 100 * log(rgdp)]
  g_bn <- .gap_bn(d$y100)
  d[, gap_bn := as.numeric(g_bn)]
  bn_method <- attr(g_bn, "bn_method")

  # HP-trend NAIRU and unemployment gap
  d[, nairu := .hp_trend(u, CFG$nairu_lambda)]
  d[, ugap := u - nairu]

  # Okun mapping: smoothed BN gap ~ ugap at its best (most negative) lead, since start_year
  d[, bn_ma := frollmean(gap_bn, CFG$gap_smooth)]
  s <- d[year >= CFG$start_year]
  corr_at <- function(k) { x <- shift(s$ugap, -k); ok <- is.finite(s$bn_ma) & is.finite(x)
    if (sum(ok) < 30L) NA_real_ else cor(s$bn_ma[ok], x[ok]) }
  ks <- 0:CFG$max_lead; cc <- vapply(ks, corr_at, numeric(1))
  if (all(!is.finite(cc)))
    stop("Okun mapping: no usable lead (too little overlap of the smoothed BN gap and the ",
         "unemployment gap since ", CFG$start_year, ").", call. = FALSE)
  klead <- ks[which.min(cc)]                       # gap leads unemployment by klead
  dd <- copy(d); dd[, Xk := shift(ugap, -klead)]
  fit <- stats::lm(bn_ma ~ Xk, data = dd[year >= CFG$start_year & is.finite(bn_ma) & is.finite(Xk)])
  b <- coef(fit)
  d[, implied := b[1] + b[2] * shift(ugap, -klead)]

  # ---- Composite gap: BN (current GDP) in history, blending to the
  #      unemployment-implied gap over the last CFG$blend_quarters, with
  #      exponentially decaying weights so the most recent quarters weight the
  #      (revision-robust) unemployment signal most. ----
  setorder(d, date)
  anchor_idx <- max(which(is.finite(d$gap_bn)))        # latest current-GDP quarter
  # carry the implied gap forward across any terminal gap (2-qtr unemployment lead)
  imp <- d$implied
  lastok <- suppressWarnings(max(which(is.finite(imp))))
  carry_n <- 0L
  if (is.finite(lastok) && lastok < length(imp)) {
    imp[(lastok + 1):length(imp)] <- imp[lastok]
    carry_n <- length(imp) - lastok
  }
  j   <- anchor_idx - seq_len(nrow(d))                 # quarters before the anchor (>=0 = history)
  K   <- CFG$blend_quarters; rho <- CFG$blend_decay
  w   <- ifelse(j <= 0, 1, ifelse(j >= K, 0, (rho^j - rho^K) / (1 - rho^K)))
  w[!is.finite(w)] <- 0
  d[, w_impl := w]
  d[, imp_use := imp]
  d[, blended := ifelse(is.finite(gap_bn) & is.finite(imp_use),
                        (1 - w_impl) * gap_bn + w_impl * imp_use, gap_bn)]
  d[!is.finite(gap_bn), blended := NA_real_]           # composite ends with current GDP

  anchor_date <- d$date[anchor_idx]
  cutoff_idx  <- max(1L, anchor_idx - K)
  attr(d, "fit") <- list(lead = klead, coef = b, r2 = summary(fit)$r.squared,
                         corr = cc[which.min(cc)], nairu_now = tail(d[is.finite(nairu), nairu], 1),
                         blend_anchor = anchor_date, blend_cutoff = d$date[cutoff_idx],
                         blend_K = K, blend_rho = rho,
                         bn_method = bn_method, carry_n = carry_n,
                         impl_carried = (is.finite(lastok) && lastok < anchor_idx))
  d[]
}

# ===========================================================================
# 4. Chart + save (SVG + PNG via base cairo devices)
# ===========================================================================
.yq <- function(dt) { q <- (as.integer(format(dt, "%m")) - 1L) %/% 3L + 1L
                      sprintf("%sQ%d", format(dt, "%Y"), q) }

make_plot <- function(d) {
  suppressMessages(library(ggplot2))
  f <- attr(d, "fit")
  lab_blend <- "Unemployment-augmented output gap"
  lab_impl  <- "Unemployment-implied (u − NAIRU)"
  lab_bn    <- "GDP only output gap"
  cutlab <- .yq(f$blend_cutoff)
  caption <- CFG$source_line

  dd <- d[date >= CFG$plot_from & (is.finite(gap_bn) | is.finite(blended))]
  ggplot(dd, aes(date)) +
    geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.4) +
    geom_vline(xintercept = as.numeric(f$blend_cutoff), colour = "grey70",
               linetype = "dotted", linewidth = 0.4) +
    geom_line(aes(y = gap_bn,  colour = lab_bn),    linewidth = 0.6, na.rm = TRUE) +
    geom_line(aes(y = blended, colour = lab_blend), linewidth = 1.7, na.rm = TRUE) +
    scale_colour_manual(values = setNames(c(CFG$col_blend, CFG$col_bn),
                                          c(lab_blend, lab_bn)),
                        breaks = c(lab_blend, lab_bn)) +
    guides(colour = guide_legend(override.aes = list(
             linewidth = c(1.7, 0.6), linetype = c("solid", "solid")))) +
    scale_x_date(date_breaks = "3 years", date_labels = "%Y", expand = expansion(mult = c(0.01, 0.02))) +
    scale_y_continuous(breaks = seq(CFG$y_limits[1], CFG$y_limits[2], by = 2)) +
    coord_cartesian(ylim = CFG$y_limits) +
    labs(title = CFG$title, subtitle = CFG$subtitle, caption = caption,
         x = NULL, y = "Output gap (% of potential)") +
    theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          plot.title = element_text(face = "bold", size = 17),
          plot.subtitle = element_text(colour = "grey30", margin = margin(b = 8)),
          plot.caption = element_text(colour = "grey45", hjust = 0, size = 8, margin = margin(t = 10)),
          legend.position = "top", legend.justification = "left",
          legend.title = element_blank(), legend.text = element_text(size = 11.5),
          plot.margin = margin(14, 18, 10, 14),
          plot.background = element_rect(fill = "white", colour = NA))
}

# --- annual-average Beveridge-Nelson potential GDP growth -------------------
#' Build annual-average potential growth from the series already in `d`.
#' Potential output level Y* = Y * exp(-gap_bn/100); average Y* over the four
#' quarters of each complete calendar year; annual-average % change year on year.
build_potential_annual <- function(d) {
  a <- d[is.finite(rgdp) & is.finite(gap_bn),
         .(date, year, q = (as.integer(format(date, "%m")) - 1L) %/% 3L,
           pot_level = rgdp * exp(-gap_bn / 100))]
  # Keep only calendar years with four DISTINCT quarters (a complete annual average).
  ann <- a[, .(nq = data.table::uniqueN(q), pot_avg = mean(pot_level)), by = year][nq == 4L]
  setorder(ann, year)
  ann[, growth := 100 * (pot_avg / shift(pot_avg) - 1)]
  # Year-over-year growth only across CONSECUTIVE calendar years, so a dropped
  # (incomplete) year cannot be silently compared to a non-adjacent base.
  ann[shift(year) != year - 1L, growth := NA_real_]
  ann[is.finite(growth)]
}

make_potential_plot <- function(ann) {
  suppressMessages(library(ggplot2))
  lastv <- ann[.N]
  yrs <- seq(min(ann$year), max(ann$year)); brks <- yrs[yrs %% 5 == 0]
  ggplot(ann, aes(year, growth)) +
    geom_hline(yintercept = 0, colour = "grey75", linewidth = 0.4) +
    geom_col(fill = CFG$col_blend, width = 0.72) +
    scale_x_continuous(breaks = brks) +
    labs(title = CFG$pot_title,
         subtitle = sprintf("Annual-average %% change in potential output. Latest %d: %+.1f%%",
                            lastv$year, lastv$growth),
         caption = CFG$pot_source_line, x = NULL, y = "Annual-average change (%)") +
    theme_minimal(base_size = 13) +
    theme(panel.grid.minor = element_blank(),
          panel.grid.major.x = element_blank(),
          plot.title = element_text(face = "bold", size = 17),
          plot.subtitle = element_text(colour = "grey30", margin = margin(b = 8)),
          plot.caption = element_text(colour = "grey45", hjust = 0, size = 8, margin = margin(t = 10)),
          plot.margin = margin(14, 18, 10, 14),
          plot.background = element_rect(fill = "white", colour = NA))
}

save_chart <- function(plot, base) {
  if (!dir.exists(CFG$out_dir)) dir.create(CFG$out_dir, recursive = TRUE)
  svg_f <- file.path(CFG$out_dir, paste0(base, ".svg"))
  png_f <- file.path(CFG$out_dir, paste0(base, ".png"))
  grDevices::svg(svg_f, width = CFG$width_in, height = CFG$height_in, bg = "white")
  print(plot); grDevices::dev.off()
  grDevices::png(png_f, width = round(CFG$width_in * CFG$dpi), height = round(CFG$height_in * CFG$dpi),
                 res = CFG$dpi, type = "cairo", bg = "white")
  print(plot); grDevices::dev.off()
  c(svg = svg_f, png = png_f)
}

# ===========================================================================
# 5. Driver
# ===========================================================================
build_output_gap_web_chart <- function(refresh = FALSE) {
  d <- build_series(refresh = refresh)
  .sg_write_manifest()                     # record the source vintages actually used
  f <- attr(d, "fit")
  cat(sprintf("\nOkun mapping (since %d): BN gap(%dq MA) = %.3f %+0.3f * (u − NAIRU)_{t+%d}\n",
              CFG$start_year, CFG$gap_smooth, f$coef[1], f$coef[2], f$lead))
  cat(sprintf("  R2 = %.3f | corr = %.3f | NAIRU now ~ %.2f%%\n", f$r2, f$corr, f$nairu_now))
  latest_bn    <- d[is.finite(gap_bn)][.N]
  latest_impl  <- d[is.finite(implied)][.N]
  latest_blend <- d[is.finite(blended)][.N]
  cat(sprintf("  Latest BN gap      : %+.2f%% (%s)\n", latest_bn$gap_bn, as.character(latest_bn$date)))
  cat(sprintf("  Latest implied gap : %+.2f%% (%s)\n", latest_impl$implied, as.character(latest_impl$date)))

  cat(sprintf("\nComposite blend: BN through %s, then %d-qtr exponential handoff (rho = %.2f) to the implied gap.\n",
              .yq(f$blend_cutoff), f$blend_K, f$blend_rho))
  cat(sprintf("  BN method : %s\n", f$bn_method))
  if (isTRUE(f$impl_carried))
    cat(sprintf("  (Implied gap carried forward %d quarter(s) past the last unemployment obs; lead = %d qtr.)\n",
                f$carry_n, f$lead))
  wtab <- d[date > f$blend_cutoff & is.finite(blended), .(quarter = .yq(date),
             weight_on_implied = round(w_impl, 3), gap_bn = round(gap_bn, 2),
             implied = round(imp_use, 2), composite = round(blended, 2))]
  cat("  Weight schedule (transition window):\n")
  print(wtab, row.names = FALSE)
  cat(sprintf("  Latest composite gap : %+.2f%% (%s)\n", latest_blend$blended, as.character(latest_blend$date)))

  if (!dir.exists(dirname(CFG$out_table))) dir.create(dirname(CFG$out_table), recursive = TRUE)
  # implied      = raw unemployment-implied gap (NA past the last unemployment obs)
  # implied_used = the value actually fed into the blend (carried forward over any terminal gap)
  data.table::fwrite(d[date >= CFG$plot_from,
                       .(date, gap_bn = round(gap_bn, 4), implied = round(implied, 4),
                         implied_used = round(imp_use, 4),
                         weight_on_implied = round(w_impl, 4), composite = round(blended, 4))],
                     CFG$out_table)

  files <- save_chart(make_plot(d), CFG$out_base)
  cat("\nChart written (ready to upload):\n   ", files[["svg"]], "\n   ", files[["png"]],
      "\n    ", CFG$out_table, "\n")

  # --- second web output: annual-average BN potential GDP growth ---
  ann <- build_potential_annual(d)
  if (!is.na(CFG$pot_from_year)) ann <- ann[year >= CFG$pot_from_year]
  lp <- ann[.N]
  cat(sprintf("\nAnnual-average BN potential growth: %d-%d | median %.2f%% | latest %+.2f%% (%d)\n",
              min(ann$year), max(ann$year), median(ann$growth), lp$growth, lp$year))
  data.table::fwrite(ann[, .(year, potential_growth_bn_annual_avg = round(growth, 4))],
                     CFG$pot_out_table)
  pot_files <- save_chart(make_potential_plot(ann), CFG$pot_out_base)
  cat("Potential-growth chart written (ready to upload):\n   ", pot_files[["svg"]], "\n   ",
      pot_files[["png"]], "\n    ", CFG$pot_out_table, "\n")

  invisible(list(data = d, files = files, fit = f,
                 potential = ann, pot_files = pot_files))
}

# ===========================================================================
# CLI
# ===========================================================================

# Find this script's own folder, whether launched via `Rscript run_web_charts.R`
# or `source("run_web_charts.R")` in an interactive R / RStudio session.
.this_script_dir <- function() {
  # 1. source("..."): THIS file's own path is stashed in a parent frame's `ofile`.
  #    Check it BEFORE --file so that when a wrapper sources this script, we anchor
  #    to this file's folder, not the outer launcher's.
  for (i in rev(seq_len(sys.nframe()))) {
    of <- get0("ofile", envir = sys.frame(i), inherits = FALSE)
    if (!is.null(of) && is.character(of))
      return(dirname(normalizePath(of, mustWork = FALSE)))
  }
  # 2. Rscript / R CMD BATCH run directly: --file=... on the command line
  f <- grep("^--file=", commandArgs(FALSE), value = TRUE)
  if (length(f)) return(dirname(normalizePath(sub("^--file=", "", f[1]), mustWork = FALSE)))
  # 3. RStudio "Source" button
  of <- tryCatch(rstudioapi::getSourceEditorContext()$path, error = function(e) NULL)
  if (!is.null(of) && nzchar(of)) return(dirname(normalizePath(of, mustWork = FALSE)))
  NA_character_
}

# Build the charts. This runs for BOTH `Rscript run_web_charts.R` and
# `source("run_web_charts.R")` -- the whole point of the bundle is to produce
# the charts when you run the file. Set WEB_CHARTS_NORUN = TRUE before sourcing
# if you only want to load the functions without building.
if (!isTRUE(get0("WEB_CHARTS_NORUN", ifnotfound = FALSE))) {
  here <- .this_script_dir()
  if (!is.na(here) && dir.exists(here)) {
    setwd(here)
    CFG$bnf_path <- file.path(here, "bnf_fcns.R")   # anchor BN filter to this folder
  } else if (!file.exists(CFG$bnf_path)) {
    stop("Could not locate this script's folder automatically.\n",
         "  This happens when the code is PASTED line-by-line into the R console\n",
         "  (pasted text has no file location for R to find). Do ONE of:\n",
         "    * Run the FILE instead of pasting:\n",
         "        source(\"<full path>/run_web_charts.R\")\n",
         "        # or in a terminal:  Rscript \"<full path>/run_web_charts.R\"\n",
         "    * Or, if you prefer pasting, set the folder first, then paste:\n",
         "        setwd(\"<full path to web_charts>\")",
         call. = FALSE)
  }
  .refresh <- "--refresh" %in% commandArgs(trailingOnly = TRUE)
  build_output_gap_web_chart(refresh = .refresh)
}

# EOF
