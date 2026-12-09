# ---------------------------------------------------------------------------
# plots.R
# ggplot2 visualisations for the at-risk models:
#   plot_density()  current predictive density (panel vs NZ-only), tail shaded
#   plot_fan()      NZ conditional-quantile path over time + realised outcomes
#   plot_coef()     quantile-varying slope coefficients (vulnerable-growth signature)
#   plot_pit()      PIT calibration histogram
#   plot_skill()    pinball-loss skill of panel vs NZ-only / unconditional
#
# Depends: ggplot2, data.table
# ---------------------------------------------------------------------------

.theme_ev <- function() {
  ggplot2::theme_minimal(base_size = 12) +
    ggplot2::theme(panel.grid.minor = ggplot2::element_blank(),
                   plot.title = ggplot2::element_text(face = "bold"),
                   legend.position = "bottom")
}
PANEL_COL <- "#1f6feb"; NZ_COL <- "#e36209"; TAIL_COL <- "#d1242f"

#' Realised NZ target series aligned to target_year (for fan-chart overlay).
nz_realised <- function(d, model_key, h) {
  m  <- MODELS[[model_key]]
  dd <- add_target_lead(d, m$target, h, m$agg)[iso == NZ_ISO]
  dd[, .(target_year = year + h, y = y_lead)][stats::complete.cases(y)]
}

#' Current predictive density, panel vs NZ-only, with the at-risk tail shaded.
plot_density <- function(res_item) {
  s   <- res_item$summary
  den <- res_item$density
  m   <- MODELS[[s$model]]
  tail_lower <- s$tail == "lower"
  ar <- s$at_risk
  shade <- if (tail_lower) den[x <= ar] else den[x >= ar]

  ggplot2::ggplot(den, ggplot2::aes(x = x)) +
    ggplot2::geom_area(data = shade, ggplot2::aes(y = pdf_panel),
                       fill = TAIL_COL, alpha = 0.25) +
    ggplot2::geom_line(ggplot2::aes(y = pdf_panel, colour = "Panel FE-QR"), linewidth = 1) +
    ggplot2::geom_line(ggplot2::aes(y = pdf_nz, colour = "NZ-only"),
                       linewidth = 0.8, linetype = "longdash") +
    ggplot2::geom_vline(xintercept = ar, colour = TAIL_COL, linetype = "dotted") +
    ggplot2::geom_vline(xintercept = s$threshold, colour = "grey40", linetype = "dashed") +
    ggplot2::annotate("text", x = ar, y = 0, vjust = -0.5, hjust = if (tail_lower) 1.05 else -0.05,
                      label = sprintf("%.1f", ar), colour = TAIL_COL, size = 3.3) +
    ggplot2::scale_colour_manual(values = c("Panel FE-QR" = PANEL_COL, "NZ-only" = NZ_COL)) +
    ggplot2::labs(
      title = sprintf("%s: %d forecast (from %d)", s$label, s$forecast_year, s$origin_year),
      subtitle = sprintf("%s  |  %s at %s = %.1f  |  %s = %.0f%%",
                         m$unit, if (tail_lower) "5%% GaR" else "95%% tail",
                         if (tail_lower) "5%%" else "95%%", ar,
                         s$threshold_label, 100 * s$threshold_prob),
      x = m$unit, y = "density", colour = NULL) +
    .theme_ev()
}

#' NZ conditional-quantile fan over time with realised outcomes overlaid.
plot_fan <- function(res_item, d) {
  s   <- res_item$summary
  fan <- res_item$fan
  m   <- MODELS[[s$model]]
  real <- nz_realised(d, s$model, s$horizon)

  ggplot2::ggplot(fan, ggplot2::aes(x = target_year)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = q0.05, ymax = q0.95),
                         fill = PANEL_COL, alpha = 0.15) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = q0.25, ymax = q0.75),
                         fill = PANEL_COL, alpha = 0.28) +
    ggplot2::geom_line(ggplot2::aes(y = q0.5), colour = PANEL_COL, linewidth = 0.9) +
    ggplot2::geom_point(data = real, ggplot2::aes(y = y), colour = "grey20",
                        size = 1, alpha = 0.8) +
    ggplot2::geom_vline(xintercept = s$forecast_year, linetype = "dotted", colour = "grey50") +
    ggplot2::labs(
      title = sprintf("%s: NZ conditional distribution over time (h=%d)", s$label, s$horizon),
      subtitle = "Shaded: 5-95% and 25-75% conditional bands (panel FE-QR); points = realised",
      x = NULL, y = m$unit) +
    .theme_ev()
}

#' Quantile-varying slope coefficients (the key economic signature).
plot_coef <- function(coef_dt, model_key, horizon = 1L, drop_intercept = TRUE) {
  cd <- coef_dt[model == model_key & horizon == horizon]
  if (drop_intercept) cd <- cd[term != "(Intercept)"]
  long <- data.table::melt(cd, id.vars = c("term", "model", "horizon"),
                           variable.name = "tau_col", value.name = "coef")
  long[, tau := as.numeric(sub("tau", "", tau_col))]
  ggplot2::ggplot(long, ggplot2::aes(tau, coef, colour = term)) +
    ggplot2::geom_hline(yintercept = 0, colour = "grey70") +
    ggplot2::geom_line(linewidth = 0.9) + ggplot2::geom_point(size = 1.4) +
    ggplot2::labs(title = sprintf("%s: slope by quantile (h=%d)",
                                  MODELS[[model_key]]$label, horizon),
                  subtitle = "Tail-specific sensitivity; divergence across tau = non-Gaussian risk",
                  x = "quantile (tau)", y = "coefficient", colour = NULL) +
    .theme_ev()
}

#' PIT calibration histogram (uniform => well calibrated).
plot_pit <- function(pit_dt, model_key = NULL, horizon = NULL) {
  p <- data.table::copy(pit_dt)
  if (!is.null(model_key)) p <- p[model == model_key]
  if (!is.null(horizon))   p <- p[horizon == horizon]
  ggplot2::ggplot(p, ggplot2::aes(pit)) +
    ggplot2::geom_histogram(breaks = seq(0, 1, 0.1), fill = PANEL_COL,
                            colour = "white", alpha = 0.85) +
    ggplot2::geom_hline(yintercept = nrow(p) / 10, linetype = "dashed", colour = "grey40") +
    ggplot2::labs(title = "PIT calibration", x = "probability integral transform",
                  y = "count") + .theme_ev()
}

#' Pinball-loss skill of the panel vs NZ-only and unconditional baselines.
plot_skill <- function(bt_summary) {
  long <- data.table::melt(
    bt_summary, id.vars = c("model", "horizon", "scope"),
    measure.vars = c("skill_vs_nz", "skill_vs_uncond"),
    variable.name = "benchmark", value.name = "skill")
  long[, benchmark := factor(benchmark, c("skill_vs_nz", "skill_vs_uncond"),
                             c("vs NZ-only", "vs unconditional"))]
  long[, mh := paste0(model, " h", horizon)]
  ggplot2::ggplot(long[scope == "lower_tail"],
                  ggplot2::aes(mh, skill, fill = benchmark)) +
    ggplot2::geom_col(position = "dodge") +
    ggplot2::geom_hline(yintercept = 0, colour = "grey40") +
    ggplot2::scale_fill_manual(values = c("vs NZ-only" = PANEL_COL,
                                          "vs unconditional" = NZ_COL)) +
    ggplot2::labs(title = "Panel skill, tail pinball loss (>0 = panel better)",
                  x = NULL, y = "1 - loss ratio", fill = NULL) +
    .theme_ev() + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 30, hjust = 1))
}

#' Save a ggplot to outputs/figures.
save_fig <- function(plot, name, w = 7, h = 4.5, dir = PATHS$figures) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  ggplot2::ggsave(file.path(dir, name), plot, width = w, height = h, dpi = 120)
  invisible(file.path(dir, name))
}
