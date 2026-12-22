# =============================================================================
# utils-plot.R
# Shared ggplot2 helpers for every sus_*_plot_*() / sus_grid_plot() function:
#   - .plot_legend_theme() : large, professional legends (title, text, keys)
#   - .plot_colorbar()     : standard continuous colour bar
#   - .plot_date_scale()   : x-axis for Date data (adaptive breaks, localized
#                            month names, no overlapping labels)
#   - .plot_ordered()      : factor whose levels follow numeric order
#                            (e.g. "Lag 3" before "Lag 14"), not text order
# Keep new plotting code on these helpers so legends and axes stay consistent.
# =============================================================================

#' Month abbreviations per language
#' @keywords internal
#' @noRd
.plot_month_abbr <- list(
  pt = c("jan", "fev", "mar", "abr", "mai", "jun", "jul", "ago", "set", "out", "nov", "dez"),
  en = c("Jan", "Feb", "Mar", "Apr", "May", "Jun", "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"),
  es = c("ene", "feb", "mar", "abr", "may", "jun", "jul", "ago", "sep", "oct", "nov", "dic")
)

#' Legend theme: larger title/text/keys, spaced, readable in print and on screen
#'
#' @param base_size Base font size of the plot.
#' @param position Legend position (`"bottom"` default, `"right"`, `"top"`, `"none"`).
#' @keywords internal
#' @noRd
.plot_legend_theme <- function(base_size = 12, position = "bottom") {
  horiz <- position %in% c("bottom", "top")
  ggplot2::theme(
    legend.position      = position,
    legend.direction     = if (horiz) "horizontal" else "vertical",
    legend.title         = ggplot2::element_text(face = "bold", size = base_size + 1),
    legend.text          = ggplot2::element_text(size = base_size),
    legend.key.size      = ggplot2::unit(1.2, "lines"),
    legend.key.width     = ggplot2::unit(2, "lines"),
    legend.spacing.x     = ggplot2::unit(0.6, "lines"),
    legend.spacing.y     = ggplot2::unit(0.4, "lines"),
    legend.margin        = ggplot2::margin(6, 8, 6, 8),
    legend.box.spacing   = ggplot2::unit(0.8, "lines"),
    legend.title.position = "top"
  )
}

#' Continuous colour bar: wide, readable, labelled above
#'
#' @param width,height Size of the bar in text lines.
#' @keywords internal
#' @noRd
.plot_colorbar <- function(width = 16, height = 1) {
  ggplot2::guide_colorbar(
    theme = ggplot2::theme(
      legend.key.width  = ggplot2::unit(width, "lines"),
      legend.key.height = ggplot2::unit(height, "lines")
    ),
    ticks = FALSE,
    title.hjust = 0.5
  )
}

#' x-axis scale for Date data with adaptive breaks and localized labels
#'
#' @param x A Date vector (or anything with `range()` returning Dates).
#' @param lang `"pt"`, `"en"` or `"es"`.
#' @param ... Passed to [ggplot2::scale_x_date()].
#' @keywords internal
#' @noRd
.plot_date_scale <- function(x, lang = "pt", expand = ggplot2::expansion(mult = c(0.01, 0.03)), ...) {
  lang <- if (lang %in% names(.plot_month_abbr)) lang else "pt"
  rng  <- range(as.Date(x), na.rm = TRUE)
  span <- as.numeric(diff(rng))
  mon  <- .plot_month_abbr[[lang]]

  fmt_day  <- function(d) paste(format(d, "%d"), mon[as.integer(format(d, "%m"))])
  fmt_mon  <- function(d) paste(mon[as.integer(format(d, "%m"))], format(d, "%Y"))
  fmt_year <- function(d) format(d, "%Y")

  spec <- if (span <= 14)        list("1 day",    fmt_day)
          else if (span <= 70)   list("1 week",   fmt_day)
          else if (span <= 200)  list("1 month",  fmt_mon)
          else if (span <= 800)  list("3 months", fmt_mon)
          else if (span <= 365 * 6)  list("1 year", fmt_year)
          else if (span <= 365 * 25) list("2 years", fmt_year)
          else list("5 years", fmt_year)

  ggplot2::scale_x_date(
    breaks = scales::breaks_width(spec[[1]]),
    labels = spec[[2]],
    expand = expand,
    guide  = ggplot2::guide_axis(check.overlap = TRUE),
    ...
  )
}

#' Factor whose levels follow the numeric order of an embedded number
#'
#' `"Lag 14"` sorts before `"Lag 3"` as text; this orders by the number found
#' in each label.
#' @param x Character vector of labels containing a number.
#' @keywords internal
#' @noRd
.plot_ordered <- function(x) {
  u <- unique(as.character(x))
  # first number of each label ("15-59 anos" -> 15, "Lag 14" -> 14, "75+" -> 75)
  num <- suppressWarnings(as.numeric(sub("^[^0-9]*([0-9]+(\\.[0-9]+)?).*$", "\\1", u)))
  num[!grepl("[0-9]", u)] <- NA_real_
  lv <- if (anyNA(num)) sort(u) else u[order(num, u)]
  factor(as.character(x), levels = lv)
}

#' Human-readable, translated axis label (with units) for a climate column
#'
#' Maps package column names (`tair_dry_bulb_c`, `rainfall_mm`, `rh_mean_porc`,
#' ...) to labels such as "Air temperature, dry bulb (\u00B0C)"; unknown names
#' fall back to a prettified version of the column name (units from suffix).
#' @param col Column name.
#' @param lang `"pt"`, `"en"` or `"es"`.
#' @keywords internal
#' @noRd
.plot_var_label <- function(col, lang = "pt") {
  lang <- if (lang %in% c("pt", "en", "es")) lang else "pt"
  d <- list(
    tair_dry_bulb_c = c(pt = "Temperatura do ar, bulbo seco (\u00B0C)",
                        en = "Air temperature, dry bulb (\u00B0C)",
                        es = "Temperatura del aire, bulbo seco (\u00B0C)"),
    tair_max_c  = c(pt = "Temperatura m\u00E1xima do ar (\u00B0C)",
                    en = "Maximum air temperature (\u00B0C)",
                    es = "Temperatura m\u00E1xima del aire (\u00B0C)"),
    tair_min_c  = c(pt = "Temperatura m\u00EDnima do ar (\u00B0C)",
                    en = "Minimum air temperature (\u00B0C)",
                    es = "Temperatura m\u00EDnima del aire (\u00B0C)"),
    rainfall_mm = c(pt = "Precipita\u00E7\u00E3o (mm)", en = "Rainfall (mm)",
                    es = "Precipitaci\u00F3n (mm)"),
    rh_mean_porc = c(pt = "Umidade relativa m\u00E9dia (%)",
                     en = "Mean relative humidity (%)",
                     es = "Humedad relativa media (%)"),
    rh_max_porc = c(pt = "Umidade relativa m\u00E1xima (%)",
                    en = "Maximum relative humidity (%)",
                    es = "Humedad relativa m\u00E1xima (%)"),
    rh_min_porc = c(pt = "Umidade relativa m\u00EDnima (%)",
                    en = "Minimum relative humidity (%)",
                    es = "Humedad relativa m\u00EDnima (%)"),
    patm_mb     = c(pt = "Press\u00E3o atmosf\u00E9rica (mb)",
                    en = "Atmospheric pressure (mb)",
                    es = "Presi\u00F3n atmosf\u00E9rica (mb)"),
    ws_gust_m_s = c(pt = "Rajada de vento (m/s)", en = "Wind gust (m/s)",
                    es = "R\u00E1faga de viento (m/s)"),
    sr_kj_m2    = c(pt = "Radia\u00E7\u00E3o solar (kJ/m\u00B2)",
                    en = "Solar radiation (kJ/m\u00B2)",
                    es = "Radiaci\u00F3n solar (kJ/m\u00B2)"),
    hi_c   = c(pt = "\u00CDndice de calor (\u00B0C)", en = "Heat index (\u00B0C)",
               es = "\u00CDndice de calor (\u00B0C)"),
    utci_c = c(pt = "UTCI (\u00B0C)", en = "UTCI (\u00B0C)", es = "UTCI (\u00B0C)"),
    wbgt_c = c(pt = "WBGT (\u00B0C)", en = "WBGT (\u00B0C)", es = "WBGT (\u00B0C)"),
    thi_c  = c(pt = "\u00CDndice temperatura-umidade (\u00B0C)",
               en = "Temperature-humidity index (\u00B0C)",
               es = "\u00CDndice temperatura-humedad (\u00B0C)")
  )
  key <- sub("_lag[0-9]+$", "", col)
  if (!is.null(d[[key]])) return(unname(d[[key]][[lang]]))
  .dlnm_var_label(key)
}
