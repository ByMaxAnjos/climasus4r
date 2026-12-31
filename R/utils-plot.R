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
          else if (span <= 366 * 12) list("1 year", fmt_year)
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
  strategy <- .plot_strategy_label(key, lang)
  if (!is.null(strategy)) return(strategy)
  .dlnm_var_label(key)
}

# Label of a column created by a strategy of sus_climate_aggregate(), e.g.
# "rainfall_mm_sum_w14" -> "Rainfall (mm), 14-day total"; NULL for other columns
#' @keywords internal
#' @noRd
.plot_strategy_label <- function(col, lang) {
  spec <- list(
    "^(.+)_sum_w(\\d+)$" = c("\\1", pt = "total de \\2 dias", en = "\\2-day total", es = "total de \\2 d\u00EDas"),
    "^(.+)_mean_w(\\d+)$" = c("\\1", pt = "m\u00E9dia de \\2 dias", en = "\\2-day mean", es = "media de \\2 d\u00EDas"),
    "^off(\\d+)to(\\d+)_(.+)$" = c("\\3", pt = "\\1 a \\2 dias antes", en = "\\1 to \\2 days before", es = "\\1 a \\2 d\u00EDas antes"),
    "^lag(\\d+)_(.+)$" = c("\\2", pt = "\\1 dias antes", en = "\\1 days before", es = "\\1 d\u00EDas antes"),
    "^wwin(\\d+)_(.+)$" = c("\\2", pt = "ponderada em \\1 dias", en = "weighted over \\1 days", es = "ponderada en \\1 d\u00EDas"),
    "^season_(.+)$" = c("\\1", pt = "esta\u00E7\u00E3o anterior", en = "previous season", es = "estaci\u00F3n anterior")
  )
  for (pattern in names(spec)) {
    if (grepl(pattern, col)) {
      base <- sub(pattern, spec[[pattern]][[1L]], col)
      return(paste0(.plot_var_label(base, lang), ", ", sub(pattern, spec[[pattern]][[lang]], col)))
    }
  }
  days <- c(pt = "Dias", en = "Days", es = "D\u00EDas")[[lang]]
  within <- c(pt = "em", en = "in", es = "en")[[lang]]
  pattern <- "^n(exc|cold)(\\d+)_(gt|lt)([^_]+)_(.+)$"
  if (grepl(pattern, col)) {
    sign <- if (sub(pattern, "\\3", col) == "gt") ">" else "<"
    limit <- sub("p", ".", sub(pattern, "\\4", col))
    return(sprintf("%s: %s %s %s (%s %s)", .plot_var_label(sub(pattern, "\\5", col), lang),
                   tolower(days), sign, limit, within, sub(pattern, "\\2", col)))
  }
  pattern <- "^gdd_w(\\d+)tbase(.+)$"
  if (grepl(pattern, col)) {
    return(sprintf("%s (\u00B0C), base %s, %s %s",
                   c(pt = "Graus-dia", en = "Degree-days", es = "Grados-d\u00EDa")[[lang]],
                   sub(pattern, "\\2", col), sub(pattern, "\\1", col), tolower(days)))
  }
  NULL
}

#' Number labels in the convention of the language (1.234,5 in pt/es; 1,234.5 in en)
#' @keywords internal
#' @noRd
.plot_num <- function(lang = "pt", ...) {
  en <- identical(lang, "en")
  scales::label_number(big.mark = if (en) "," else ".", decimal.mark = if (en) "." else ",", ...)
}

#' Breaks for counts: whole numbers when the axis spans at least two units
#' @keywords internal
#' @noRd
.plot_count_breaks <- function(lims) {
  b <- scales::breaks_extended(5)(lims)
  if (diff(range(lims)) >= 2) b <- unique(round(b))
  b
}

#' Round breaks (0, 1, 10, 100...) for data already transformed with log1p()
#'
#' Default breaks are even in log1p units and read as 6, 54, 402.
#' @keywords internal
#' @noRd
.plot_log1p_breaks <- function(lims) {
  top <- expm1(max(lims))
  if (top < 3) return(log1p(scales::breaks_extended(4)(c(0, max(top, 0.1)))))
  tens <- 10^(0:ceiling(log10(top)))
  b <- if (top > 300) c(0, tens) else sort(c(0, tens, 3 * tens))
  b <- log1p(b)
  b[b >= min(lims) - 1e-9 & b <= max(lims) + 1e-9]
}

#' Breaks and labels of a count scale, linear or log1p-transformed
#' @return List with `breaks` and `labels`, for any continuous scale.
#' @keywords internal
#' @noRd
.plot_count_axis <- function(lang = "pt", log = FALSE) {
  num <- .plot_num(lang)
  if (!log) return(list(breaks = .plot_count_breaks, labels = num))
  list(breaks = .plot_log1p_breaks, labels = function(x) num(round(expm1(x), 6)))
}
