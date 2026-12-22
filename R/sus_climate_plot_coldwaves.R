#' Plot and Analyze Coldwave Events
#'
#' @description
#' Visualizes and analyzes the results from `sus_climate_compute_coldwaves()`.
#' Provides multiple visualization types including a Gantt-style timeline of
#' events, a calendar heatmap, an intensity-vs-duration scatter plot, and an
#' annual trend bar chart.
#'
#' Use it after [sus_climate_compute_coldwaves()]; data can be restricted to
#' stations, methods and years before plotting.
#'
#' @param cw_result A `climasus_cw` list (with elements `events`, `daily`,
#'   `summary`) returned by [sus_climate_compute_coldwaves()]. Anything else
#'   errors.
#' @param type Single character string (partial matching allowed). Type of
#'   plot to generate; default `"timeline"`:
#'   * `"timeline"`: Gantt-style timeline of coldwave events.
#'   * `"calendar"`: Calendar heatmap of coldwave days (all methods combined
#'     via `cw_any` when `method = NULL`, otherwise the first method given).
#'   * `"intensity"`: Scatter plot of duration vs. coldest temperature.
#'   * `"trend"`: Bar chart of number of events per year.
#' @param station_code Character vector or `NULL` (default, all stations).
#'   One or more station codes, e.g. `"A101"` or `c("A101", "A122")`.
#' @param method Character vector or `NULL` (default, all methods). Method
#'   name(s) as in the result, e.g. `"EHF"` or `c("WHO", "INMET")`. For
#'   `type = "calendar"` only the first value is used.
#' @param year Numeric vector or `NULL` (default, all years). A single year
#'   (`2023`), a range (`2020:2023`) or explicit years (`c(2019, 2023)`; exactly
#'   those years, not the span). Useful for calendar plots.
#' @param interactive Logical scalar. If `TRUE` (default), returns an
#'   interactive Plotly chart (requires \pkg{plotly}); if `FALSE`, a static
#'   ggplot2 chart.
#' @param color_palette Single character string. Name of a \pkg{ggsci} palette
#'   without the `pal_` prefix (e.g. `"npg"`, `"lancet"`, `"jco"`). Default
#'   `"npg"`; blue tones are extracted for cold-event emphasis.
#' @param lang Single character string: `"pt"` (default), `"en"` or `"es"`
#'   for labels and titles; other values error.
#' @param save_plot Single character string or `NULL` (default, do not save).
#'   File path to save the plot: use `".html"` when `interactive = TRUE`
#'   (needs \pkg{htmlwidgets}) or an image extension such as `".png"` when
#'   `interactive = FALSE` (saved at 10 x 6 inches, 300 dpi).
#'
#' @return A `ggplot` object (`interactive = FALSE`) or a `plotly` object
#'   (`interactive = TRUE`). If no events remain after filtering, a warning is
#'   issued and `NULL` is returned.
#'
#' @examples
#' \dontrun{
#' cw <- df_indicators |> sus_climate_compute_coldwaves(method = c("WHO", "EHF"))
#' sus_climate_plot_coldwaves(cw, type = "timeline", lang = "pt")
#' sus_climate_plot_coldwaves(cw, type = "trend", interactive = FALSE)
#' }
#'
#' @seealso [sus_climate_compute_coldwaves()], [sus_climate_plot_heatwaves()],
#'   [cw_get_events()]
#'
#' @export
#' @importFrom dplyr filter mutate group_by summarise select
#' @importFrom lubridate year month day
#' @importFrom cli cli_abort cli_warn
#' @importFrom rlang sym
sus_climate_plot_coldwaves <- function(
    cw_result,
    type          = c("timeline", "calendar", "intensity", "trend"),
    station_code  = NULL,
    method        = NULL,
    year          = NULL,
    interactive   = TRUE,
    color_palette = "npg",
    lang          = "pt",
    save_plot     = NULL
) {
  rlang::check_installed(
    c("ggplot2", "ggsci", "lubridate", "dplyr"),
    reason = "to run sus_climate_plot_coldwaves()"
  )
  if (interactive) {
    rlang::check_installed("plotly", reason = "for interactive plots")
  }

  type <- match.arg(type)
  lang <- match.arg(lang, c("pt", "en", "es"))

  if (!is.list(cw_result) || !all(c("events", "daily", "summary") %in% names(cw_result))) {
    cli::cli_abort("cw_result must be the output list from sus_climate_compute_coldwaves().")
  }

  events_df  <- cw_result$events
  daily_df   <- cw_result$daily
  summary_df <- cw_result$summary

  # Apply filters
  if (!is.null(station_code)) {
    events_df  <- dplyr::filter(events_df,  station_code %in% !!station_code)
    daily_df   <- dplyr::filter(daily_df,   station_code %in% !!station_code)
    summary_df <- dplyr::filter(summary_df, station_code %in% !!station_code)
  }
  if (!is.null(method)) {
    events_df  <- dplyr::filter(events_df,  method %in% !!method)
    summary_df <- dplyr::filter(summary_df, method %in% !!method)
  }
  if (!is.null(year)) {
    events_df  <- dplyr::filter(events_df,  lubridate::year(start_date) %in% !!year)
    daily_df   <- dplyr::filter(daily_df,   lubridate::year(date_day)   %in% !!year)
    summary_df <- dplyr::filter(summary_df, year %in% !!year)
  }

  if (nrow(events_df) == 0) {
    cli::cli_warn("No coldwave events found after applying filters.")
    return(NULL)
  }

  colors <- .get_cw_palette(color_palette)

  p <- switch(type,
    "timeline"  = .plot_cw_timeline(events_df, colors, lang),
    "calendar"  = .plot_cw_calendar(daily_df, method, year, colors, lang),
    "intensity" = .plot_cw_intensity(events_df, colors, lang),
    "trend"     = .plot_cw_trend(summary_df, colors, lang)
  )

  if (interactive) {
    p <- plotly::ggplotly(p, tooltip = "text") |>
      plotly::layout(
        hoverlabel = list(bgcolor = "white", font = list(family = "Arial", size = 12)),
        margin     = list(t = 50, b = 50, l = 50, r = 50)
      ) |>
      plotly::config(displayModeBar = TRUE, displaylogo = FALSE)
  }

  if (!is.null(save_plot)) {
    if (interactive) {
      rlang::check_installed("htmlwidgets", reason = "to save interactive plots")
      htmlwidgets::saveWidget(p, file = save_plot, selfcontained = TRUE)
    } else {
      ggplot2::ggsave(filename = save_plot, plot = p, width = 10, height = 6, dpi = 300)
    }
  }

  p
}


# =============================================================================
# HELPER FUNCTIONS
# =============================================================================

.get_cw_palette <- function(palette_name) {
  pal_func <- tryCatch(
    utils::getFromNamespace(paste0("pal_", palette_name), "ggsci"),
    error = function(e) {
      cli::cli_warn("Palette '{palette_name}' not found. Using 'npg' instead.")
      ggsci::pal_npg
    }
  )
  cols <- pal_func()(10)
  list(
    low     = "#4DBBD5FF",  # light blue
    severe  = "#3C5488FF",  # dark blue
    extreme = "#8B1A4AFF",  # deep violet / purple
    neutral = "#E0E0E0",
    text    = "#333333",
    bg      = "#FFFFFF"
  )
}

.translate_cw_intensity_class <- function(events, labels) {
  events$intensity_class <- base::gsub("Low Intensity \\(LICW\\)", labels$low,     events$intensity_class)
  events$intensity_class <- base::gsub("Severe \\(SCW\\)",         labels$severe,  events$intensity_class)
  events$intensity_class <- base::gsub("Extreme \\(ECW\\)",        labels$extreme, events$intensity_class)
  events$intensity_class <- base::gsub("Unknown",                  labels$unknown, events$intensity_class)
  events
}

.cw_theme <- function() {
  .cw_theme_base() + .plot_legend_theme(12) +
    ggplot2::theme(legend.box = "vertical")
}

.cw_theme_base <- function() {
  ggplot2::theme_classic(base_size = 12) +
    ggplot2::theme(
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(color = "#EBEBEB", linewidth = 0.3),
      axis.line          = ggplot2::element_line(color = "#333333", linewidth = 0.5),
      plot.title         = ggplot2::element_text(face = "bold", size = 13, hjust = 0,
                                                  color = "#2C3E50"),
      plot.subtitle      = ggplot2::element_text(size = 10, color = "#4A4A4A", hjust = 0),
      plot.caption       = ggplot2::element_text(size = 8, color = "#777777", hjust = 1),
      axis.title         = ggplot2::element_text(size = 10, color = "#34495E"),
      axis.text          = ggplot2::element_text(size = 9, color = "#5F5E5A"),
      legend.title       = ggplot2::element_text(face = "bold", size = 10, color = "#2C3E50"),
      legend.text        = ggplot2::element_text(size = 9, color = "#34495E"),
      legend.position    = "bottom",
      legend.key.size    = ggplot2::unit(0.4, "cm"),
      strip.text         = ggplot2::element_text(face = "bold", size = 10, color = "#2C3E50"),
      strip.background   = ggplot2::element_rect(fill = "#ECF0F1", color = NA),
      plot.background    = ggplot2::element_rect(fill = "white", color = NA),
      panel.background   = ggplot2::element_rect(fill = "white", color = NA),
      plot.margin        = ggplot2::margin(12, 14, 10, 10)
    )
}

.CW_CAPTION <- "climasus4r \u2022 sus_climate_compute_coldwaves()"

.plot_cw_timeline <- function(events, colors, lang) {
  labels <- switch(lang,
    en = list(
      title    = "Coldwave Events Timeline",
      subtitle = "Duration and intensity of events across stations",
      x = "Date", y = "Station", dur = "Duration (days)", int = "Intensity",
      unknown = "Unknown",
      low     = "Low Intensity (LICW)",
      severe  = "Severe (SCW)",
      extreme = "Extreme (ECW)"
    ),
    pt = list(
      title    = "Linha do Tempo de Ondas de Frio",
      subtitle = "Dura\u00e7\u00e3o e intensidade dos eventos por esta\u00e7\u00e3o",
      x = "Data", y = "Esta\u00e7\u00e3o", dur = "Dura\u00e7\u00e3o (dias)", int = "Intensidade",
      unknown = "Desconhecida",
      low     = "Baixa Intensidade (LICW)",
      severe  = "Severa (SCW)",
      extreme = "Extrema (ECW)"
    ),
    es = list(
      title    = "L\u00ednea de Tiempo de Olas de Fr\u00edo",
      subtitle = "Duraci\u00f3n e intensidad de los eventos por estaci\u00f3n",
      x = "Fecha", y = "Estaci\u00f3n", dur = "Duraci\u00f3n (dias)", int = "Intensidad",
      unknown = "Desconocida",
      low     = "Baja Intensidad (LICW)",
      severe  = "Severa (SCW)",
      extreme = "Extrema (ECW)"
    )
  )

  if (!"intensity_class" %in% names(events)) events$intensity_class <- "Unknown"
  events$intensity_class[is.na(events$intensity_class)] <- "Unknown"
  if (lang %in% c("pt", "es")) events <- .translate_cw_intensity_class(events, labels)

  tooltip_template <- switch(lang,
    en = "<b>%s</b><br>Method: %s<br>Start: %s<br>End: %s<br>Duration: %d days<br>Coldest Temp: %.1f\u00b0C<br>Intensity: %s",
    pt = "<b>%s</b><br>M\u00e9todo: %s<br>In\u00edcio: %s<br>Fim: %s<br>Dura\u00e7\u00e3o: %d dias<br>Temp. Min: %.1f\u00b0C<br>Intensidade: %s",
    es = "<b>%s</b><br>M\u00e9todo: %s<br>Inicio: %s<br>Fin: %s<br>Duraci\u00f3n: %d dias<br>Temp. Min: %.1f\u00b0C<br>Intensidad: %s"
  )
  events$tooltip <- sprintf(
    tooltip_template,
    events$station_code, events$method,
    events$start_date, events$end_date,
    events$duration_days, events$temp_peak,
    events$intensity_class
  )

  p <- ggplot2::ggplot(events) +
    suppressWarnings(  # 'text' aes is consumed by plotly tooltips
    ggplot2::geom_segment(
      ggplot2::aes(
        x = start_date, xend = end_date,
        y = station_code, yend = station_code,
        color = intensity_class,
        linewidth = duration_days,
        text = tooltip
      ),
      alpha = 0.8
    )
    ) +
    ggplot2::scale_color_manual(
      values = setNames(
        c(colors$low, colors$severe, colors$extreme, "#8C8C8C"),
        c(labels$low, labels$severe, labels$extreme, labels$unknown)
      ),
      breaks = intersect(
        c(labels$low, labels$severe, labels$extreme, labels$unknown),
        unique(events$intensity_class)),
      name = labels$int,
      guide = ggplot2::guide_legend(override.aes = list(linewidth = 3, size = 3))
    ) +
    ggplot2::scale_linewidth_continuous(
      range = c(2, 8), name = labels$dur,
      breaks = function(l) { b <- pretty(l, 3); b[b == round(b) & b >= l[1] & b <= l[2]] }
    ) +
    .plot_date_scale(c(events$start_date, events$end_date), lang) +
    ggplot2::labs(title = labels$title, subtitle = labels$subtitle,
                  x = labels$x, y = labels$y, caption = .CW_CAPTION) +
    .cw_theme()

  p
}

.plot_cw_calendar <- function(daily, method, year, colors, lang) {
  labels <- switch(lang,
    en = list(
      title    = "Coldwave Calendar",
      subtitle = "Daily occurrence of coldwaves",
      x = "Month", y = "Day of month", fill = "Coldwave",
      yes = "Yes", no = "No", date = "Date", tmin = "Tmin"
    ),
    pt = list(
      title    = "Calend\u00e1rio de Ondas de Frio",
      subtitle = "Ocorr\u00eancia di\u00e1ria de ondas de frio",
      x = "M\u00eas", y = "Dia do m\u00eas", fill = "Onda de Frio",
      yes = "Sim", no = "N\u00e3o", date = "Data", tmin = "Tmin"
    ),
    es = list(
      title    = "Calendario de Olas de Fr\u00edo",
      subtitle = "Ocurrencia diaria de olas de fr\u00edo",
      x = "Mes", y = "D\u00eda del mes", fill = "Ola de Fr\u00edo",
      yes = "S\u00ed", no = "No", date = "Fecha", tmin = "Tmin"
    )
  )

  cw_col <- if (is.null(method)) "cw_any" else paste0("cw_", tolower(method[1]))
  if (!cw_col %in% names(daily)) {
    cli::cli_abort(sprintf("Column %s not found in daily data.", cw_col))
  }

  cal_data <- daily |>
    dplyr::mutate(
      year  = lubridate::year(date_day),
      month = factor(.plot_month_abbr[[lang]][lubridate::month(date_day)],
                     levels = .plot_month_abbr[[lang]]),
      day   = lubridate::day(date_day),
      is_cw = !!rlang::sym(cw_col)
    )

  tooltip_template <- sprintf(
    "%s: %%s<br>%s: %%.1f\u00b0C<br>%s: %%s",
    labels$date, labels$tmin, labels$fill
  )
  cal_data$tooltip <- sprintf(
    tooltip_template,
    cal_data$date_day,
    cal_data$tmin,
    ifelse(cal_data$is_cw, labels$yes, labels$no)
  )

  p <- ggplot2::ggplot(
      cal_data,
      ggplot2::aes(x = month, y = day, fill = is_cw, text = tooltip)
    ) +
    ggplot2::geom_tile(color = "white", linewidth = 0.5) +
    ggplot2::scale_fill_manual(
      values = c("TRUE" = colors$extreme, "FALSE" = colors$neutral),
      labels = c("TRUE" = labels$yes, "FALSE" = labels$no),
      name   = labels$fill
    ) +
    ggplot2::scale_y_reverse(breaks = 1:31) +
    ggplot2::labs(title = labels$title, subtitle = labels$subtitle,
                  x = labels$x, y = labels$y, caption = .CW_CAPTION) +
    .cw_theme() +
    ggplot2::theme(
      panel.grid.major = ggplot2::element_blank(),
      axis.text.y      = ggplot2::element_text(size = 8)
    )

  if (length(unique(cal_data$year)) > 1) {
    p <- p + ggplot2::facet_wrap(~year, ncol = 3)
  }

  p
}

.plot_cw_intensity <- function(events, colors, lang) {
  labels <- switch(lang,
    en = list(
      title    = "Coldwave Intensity vs Duration",
      subtitle = "Relationship between event length and coldest temperature",
      x = "Duration (days)", y = "Coldest Temperature (\u00b0C)",
      color = "Intensity",
      unknown = "Unknown",
      low     = "Low Intensity (LICW)",
      severe  = "Severe (SCW)",
      extreme = "Extreme (ECW)"
    ),
    pt = list(
      title    = "Intensidade vs Dura\u00e7\u00e3o da Onda de Frio",
      subtitle = "Rela\u00e7\u00e3o entre a dura\u00e7\u00e3o do evento e a temperatura m\u00ednima",
      x = "Dura\u00e7\u00e3o (dias)", y = "Temperatura M\u00ednima (\u00b0C)",
      color = "Intensidade",
      unknown = "Desconhecida",
      low     = "Baixa Intensidade (LICW)",
      severe  = "Severa (SCW)",
      extreme = "Extrema (ECW)"
    ),
    es = list(
      title    = "Intensidad vs Duraci\u00f3n de la Ola de Fr\u00edo",
      subtitle = "Relaci\u00f3n entre la duraci\u00f3n del evento y la temperatura m\u00ednima",
      x = "Duraci\u00f3n (dias)", y = "Temperatura M\u00ednima (\u00b0C)",
      color = "Intensidad",
      unknown = "Desconocida",
      low     = "Baja Intensidad (LICW)",
      severe  = "Severa (SCW)",
      extreme = "Extrema (ECW)"
    )
  )

  if (!"intensity_class" %in% names(events)) events$intensity_class <- "Unknown"
  events$intensity_class[is.na(events$intensity_class)] <- "Unknown"
  if (lang %in% c("pt", "es")) events <- .translate_cw_intensity_class(events, labels)

  tooltip_template <- switch(lang,
    en = "<b>%s</b><br>Date: %s<br>Duration: %d days<br>Coldest Temp: %.1f\u00b0C<br>Intensity: %s",
    pt = "<b>%s</b><br>Data: %s<br>Dura\u00e7\u00e3o: %d dias<br>Temp. Min: %.1f\u00b0C<br>Intensidade: %s",
    es = "<b>%s</b><br>Fecha: %s<br>Duraci\u00f3n: %d dias<br>Temp. Min: %.1f\u00b0C<br>Intensidad: %s"
  )
  events$tooltip <- sprintf(
    tooltip_template,
    events$station_code, events$start_date,
    events$duration_days, events$temp_peak,
    events$intensity_class
  )

  p <- ggplot2::ggplot(
      events,
      ggplot2::aes(
        x = duration_days, y = temp_peak,
        color = intensity_class, size = duration_days,
        text = tooltip
      )
    ) +
    suppressWarnings(ggplot2::geom_point(alpha = 0.7)) +
    ggplot2::scale_color_manual(
      values = setNames(
        c(colors$low, colors$severe, colors$extreme, "#8C8C8C"),
        c(labels$low, labels$severe, labels$extreme, labels$unknown)
      ),
      breaks = intersect(
        c(labels$low, labels$severe, labels$extreme, labels$unknown),
        unique(events$intensity_class)),
      name = labels$color,
      guide = ggplot2::guide_legend(override.aes = list(linewidth = 3, size = 3))
    ) +
    # Lower temp_peak = more extreme cold; reverse so visually higher = colder
    ggplot2::scale_y_reverse() +
    ggplot2::labs(title = labels$title, subtitle = labels$subtitle,
                  x = labels$x, y = labels$y, caption = .CW_CAPTION) +
    .cw_theme() +
    ggplot2::guides(size = "none")

  p
}

.plot_cw_trend <- function(summary_df, colors, lang) {
  labels <- switch(lang,
    en = list(
      title    = "Annual Coldwave Trend",
      subtitle = "Number of coldwave events per year by method",
      x = "Year", y = "Number of Events", fill = "Method",
      year = "Year", events = "Events"
    ),
    pt = list(
      title    = "Tend\u00eancia Anual de Ondas de Frio",
      subtitle = "N\u00famero de eventos de onda de frio por ano e metodo",
      x = "Ano", y = "N\u00famero de Eventos", fill = "M\u00e9todo",
      year = "Ano", events = "Eventos"
    ),
    es = list(
      title    = "Tendencia Anual de Olas de Fr\u00edo",
      subtitle = "N\u00famero de eventos de ola de fr\u00edo por ano y metodo",
      x = "A\u00f1o", y = "N\u00famero de Eventos", fill = "M\u00e9todo",
      year = "A\u00f1o", events = "Eventos"
    )
  )

  trend_data <- summary_df |>
    dplyr::group_by(year, method) |>
    dplyr::summarise(total_events = sum(n_events, na.rm = TRUE), .groups = "drop")

  tooltip_template <- sprintf(
    "%s: %%d<br>%s: %%s<br>%s: %%d",
    labels$year, labels$fill, labels$events
  )
  trend_data$tooltip <- sprintf(
    tooltip_template,
    trend_data$year, trend_data$method, trend_data$total_events
  )

  p <- ggplot2::ggplot(
      trend_data,
      ggplot2::aes(x = year, y = total_events, fill = method, text = tooltip)
    ) +
    ggplot2::geom_col(position = "dodge", alpha = 0.9) +
    ggplot2::scale_x_continuous(
      breaks = function(l) { b <- pretty(l); b[b == round(b)] }) +
    ggplot2::scale_y_continuous(
      breaks = function(l) { b <- pretty(l); b[b == round(b)] },
      expand = ggplot2::expansion(mult = c(0, 0.05))) +
    ggplot2::scale_fill_manual(
      values = .plot_complete_pal(c(
        "EHF"   = colors$extreme,
        "INMET" = colors$severe,
        "WHO"   = colors$low,
        "WMO"   = "#00A087FF",
        "UTCI"  = "#91D1C2FF",
        "WBGT"  = "#7E6148FF",
        "HI"    = "#F39B7FFF"
      ), trend_data$method),
      breaks = local({
        known <- c("EHF", "INMET", "WHO", "WMO", "UTCI", "WBGT", "HI")
        present <- unique(as.character(trend_data$method))
        c(intersect(known, present), setdiff(present, known))
      }),
      name = labels$fill
    ) +
    ggplot2::labs(title = labels$title, subtitle = labels$subtitle,
                  x = labels$x, y = labels$y, caption = .CW_CAPTION) +
    .cw_theme()

  p
}

# Declare NSE variables for R CMD check
utils::globalVariables(c(
  "day", "end_date", "intensity_class", "is_cw", "month",
  "n_events", "total_days_cw", "tooltip", "total_events", "year",
  "start_date", "duration_days", "temp_peak", "station_code",
  "date_day", "tmin", "method"
))
