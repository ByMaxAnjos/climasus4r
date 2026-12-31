# =============================================================================
# sus_data_plot_aggregate_ts.R
# Publication-quality time-series visualisation of aggregated DATASUS outcomes
#
# Types:
#   "epidemic"  -- Area + smooth curve over time
#   "seasonal"  -- Monthly boxplot distribution
#   "heatmap"   -- Calendar tile (year x month)
#   "trend"     -- Annual bar chart with YoY % change
# Palettes: ggsci (lancet, nejm, jco, uchicago) + viridis fallback
# Style: The Lancet / Nature Medicine  PT / EN / ES
# =============================================================================

# -- NSE variable declarations (suppresses R CMD CHECK warnings) --------------
utils::globalVariables(c(
  # epidemic
  ".date", ".val", ".y", ".label",
  # seasonal
  ".month_num", ".month_lbl", ".val_s",
  # heatmap
  "year_val", "month_num", ".fill_val",
  # trend
  ".year_val", ".annual_total", ".pct_change", ".label_pct",
  # shared
  "date", "._ts_muni_key"
))

# -- Local i18n ---------------------------------------------------------------
.ts_msgs <- list(

  title = list(
    pt = "S\u00E9rie Temporal: Desfechos de Sa\u00FAde",
    en = "Health Outcomes Time Series",
    es = "Serie Temporal: Resultados de Salud"
  ),
  warn_short_period_seasonal = list(
    pt = "[METODOLOGIA] Periodo de apenas {n_days} dias ({n_yrs} ano(s)). Decomposicao sazonal geralmente precisa de pelo menos 2 anos completos para captar o ciclo anual; interprete com cautela.",
    en = "[METODOLOGIA] Only {n_days} days ({n_yrs} year(s)) of data. Seasonal decomposition usually needs at least 2 full years to capture the annual cycle; interpret with caution.",
    es = "[METODOLOGIA] Solo {n_days} dias ({n_yrs} ano(s)) de datos. La descomposicion estacional generalmente necesita al menos 2 anos completos para captar el ciclo anual; interprete con cautela."
  ),
  detecting_col = list(
    pt = "Detectando coluna de desfecho...",
    en = "Detecting outcome column...",
    es = "Detectando columna de desenlace..."
  ),
  col_detected = list(
    pt = "Coluna detectada: {col}",
    en = "Column detected: {col}",
    es = "Columna detectada: {col}"
  ),
  no_col = list(
    pt = "Nenhuma coluna de desfecho encontrada. Use {.arg value_col}.",
    en = "No outcome column found. Use {.arg value_col}.",
    es = "No se encontr\u00F3 columna de desenlace. Use {.arg value_col}."
  ),
  combined_sum = list(
    pt = "{n_from} linhas somadas por data (e grupo): {n_to} pontos no gr\u00E1fico.",
    en = "{n_from} rows added up by date (and group): {n_to} points in the plot.",
    es = "{n_from} filas sumadas por fecha (y grupo): {n_to} puntos en el gr\u00E1fico."
  ),
  combined_mean = list(
    pt = "M\u00E9dia de {n_from} linhas por data (e grupo): {n_to} pontos no gr\u00E1fico.",
    en = "Mean of {n_from} rows by date (and group): {n_to} points in the plot.",
    es = "Promedio de {n_from} filas por fecha (y grupo): {n_to} puntos en el gr\u00E1fico."
  ),
  wrong_stage = list(
    pt = "Dados devem estar no stage 'aggregate' (ou posterior). Stage atual: {stage}.",
    en = "Data must be at stage 'aggregate' (or later). Current stage: {stage}.",
    es = "Los datos deben estar en stage 'aggregate' (o posterior). Stage actual: {stage}."
  ),
  no_date = list(
    pt = "Coluna de data n\u00E3o encontrada. Esperada: 'date' ou 'data'.",
    en = "Date column not found. Expected: 'date' or 'data'.",
    es = "Columna de fecha no encontrada. Esperada: 'date' o 'data'."
  ),
  warn_lang = list(
    pt = "Idioma '{lang}' n\u00E3o suportado. Usando 'pt'.",
    en = "Language '{lang}' not supported. Using 'pt'.",
    es = "Idioma '{lang}' no admitido. Usando 'pt'."
  ),
  done = list(
    pt = "Gr\u00E1fico gerado: {n} linhas, tipo '{type}'.",
    en = "Plot generated: {n} rows, type '{type}'.",
    es = "Gr\u00E1fico generado: {n} filas, tipo '{type}'."
  ),
  materialise = list(
    pt = "Materializando dataset Arrow...",
    en = "Materialising Arrow dataset...",
    es = "Materializando dataset Arrow..."
  ),
  subtitle_total = list(pt = "Total: {total} {what} | {from} a {to}",
                        en = "Total: {total} {what} | {from} to {to}",
                        es = "Total: {total} {what} | {from} a {to}"),
  subtitle_mean = list(pt = "{from} a {to}", en = "{from} to {to}", es = "{from} a {to}"),
  caption = list(
    pt = "Fonte: DATASUS / Minist\u00E9rio da Sa\u00FAde",
    en = "Source: DATASUS / Brazilian Ministry of Health",
    es = "Fuente: DATASUS / Ministerio de Salud de Brasil"
  ),
  title_epidemic = list(
    pt = "Curva epid\u00EAmica de {what}",
    en = "Epidemic curve of {what}",
    es = "Curva epid\u00E9mica de {what}"
  ),
  title_seasonal = list(
    pt = "Distribui\u00E7\u00E3o sazonal de {what}",
    en = "Seasonal distribution of {what}",
    es = "Distribuci\u00F3n estacional de {what}"
  ),
  title_heatmap = list(
    pt = "Mapa de calor mensal de {what}",
    en = "Monthly heatmap of {what}",
    es = "Mapa de calor mensual de {what}"
  ),
  title_trend = list(
    pt = "Tend\u00EAncia anual de {what}",
    en = "Annual trend in {what}",
    es = "Tendencia anual de {what}"
  ),
  # axis / label helpers
  outcome = list(
    pt = c(deaths = "\u00D3bitos", admissions = "Interna\u00E7\u00F5es", births = "Nascimentos",
           cases = "Casos", procedures = "Procedimentos", facilities = "Estabelecimentos",
           events = "Eventos notificados"),
    en = c(deaths = "Deaths", admissions = "Hospitalizations", births = "Births",
           cases = "Cases", procedures = "Procedures", facilities = "Facilities",
           events = "Reported events"),
    es = c(deaths = "Muertes", admissions = "Hospitalizaciones", births = "Nacimientos",
           cases = "Casos", procedures = "Procedimientos", facilities = "Establecimientos",
           events = "Eventos notificados")
  ),
  per_unit = list(
    pt = c(day = "por dia", week = "por semana", epiweek = "por semana", month = "por m\u00EAs",
           quarter = "por trimestre", season = "por esta\u00E7\u00E3o", year = "por ano"),
    en = c(day = "per day", week = "per week", epiweek = "per week", month = "per month",
           quarter = "per quarter", season = "per season", year = "per year"),
    es = c(day = "por d\u00EDa", week = "por semana", epiweek = "por semana", month = "por mes",
           quarter = "por trimestre", season = "por estaci\u00F3n", year = "por a\u00F1o")
  ),
  mean_of = list(pt = "M\u00E9dia: ", en = "Mean: ", es = "Media: "),
  x_year   = list(pt = "Ano",   en = "Year",  es = "A\u00F1o"),
  x_date   = list(pt = "Data",  en = "Date",  es = "Fecha"),
  x_month  = list(pt = "M\u00EAs", en = "Month", es = "Mes"),
  log_note = list(pt = "\n(escala log)", en = "\n(log scale)", es = "\n(escala log)"),
  month_abbr = list(
    pt = c("Jan", "Fev", "Mar", "Abr", "Mai", "Jun",
           "Jul", "Ago", "Set", "Out", "Nov", "Dez"),
    en = c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
           "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"),
    es = c("Ene", "Feb", "Mar", "Abr", "May", "Jun",
           "Jul", "Ago", "Sep", "Oct", "Nov", "Dic")
  ),
  loading_meta = list(
    pt = "Carregando metadados municipais...",
    en = "Loading municipality metadata...",
    es = "Cargando metadatos municipales..."
  ),
  city_filter = list(
    pt = "Filtrando municipio(s): {city}",
    en = "Filtering municipality/cities: {city}",
    es = "Filtrando municipio(s): {city}"
  ),
  no_muni_col = list(
    pt = "Nenhuma coluna de codigo municipal encontrada para aplicar {.arg city}.",
    en = "No municipality-code column found to apply {.arg city}.",
    es = "No se encontro columna de codigo municipal para aplicar {.arg city}."
  )
)

# helper to retrieve a message key for a given language
.tsm <- function(key, lang = "pt", ...) {
  entry <- .ts_msgs[[key]]
  if (is.null(entry)) return(key)
  txt <- entry[[lang]] %||% entry[["pt"]]
  if (...length() > 0L) glue::glue(txt, .envir = rlang::env(...)) else txt
}

# =============================================================================
# -- AXIS LABELS ---------------------------------------------------------------
# =============================================================================

# Columns that are averaged, not added up, over rows of the same date
#' @keywords internal
#' @noRd
.ts_is_mean <- function(value_col) {
  grepl("^(mean|median|min|max|sd|q[0-9]{2}|taxa|rate|tasa)_", value_col)
}

# What is being counted: "Casos", "Deaths"...; other columns by their own name
#' @keywords internal
#' @noRd
.ts_outcome <- function(value_col, lang) {
  key <- switch(value_col,
    n_obitos = , n_deaths = , n_muertes = "deaths",
    n_internacoes = , n_hospitalizations = , n_hospitalizaciones = "admissions",
    n_nascimentos = , n_births = , n_nacimientos = "births",
    n_casos = , n_cases = "cases",
    n_procedimentos = , n_procedures = , n_procedimientos = "procedures",
    n_estabelecimentos = , n_establishments = , n_establecimientos = "facilities",
    count = , n = , total = "events",
    NULL
  )
  if (is.null(key)) .ts_legend_title(value_col, lang) else .ts_msgs$outcome[[lang]][[key]]
}

# Default title of each plot type: "Curva epidemica de casos"
#' @keywords internal
#' @noRd
.ts_title <- function(key, value_col, lang) {
  .tsm(key, lang, what = tolower(.ts_outcome(value_col, lang)))
}

# Three or more panels side by side: every other month, or the names touch
#' @keywords internal
#' @noRd
.ts_month_labels <- function(month_abbr, faceted, facet_ncol) {
  if (faceted && facet_ncol >= 3L) month_abbr[c(FALSE, TRUE)] <- ""
  month_abbr
}

# Short y-axis title: "Casos por mes", with the scale on a second line
#' @keywords internal
#' @noRd
.ts_y_label <- function(value_col, unit, lang, log = FALSE) {
  per <- if (length(unit) == 1L && !is.na(unit) && !.ts_is_mean(value_col)) {
    unname(.ts_msgs$per_unit[[lang]][as.character(unit)])
  }
  if (length(per) == 0L || is.na(per)) per <- NULL
  paste0(paste(c(.ts_outcome(value_col, lang), per), collapse = " "),
         if (log) .tsm("log_note", lang))
}

# =============================================================================
# -- PALETTE HELPER ------------------------------------------------------------
# =============================================================================

#' @keywords internal
#' @noRd
.ts_palette <- function(palette, n = 8L) {
  if (requireNamespace("ggsci", quietly = TRUE)) {
    cols <- switch(
      palette,
      lancet   = ggsci::pal_lancet()(min(n, 9L)),
      nejm     = ggsci::pal_nejm()(min(n, 8L)),
      jco      = ggsci::pal_jco()(min(n, 10L)),
      uchicago = ggsci::pal_uchicago()(min(n, 9L)),
      grDevices::colorRampPalette(c("#185FA5", "#D85A30", "#1D9E75"))(n)
    )
  } else {
    cols <- grDevices::colorRampPalette(
      c("#185FA5", "#D85A30", "#1D9E75", "#9467BD", "#8C564B")
    )(n)
  }
  if (length(cols) < n) {
    cols <- grDevices::colorRampPalette(cols)(n)
  }
  cols
}

# =============================================================================
# -- THEME HELPER --------------------------------------------------------------
# =============================================================================

#' @keywords internal
#' @noRd
.ts_theme <- function(base_size = 11) {
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      panel.background   = ggplot2::element_rect(fill = "white", colour = NA),
      plot.background    = ggplot2::element_rect(fill = "white", colour = NA),
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(colour = "#EBEBEB", linewidth = 0.3),
      axis.line          = ggplot2::element_line(colour = "#333333", linewidth = 0.5),
      strip.background   = ggplot2::element_rect(fill = "grey95", colour = NA),
      strip.text         = ggplot2::element_text(colour = "grey20", face = "bold",
                                                  size = base_size * 0.85),
      axis.text.x        = ggplot2::element_text(angle = 45, hjust = 1),
      axis.title         = ggplot2::element_text(size = base_size * 0.9, colour = "#444441"),
      legend.position    = "bottom",
      legend.key.size    = ggplot2::unit(0.4, "cm"),
      legend.title       = ggplot2::element_text(face = "bold", size = base_size * 0.85),
      plot.title         = ggplot2::element_text(face = "bold",
                                                  size = base_size * 1.1, hjust = 0),
      plot.subtitle      = ggplot2::element_text(colour = "grey35",
                                                  size = base_size * 0.90, hjust = 0),
      plot.caption       = ggplot2::element_text(colour = "grey50",
                                                  size = base_size * 0.72, hjust = 1),
      plot.margin        = ggplot2::margin(12, 14, 10, 12),
      panel.spacing      = ggplot2::unit(0.8, "lines")
    )
}

# Order labels by the first number they contain ("5-9" < "10-14" < "60+");
# labels without digits go last. Factors keep their own level order.
#' @keywords internal
#' @noRd
.ts_ord_levels <- function(x) {
  if (is.factor(x)) return(levels(droplevels(x)))
  u <- unique(as.character(x[!is.na(x)]))
  num <- suppressWarnings(as.numeric(sub("^[^0-9]*([0-9]+).*$", "\\1", ifelse(grepl("[0-9]", u), u, NA_character_))))
  if (all(is.na(num))) return(sort(u))
  num[is.na(num)] <- Inf
  u[order(num, u)]
}

# Prettify a raw column name into a legend title (e.g. "faixa_etaria" -> "Faixa Etaria")
#' @keywords internal
#' @noRd
.ts_legend_title <- function(col, lang = "pt") {
  if (is.null(col) || !nzchar(col)) return(ggplot2::waiver())
  key <- tolower(col)
  dict <- list(
    age_group = c(pt = "Faixa et\u00E1ria (anos)", en = "Age group (years)", es = "Grupo de edad (a\u00F1os)"),
    faixa_etaria = c(pt = "Faixa et\u00E1ria (anos)", en = "Age group (years)", es = "Grupo de edad (a\u00F1os)"),
    faixa_etaria_ibge = c(pt = "Faixa et\u00E1ria (anos)", en = "Age group (years)", es = "Grupo de edad (a\u00F1os)"),
    sex = c(pt = "Sexo", en = "Sex", es = "Sexo"),
    sexo = c(pt = "Sexo", en = "Sex", es = "Sexo"),
    race = c(pt = "Ra\u00E7a/cor", en = "Race/ethnicity", es = "Raza/etnia"),
    raca_cor = c(pt = "Ra\u00E7a/cor", en = "Race/ethnicity", es = "Raza/etnia"),
    name_muni = c(pt = "Munic\u00EDpio", en = "Municipality", es = "Municipio"),
    municipio = c(pt = "Munic\u00EDpio", en = "Municipality", es = "Municipio"),
    abbrev_state = c(pt = "UF", en = "State", es = "Estado")
  )
  if (!is.null(dict[[key]])) return(unname(dict[[key]][lang]))
  txt <- gsub("[._]+", " ", col)
  tools::toTitleCase(txt)
}

# =============================================================================
# -- STAGE ORDER HELPER --------------------------------------------------------
# =============================================================================

#' @keywords internal
#' @noRd
.ts_stage_ok <- function(stage) {
  valid_later <- c("aggregate", "spatial", "climate", "census")
  isTRUE(stage %in% valid_later)
}

#' @keywords internal
#' @noRd
.ts_muni_code_cols <- function() {
  c(
    "codigo_municipio_residencia",
    "residence_municipality_code",
    "codigo_municipio_ocorrencia",
    "codigo_municipio_ocurrencia",
    "occurrence_municipality_code",
    "codigo_municipio_notificacao",
    "codigo_municipio_notificacion",
    "notification_municipality_code",
    "codigo_municipio_nascimento",
    "codigo_municipio_nacimiento",
    "birth_municipality_code",
    "codigo_municipio_paciente",
    "patient_municipality_code",
    "uf_municipio_estabelecimento",
    "facility_uf_municipality",
    "uf_municipio_establecimiento",
    "codigo_municipio",
    "municipality_code",
    "code_muni",
    "CODMUNRES",
    "MUNI_RES"
  )
}

#' @keywords internal
#' @noRd
.ts_is_muni_col <- function(col) {
  if (is.null(col) || is.na(col)) return(FALSE)
  col %in% .ts_muni_code_cols() ||
    grepl("municipio|municipality|muni|ibge", col, ignore.case = TRUE)
}

#' @keywords internal
#' @noRd
.ts_detect_muni_col <- function(df, preferred = NULL) {
  preferred <- preferred[!is.na(preferred) & preferred %in% names(df)]
  preferred <- preferred[vapply(preferred, .ts_is_muni_col, logical(1L))]
  if (length(preferred) > 0L) return(preferred[1L])

  priority <- .ts_muni_code_cols()
  found <- priority[priority %in% names(df)]
  if (length(found) > 0L) return(found[1L])

  fallback <- names(df)[vapply(names(df), .ts_is_muni_col, logical(1L))]
  if (length(fallback) > 0L) return(fallback[1L])

  NULL
}

#' @keywords internal
#' @noRd
.ts_load_muni_meta <- function(cache_dir, use_cache, lang, verbose) {
  if (!exists("get_spatial_municipio_cache", mode = "function")) {
    cli::cli_abort(
      "Municipality metadata helper {.fn get_spatial_municipio_cache} is not available."
    )
  }
  get_spatial_municipio_cache(cache_dir, use_cache, lang, verbose)
}

#' @keywords internal
#' @noRd
.ts_add_municipality_labels <- function(df, muni_cols, muni_meta) {
  if (length(muni_cols) == 0L || is.null(muni_meta) || nrow(muni_meta) == 0L) {
    return(list(df = df, replacements = list()))
  }

  meta <- muni_meta
  meta$._ts_muni_key <- substr(as.character(meta$municipio), 1L, 6L)
  name_col <- if ("name" %in% names(meta)) "name" else if ("no_accents" %in% names(meta)) "no_accents" else NULL
  uf_col <- if ("abbrev_state" %in% names(meta)) "abbrev_state" else if ("uf_code" %in% names(meta)) "uf_code" else NULL

  if (is.null(name_col)) {
    return(list(df = df, replacements = list()))
  }

  labels <- as.character(meta[[name_col]])
  if (!is.null(uf_col)) {
    labels <- paste0(labels, " (", meta[[uf_col]], ")")
  }

  lookup <- stats::setNames(labels, meta$._ts_muni_key)
  replacements <- list()

  for (col in unique(muni_cols)) {
    if (!col %in% names(df)) next
    label_col <- paste0(col, "_nome")
    if (label_col %in% names(df)) {
      label_col <- make.unique(c(names(df), label_col), sep = "_")[length(names(df)) + 1L]
    }

    keys <- substr(as.character(df[[col]]), 1L, 6L)
    values <- unname(lookup[keys])
    values[is.na(values)] <- as.character(df[[col]])[is.na(values)]
    df[[label_col]] <- values
    replacements[[col]] <- label_col
  }

  list(df = df, replacements = replacements)
}

# =============================================================================
# -- ONE VALUE PER DATE --------------------------------------------------------
# =============================================================================

# Aggregated data has one row per date x municipality x group. The plots show a
# series over time, so rows sharing the date (and the plotted group/panel) are
# combined first: counts and sums are added up; means, percentiles and rates are
# averaged. Drawing the raw rows gave a zigzag instead of the curve, and the
# loess smoother is quadratic in the number of points (2 million rows never end).
#' @keywords internal
#' @noRd
.ts_one_per_date <- function(df, value_col, keys) {
  keys <- unique(c("date", keys))
  df   <- dplyr::as_tibble(df)[unique(c(keys, value_col))]
  averaged <- .ts_is_mean(value_col)
  fun <- if (averaged) function(x) mean(x, na.rm = TRUE) else function(x) sum(x, na.rm = TRUE)
  out <- df |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::summarise(dplyr::across(dplyr::all_of(value_col), fun), .groups = "drop") |>
    dplyr::arrange(.data$date)
  if (nrow(out) == nrow(df)) return(list(df = df, combined = NULL))
  list(df = out, combined = if (averaged) "mean" else "sum")
}

# =============================================================================
# -- PLOT ENGINE: EPIDEMIC -----------------------------------------------------
# =============================================================================

#' @keywords internal
#' @noRd
.ts_epidemic <- function(df, value_col, group_col, facet_col, facet_ncol,
                         smooth_method, smooth_span, log_transform,
                         free_scales, pal, title, subtitle, caption,
                         date_labels, year_breaks, base_size, lang, y_lab) {

  df_e <- df |>
    dplyr::mutate(.date = as.Date(date), .val = .data[[value_col]])

  df_e$.y <- if (log_transform) log1p(df_e$.val) else df_e$.val
  axis    <- .plot_count_axis(lang, log_transform)
  y_scale <- ggplot2::scale_y_continuous(
    name   = y_lab,
    breaks = axis$breaks,
    labels = axis$labels,
    guide  = ggplot2::guide_axis(check.overlap = TRUE),
    expand = ggplot2::expansion(mult = c(0.01, 0.08))
  )

  primary_col   <- pal[[1L]]
  secondary_col <- pal[[6L]] %||% pal[[length(pal)]]

  has_group <- !is.null(group_col) && group_col %in% names(df_e)
  if (has_group) {
    df_e[[group_col]] <- factor(df_e[[group_col]], levels = .ts_ord_levels(df_e[[group_col]]))
  }

  if (has_group) {
    p <- ggplot2::ggplot(df_e, ggplot2::aes(
      x     = .date,
      y     = .y,
      color = .data[[group_col]],
      fill  = .data[[group_col]]
    )) +
      # identity: stacked areas put one group's outline on top of the others' total
      ggplot2::geom_area(alpha = 0.18, position = "identity", na.rm = TRUE) +
      ggplot2::geom_line(linewidth = 0.7, na.rm = TRUE)
  } else {
    p <- ggplot2::ggplot(df_e, ggplot2::aes(x = .date, y = .y)) +
      ggplot2::geom_area(alpha = 0.18, fill = primary_col, na.rm = TRUE) +
      ggplot2::geom_line(linewidth = 0.7, color = primary_col, na.rm = TRUE)
  }

  # Optional smoothing line
  if (!identical(smooth_method, "none")) {
    sm_method  <- switch(smooth_method,
      loess = "loess", gam = "gam", lm = "lm", "loess"
    )
    sm_formula <- if (smooth_method == "gam") {
      rlang::check_installed("mgcv", reason = "to use smooth_method = 'gam'")
      y ~ s(x, bs = "tp")
    } else {
      y ~ x
    }
    p <- p + ggplot2::geom_smooth(
      method    = sm_method,
      formula   = sm_formula,
      span      = smooth_span,
      se        = TRUE,
      color     = secondary_col,
      fill      = secondary_col,
      alpha     = 0.15,
      linewidth = 0.9,
      na.rm     = TRUE
    )
  }

  x_scale <- if (is.null(date_labels) && is.null(year_breaks)) {
    .plot_date_scale(df_e$.date, lang)
  } else {
    # user-specified breaks / labels
    ggplot2::scale_x_date(
      date_breaks = year_breaks %||% ggplot2::waiver(),
      date_labels = date_labels %||% ggplot2::waiver(),
      expand      = ggplot2::expansion(mult = c(0.01, 0.02))
    )
  }

  p <- p +
    x_scale +
    y_scale +
    ggplot2::labs(
      title    = title    %||% .ts_title("title_epidemic", value_col, lang),
      subtitle = subtitle,
      caption  = caption,
      x        = .tsm("x_date", lang),
      color    = .ts_legend_title(group_col, lang),
      fill     = .ts_legend_title(group_col, lang)
    ) +
    .ts_theme(base_size) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 0, hjust = 0.5)) +
    .plot_legend_theme(base_size)

  # the band of the smoother may go below zero; counts cannot
  if (all(df_e$.y >= 0, na.rm = TRUE)) p <- p + ggplot2::coord_cartesian(ylim = c(0, NA))

  if (has_group) {
    n_grps <- dplyr::n_distinct(df_e[[group_col]])
    p <- p +
      ggplot2::scale_color_manual(values = .ts_palette("lancet", n_grps)) +
      ggplot2::scale_fill_manual(values  = .ts_palette("lancet", n_grps))
  }

  if (!is.null(facet_col) && facet_col %in% names(df_e)) {
    p <- p + ggplot2::facet_wrap(
      stats::as.formula(paste0("~ ", facet_col)),
      ncol   = facet_ncol,
      scales = if (free_scales) "free_y" else "fixed"
    )
  }

  p
}

# =============================================================================
# -- PLOT ENGINE: SEASONAL -----------------------------------------------------
# =============================================================================

#' @keywords internal
#' @noRd
.ts_seasonal <- function(df, value_col, group_col, facet_col, facet_ncol,
                         log_transform, free_scales, pal, title, subtitle,
                         caption, base_size, lang, y_lab) {

  month_abbr <- .ts_msgs$month_abbr[[lang]] %||% .ts_msgs$month_abbr[["pt"]]

  df_s <- df |>
    dplyr::mutate(
      .date      = as.Date(date),
      .month_num = lubridate::month(.date),
      .month_lbl = factor(month_abbr[.month_num], levels = month_abbr),
      .val_s     = if (log_transform) log1p(.data[[value_col]]) else .data[[value_col]]
    )

  axis <- .plot_count_axis(lang, log_transform)

  primary_col   <- pal[[1L]]
  secondary_col <- pal[[6L]] %||% pal[[length(pal)]]

  if (!is.null(group_col) && group_col %in% names(df_s)) {
    df_s[[group_col]] <- factor(df_s[[group_col]], levels = .ts_ord_levels(df_s[[group_col]]))
  }

  fill_aes <- if (!is.null(group_col) && group_col %in% names(df_s)) {
    ggplot2::aes(x = .month_lbl, y = .val_s,
                 fill = .data[[group_col]])
  } else {
    ggplot2::aes(x = .month_lbl, y = .val_s,
                 fill = .month_lbl)
  }

  p <- ggplot2::ggplot(df_s, fill_aes) +
    ggplot2::geom_boxplot(
      alpha         = 0.60,
      outlier.size  = 1.0,
      outlier.alpha = 0.50,
      linewidth     = 0.35,
      fatten        = 1.5,
      width         = 0.65,
      color         = "grey30"
    ) +
    ggplot2::stat_summary(
      fun     = stats::median,
      geom    = "line",
      mapping = ggplot2::aes(group = 1),
      inherit.aes = TRUE,
      show.legend = FALSE,
      color   = secondary_col,
      linewidth = 0.90,
      alpha   = 0.85
    ) +
    ggplot2::stat_summary(
      fun     = stats::median,
      geom    = "point",
      show.legend = FALSE,
      color   = secondary_col,
      size    = 1.8,
      shape   = 21,
      fill    = "white",
      stroke  = 1.2
    ) +
    ggplot2::scale_y_continuous(
      name   = y_lab,
      breaks = axis$breaks,
      labels = axis$labels,
      guide  = ggplot2::guide_axis(check.overlap = TRUE)
    ) +
    ggplot2::scale_x_discrete(
      name   = .tsm("x_month", lang),
      labels = .ts_month_labels(month_abbr, isTRUE(facet_col %in% names(df_s)), facet_ncol),
      limits = month_abbr
    ) +
    ggplot2::labs(
      title    = title %||% .ts_title("title_seasonal", value_col, lang),
      subtitle = subtitle,
      caption  = caption,
      x        = .tsm("x_month", lang),
      fill     = .ts_legend_title(group_col, lang)
    ) +
    .ts_theme(base_size) +
    ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 0, hjust = 0.5)) +
    .plot_legend_theme(base_size)

  if (is.null(group_col) || !group_col %in% names(df_s)) {
    p <- p +
      ggplot2::scale_fill_manual(
        values = grDevices::colorRampPalette(pal)(12L),
        guide  = "none"
      )
  } else {
    n_grps <- dplyr::n_distinct(df_s[[group_col]])
    p <- p +
      ggplot2::scale_fill_manual(values = .ts_palette("lancet", n_grps))
  }

  if (!is.null(facet_col) && facet_col %in% names(df_s)) {
    p <- p + ggplot2::facet_wrap(
      stats::as.formula(paste0("~ ", facet_col)),
      ncol   = facet_ncol,
      scales = if (free_scales) "free_y" else "fixed"
    )
  }

  p
}

# =============================================================================
# -- PLOT ENGINE: HEATMAP ------------------------------------------------------
# =============================================================================

#' @keywords internal
#' @noRd
.ts_heatmap <- function(df, value_col, facet_col, facet_ncol,
                        log_transform, free_scales, pal, title, subtitle,
                        caption, base_size, lang, y_lab, monthly) {

  month_abbr <- .ts_msgs$month_abbr[[lang]] %||% .ts_msgs$month_abbr[["pt"]]

  df_h <- df |>
    dplyr::mutate(
      .date   = as.Date(date),
      year_val  = lubridate::year(.date),
      month_num = lubridate::month(.date)
    ) |>
    dplyr::group_by(year_val, month_num) |>
    dplyr::summarise(
      .fill_val = mean(.data[[value_col]], na.rm = TRUE),
      .groups   = "drop"
    )

  if (log_transform) {
    df_h <- df_h |> dplyr::mutate(.fill_val = log1p(.fill_val))
  }

  # Build heatmap palette (blue-gradient style)
  hm_pal <- grDevices::colorRampPalette(
    c("#F7FBFF", "#C6DBEF", "#6BAED6", "#2171B5", "#08306B")
  )(9L)

  # one value per month: the value itself; finer data: mean of the days or weeks
  fill_lab <- sub("\n", " ", if (monthly) y_lab else paste0(.tsm("mean_of", lang), tolower(y_lab)))
  axis <- .plot_count_axis(lang, log_transform)

  p <- ggplot2::ggplot(
    df_h,
    ggplot2::aes(
      x    = month_num,
      y    = factor(year_val),
      fill = .fill_val
    )
  ) +
    ggplot2::geom_tile(color = "white", linewidth = 0.4, na.rm = TRUE) +
    ggplot2::scale_fill_gradientn(
      colors   = hm_pal,
      na.value = "grey95",
      name     = fill_lab,
      breaks   = axis$breaks,
      labels   = axis$labels,
      guide = .plot_colorbar()
    ) +
    ggplot2::scale_x_continuous(
      breaks = 1:12,
      labels = month_abbr,
      expand = c(0, 0),
      name   = .tsm("x_month", lang),
      guide  = ggplot2::guide_axis(check.overlap = TRUE)
    ) +
    ggplot2::scale_y_discrete(expand = c(0, 0)) +
    ggplot2::labs(
      title    = title %||% .ts_title("title_heatmap", value_col, lang),
      subtitle = subtitle,
      caption  = caption,
      y        = .tsm("x_year", lang)
    ) +
    .ts_theme(base_size) +
    ggplot2::theme(
      legend.position   = "bottom",
      legend.direction  = "horizontal",
      axis.text.x       = ggplot2::element_text(angle = 0, hjust = 0.5,
                                                 size = base_size * 0.78),
      axis.text.y       = ggplot2::element_text(size = base_size * 0.78),
      panel.grid        = ggplot2::element_blank()
    ) +
    .plot_legend_theme(base_size)

  if (!is.null(facet_col) && facet_col %in% names(df)) {
    # re-build with facet grouping
    df_h2 <- df |>
      dplyr::mutate(
        .date     = as.Date(date),
        year_val  = lubridate::year(.date),
        month_num = lubridate::month(.date)
      ) |>
      dplyr::group_by(year_val, month_num, .data[[facet_col]]) |>
      dplyr::summarise(
        .fill_val = mean(.data[[value_col]], na.rm = TRUE),
        .groups   = "drop"
      )

    if (log_transform) df_h2 <- df_h2 |> dplyr::mutate(.fill_val = log1p(.fill_val))

    p <- ggplot2::ggplot(
      df_h2,
      ggplot2::aes(x = month_num, y = factor(year_val), fill = .fill_val)
    ) +
      ggplot2::geom_tile(color = "white", linewidth = 0.4, na.rm = TRUE) +
      ggplot2::scale_fill_gradientn(
        colors   = hm_pal,
        na.value = "grey95",
        name     = fill_lab,
        breaks   = axis$breaks,
      labels   = axis$labels,
        guide = .plot_colorbar()
      ) +
      ggplot2::scale_x_continuous(
        breaks = 1:12, labels = .ts_month_labels(month_abbr, TRUE, facet_ncol), expand = c(0, 0),
        name   = .tsm("x_month", lang),
        guide  = ggplot2::guide_axis(check.overlap = TRUE)
      ) +
      ggplot2::scale_y_discrete(expand = c(0, 0)) +
      ggplot2::labs(title = title %||% .ts_title("title_heatmap", value_col, lang), subtitle = subtitle, caption = caption, y = .tsm("x_year", lang)) +
      ggplot2::facet_wrap(
        stats::as.formula(paste0("~ ", facet_col)),
        ncol   = facet_ncol,
        scales = if (free_scales) "free_y" else "fixed"
      ) +
      .ts_theme(base_size) +
      ggplot2::theme(
        legend.position  = "bottom",
        legend.direction = "horizontal",
        axis.text.x      = ggplot2::element_text(angle = 0, hjust = 0.5,
                                                  size = base_size * 0.78),
        panel.grid       = ggplot2::element_blank()
      ) +
      .plot_legend_theme(base_size)
  }

  p
}

# =============================================================================
# -- PLOT ENGINE: TREND --------------------------------------------------------
# =============================================================================

#' @keywords internal
#' @noRd
.ts_trend <- function(df, value_col, facet_col, facet_ncol,
                      free_scales, pal, title, subtitle, caption,
                      base_size, lang) {

  primary_col <- pal[[1L]]
  y_lab  <- .ts_y_label(value_col, "year", lang)
  axis   <- .plot_count_axis(lang)
  # means and rates cannot be added up over the year
  annual <- if (.ts_is_mean(value_col)) mean else sum
  pct    <- .plot_num(lang, accuracy = 1, suffix = "%", style_positive = "plus")

  df_t <- df |>
    dplyr::mutate(
      .date     = as.Date(date),
      .year_val = lubridate::year(.date)
    ) |>
    dplyr::group_by(.year_val) |>
    dplyr::summarise(
      .annual_total = annual(.data[[value_col]], na.rm = TRUE),
      .groups       = "drop"
    ) |>
    dplyr::arrange(.year_val) |>
    dplyr::mutate(
      .pct_change = (.annual_total / dplyr::lag(.annual_total) - 1L) * 100,
      .label_pct  = ifelse(is.finite(.pct_change), pct(.pct_change), "")
    )

  p <- ggplot2::ggplot(
    df_t,
    ggplot2::aes(x = factor(.year_val), y = .annual_total)
  ) +
    ggplot2::geom_col(width = 0.72, alpha = 0.88, fill = primary_col,
                      show.legend = FALSE) +
    ggplot2::geom_text(
      ggplot2::aes(
        y     = .annual_total,
        label = .label_pct,
        color = .pct_change > 0
      ),
      vjust    = -0.5,
      size     = base_size * 0.27,
      fontface = "bold",
      na.rm    = TRUE
    ) +
    ggplot2::scale_color_manual(
      values = c("FALSE" = "#1F618D", "TRUE" = "#A93226"),
      guide  = "none"
    ) +
    ggplot2::scale_y_continuous(
      name   = y_lab,
      breaks = axis$breaks,
      labels = axis$labels,
      guide  = ggplot2::guide_axis(check.overlap = TRUE),
      expand = ggplot2::expansion(mult = c(0, 0.18))
    ) +
    ggplot2::labs(
      title    = title %||% .ts_title("title_trend", value_col, lang),
      subtitle = subtitle,
      caption  = caption,
      x        = .tsm("x_year", lang)
    ) +
    .ts_theme(base_size) +
    ggplot2::theme(
      panel.grid.major.x = ggplot2::element_blank(),
      axis.text.x        = ggplot2::element_text(angle = if (nrow(df_t) > 10) 45 else 0,
                                                 hjust = if (nrow(df_t) > 10) 1 else 0.5)
    )

  if (!is.null(facet_col) && facet_col %in% names(df)) {
    df_tf <- df |>
      dplyr::mutate(
        .date     = as.Date(date),
        .year_val = lubridate::year(.date)
      ) |>
      dplyr::group_by(.year_val, .data[[facet_col]]) |>
      dplyr::summarise(
        .annual_total = annual(.data[[value_col]], na.rm = TRUE),
        .groups       = "drop"
      ) |>
      dplyr::arrange(.data[[facet_col]], .year_val) |>
      dplyr::group_by(.data[[facet_col]]) |>
      dplyr::mutate(
        .pct_change = (.annual_total / dplyr::lag(.annual_total) - 1L) * 100,
        .label_pct  = ifelse(is.finite(.pct_change), pct(.pct_change), "")
      ) |>
      dplyr::ungroup()

    p <- ggplot2::ggplot(df_tf, ggplot2::aes(x = factor(.year_val), y = .annual_total)) +
      ggplot2::geom_col(width = 0.72, alpha = 0.88, fill = primary_col,
                        show.legend = FALSE) +
      ggplot2::geom_text(
        ggplot2::aes(y = .annual_total, label = .label_pct, color = .pct_change > 0),
        vjust = -0.5, size = base_size * 0.27, fontface = "bold", na.rm = TRUE
      ) +
      ggplot2::scale_color_manual(
        values = c("FALSE" = "#1F618D", "TRUE" = "#A93226"),
        guide  = "none"
      ) +
      ggplot2::scale_y_continuous(
        name   = y_lab,
        breaks = axis$breaks,
        labels = axis$labels,
        expand = ggplot2::expansion(mult = c(0, 0.18))
      ) +
      ggplot2::labs(
        title    = title %||% .ts_title("title_trend", value_col, lang),
        subtitle = subtitle,
        caption  = caption,
        x        = .tsm("x_year", lang)
      ) +
      ggplot2::facet_wrap(
        stats::as.formula(paste0("~ ", facet_col)),
        ncol   = facet_ncol,
        scales = if (free_scales) "free_y" else "fixed"
      ) +
      .ts_theme(base_size) +
      ggplot2::theme(
        panel.grid.major.x = ggplot2::element_blank(),
        axis.text.x        = ggplot2::element_text(angle = if (dplyr::n_distinct(df_tf$.year_val) > 10) 45 else 0,
                                                   hjust = if (dplyr::n_distinct(df_tf$.year_val) > 10) 1 else 0.5)
      )
  }

  p
}

# =============================================================================
# EXPORTED FUNCTION
# =============================================================================

#' Time-Series Plot of Aggregated DATASUS Health Outcomes
#'
#' Produces publication-quality time-series visualisations (epidemic curve,
#' seasonal boxplot, calendar heatmap, or annual trend) from a `climasus_df`
#' dataset at stage `"aggregate"` or later. Colour palettes are powered by
#' [ggsci] (Lancet, NEJM, JCO, UChicago). An interactive [plotly] widget can
#' be returned with `interactive = TRUE`.
#'
#' @param df A `climasus_df` at stage `"aggregate"` or later (output of
#'   [sus_data_aggregate()]).
#' @param value_col Character. Name of the outcome column to plot. If `NULL`
#'   (default), the function auto-detects the first matching column from:
#'   `n_obitos`, `n_internacoes`, `n_nascimentos`, `n_casos`,
#'   `n_procedimentos`, `n_estabelecimentos`, and their English / Spanish
#'   equivalents.
#' @param group_col Character scalar, column name, default `NULL`. Optional column used for colour-grouping in
#'   `"epidemic"` and `"seasonal"` plots.
#' @param facet_col Character. Optional column for `facet_wrap()` panels.
#' @param facet_ncol Integer. Number of facet columns. Default `3L`.
#' @param plot_type Character scalar or vector, one or more of `"epidemic"`,
#'   `"seasonal"`, `"heatmap"`, `"trend"`, e.g. `c("epidemic", "trend")`. When multiple types are supplied, plots are
#'   assembled with [patchwork] (one column for two plots, two columns for more). Default: `"epidemic"`.
#' @param smooth_method Character. Smoothing method for the `"epidemic"` plot:
#'   `"loess"` (default), `"gam"`, or `"lm"`.
#' @param smooth_span Numeric. Span for LOESS smoothing. Default `0.25`.
#' @param log_transform Logical. Apply `log1p` transformation on the y-axis
#'   for `"epidemic"` and `"seasonal"` plots, and to the fill scale in
#'   `"heatmap"`. Default `FALSE`.
#' @param free_scales Logical. Allow free y-axis scales in faceted plots.
#'   Default `TRUE`.
#' @param palette Character. Colour palette. One of `"lancet"` (default),
#'   `"nejm"`, `"jco"`, `"uchicago"`, or `"viridis"`.
#' @param title Character. Plot title. Auto-generated if `NULL`.
#' @param subtitle Character. Plot subtitle. `NULL` auto-generates one from
#'   the total of the outcome and the date range.
#' @param caption Character. Figure caption. `NULL` uses the DATASUS source
#'   string for the selected language.
#' @param theme_style Character. Reserved for future theme variants.
#'   Currently only `"publication"` (default) is implemented.
#' @param date_labels Character. `strftime` format string for x-axis date
#'   labels of the epidemic curve. When neither `date_labels` nor `year_breaks`
#'   is supplied (default), breaks and localized month labels adapt
#'   automatically to the time span (days, weeks, months or years).
#' @param year_breaks Character. `date_breaks` string for the x-axis (e.g.
#'   `"3 months"`). Overrides the adaptive default.
#' @param base_size Numeric. Base font size for the ggplot2 theme. Default `11`.
#' @param interactive Logical. Return a [plotly::ggplotly()] widget instead of
#'   a static ggplot2 object. Default `FALSE`.
#' @param city Character vector of municipality names (e.g. `"Natal"`,
#'   `c("Natal", "Mossoro")`) or 6-/7-digit IBGE codes. `NULL` (default) = all.
#'   When supplied, the plot is filtered to those municipalities before
#'   rendering. Names are resolved through `municipio_meta`, with accent
#'   tolerance, using the same cache as [sus_data_filter_demographics()].
#' @param use_cache Logical. Cache municipality metadata to disk when city
#'   filtering or municipality labels are needed. Default `TRUE`.
#' @param cache_dir Character. Directory for municipality metadata cache.
#'   Default `"~/.climasus4r_cache/spatial"`.
#' @param lang Character. Language for labels and messages: `"pt"` (default),
#'   `"en"`, or `"es"`.
#' @param verbose Logical. Print progress messages. Default `TRUE`.
#'
#' @return Invisibly returns the ggplot2 object (or plotly widget when
#'   `interactive = TRUE`). Side effect: prints the plot in the active graphics
#'   device.
#'
#' @section Supported systems:
#' Automatically adapts the y-axis label to SINAN, SIM, SIH, SINASC, SIA, and CNES
#' via outcome column auto-detection, with the time unit of [sus_data_aggregate()]
#' (e.g. "Cases per month").
#'
#' @seealso [sus_data_aggregate()], [sus_data_plot_aggregate_map()],
#'   [sus_data_plot_demographics()]
#'
#' @examples
#' \dontrun{
#' # Epidemic curve, Portuguese labels
#' sus_data_plot_aggregate_ts(df_agg, lang = "pt")
#'
#' # Seasonal boxplot, log-transformed
#' sus_data_plot_aggregate_ts(
#'   df_agg,
#'   plot_type     = "seasonal",
#'   log_transform = TRUE,
#'   lang          = "en"
#' )
#'
#' # Calendar heatmap by group
#' sus_data_plot_aggregate_ts(
#'   df_agg,
#'   plot_type  = "heatmap",
#'   facet_col  = "municipio",
#'   facet_ncol = 2L,
#'   lang       = "pt"
#' )
#'
#' # Multi-panel: epidemic + trend
#' sus_data_plot_aggregate_ts(
#'   df_agg,
#'   plot_type = c("epidemic", "trend"),
#'   lang      = "en"
#' )
#'
#' # Interactive plotly widget
#' sus_data_plot_aggregate_ts(df_agg, interactive = TRUE)
#' }
#'
#' @export
#' @importFrom dplyr mutate group_by summarise arrange ungroup n_distinct
#'   case_when lag
#' @importFrom lubridate year month floor_date
#' @importFrom stats median as.formula
#' @importFrom cli cli_h1 cli_alert_info cli_alert_success cli_alert_warning
#'   cli_abort
#' @importFrom rlang check_installed .data
#' @importFrom scales comma
sus_data_plot_aggregate_ts <- function(
    df,
    value_col     = NULL,
    group_col     = NULL,
    facet_col     = NULL,
    facet_ncol    = 3L,
    plot_type     = "epidemic",
    smooth_method = "loess",
    smooth_span   = 0.25,
    log_transform = FALSE,
    free_scales   = TRUE,
    palette       = "lancet",
    title         = NULL,
    subtitle      = NULL,
    caption       = NULL,
    theme_style   = "publication",
    date_labels   = "%b/%y",
    year_breaks   = "3 months",
    base_size     = 11,
    interactive   = FALSE,
    city          = NULL,
    use_cache     = TRUE,
    cache_dir     = "~/.climasus4r_cache/spatial",
    lang          = "pt",
    verbose       = TRUE
) {

  # -- 1. Dependency checks -----------------------------------------------------
  rlang::check_installed(
    c("ggplot2", "scales"),
    reason = "to run {.fn sus_data_plot_aggregate_ts}"
  )

  # -- 2. Validate lang ---------------------------------------------------------
  if (!lang %in% c("pt", "en", "es")) {
    cli::cli_alert_warning(
      .tsm("warn_lang", "pt", lang = lang)
    )
    lang <- "pt"
  }

  # -- 3. Materialise Arrow / lazy inputs ---------------------------------------
  if (inherits(df, c("arrow_dplyr_query", "Dataset", "ArrowTabular", "Table"))) {
    if (verbose) cli::cli_alert_info(.tsm("materialise", lang))
    meta_backup <- tryCatch(sus_meta(df), error = function(e) list())
    df <- dplyr::collect(df)
    if (length(meta_backup) > 0L) df <- new_climasus_df(df, meta_backup)
  }

  # -- 4. Validate data.frame ---------------------------------------------------
  if (!is.data.frame(df)) {
    cli::cli_abort(c(
      "Input {.arg df} must be a {.cls data.frame} or collectable Arrow object.",
      "i" = "Use {.fn sus_data_import} to create a {.cls climasus_df}."
    ))
  }
  if (nrow(df) == 0L) {
    cli::cli_abort("{.arg df} has 0 rows. Nothing to plot.")
  }

  # -- 5. Stage validation ------------------------------------------------------
  if (inherits(df, "climasus_df")) {
    current_stage <- sus_meta(df, "stage")
    if (!.ts_stage_ok(current_stage)) {
      stage <- current_stage %||% "unknown"
      cli::cli_alert_warning(.tsm("wrong_stage", lang, stage = stage))
    }
  }

  time_unit <- if (inherits(df, "climasus_df")) sus_meta(df, "temporal")$unit

  # -- 6. Validate plot_type ----------------------------------------------------
  valid_types  <- c("epidemic", "seasonal", "heatmap", "trend")
  plot_type    <- match.arg(plot_type, choices = valid_types, several.ok = TRUE)
  bad_types    <- setdiff(plot_type, valid_types)
  if (length(bad_types) > 0L) {
    cli::cli_abort(
      "{.arg plot_type} must be one or more of: {.val {valid_types}}. Unknown: {.val {bad_types}}"
    )
  }

  # -- 7. Validate smooth_method ------------------------------------------------
  valid_smooth <- c("loess", "gam", "lm", "none")
  if (!smooth_method %in% valid_smooth) {
    cli::cli_alert_warning(
      "{.arg smooth_method} '{smooth_method}' unknown. Using 'loess'."
    )
    smooth_method <- "loess"
  }

  # -- 8. Date column detection -------------------------------------------------
  date_candidates <- c("date", "data", "DT_NOTIFIC", "DTOBITO", "DT_INTER",
                       "DTNASC", "DT_COMPET", "dt_obito", "dt_inter",
                       "dt_notific", "dt_nasc", "dt_compet")
  date_col_found <- NULL
  for (cand in date_candidates) {
    if (cand %in% names(df)) {
      date_col_found <- cand
      break
    }
  }
  if (is.null(date_col_found)) {
    cli::cli_abort(.tsm("no_date", lang))
  }
  # normalise to a column named "date" for downstream engines
  if (date_col_found != "date") {
    df <- df |> dplyr::mutate(date = as.Date(.data[[date_col_found]]))
  } else {
    df <- df |> dplyr::mutate(date = as.Date(.data[["date"]]))
  }

  # -- 9. Outcome column auto-detection -----------------------------------------
  outcome_candidates <- c(
    "n_obitos", "n_internacoes", "n_nascimentos", "n_casos",
    "n_procedimentos", "n_estabelecimentos",
    "n_deaths", "n_hospitalizations", "n_births", "n_procedures",
    "n_establishments",
    "n_muertes", "n_hospitalizaciones", "n_nacimientos",
    "n_procedimientos", "n_establecimientos",
    "count", "n", "total"
  )

  if (!is.null(value_col)) {
    if (!value_col %in% names(df)) {
      cli::cli_abort(
        "{.arg value_col} '{value_col}' not found in {.arg df}."
      )
    }
  } else {
    if (verbose) cli::cli_alert_info(.tsm("detecting_col", lang))
    for (cand in outcome_candidates) {
      if (cand %in% names(df)) {
        value_col <- cand
        break
      }
    }
    if (is.null(value_col)) {
      cli::cli_abort(.tsm("no_col", lang))
    }
    if (verbose) {
      col <- value_col
      cli::cli_alert_success(.tsm("col_detected", lang, col = col))
    }
  }

  # -- 10. Validate group_col / facet_col ---------------------------------------
  if (!is.null(group_col) && !group_col %in% names(df)) {
    cli::cli_alert_warning(
      "{.arg group_col} '{group_col}' not found in {.arg df}. Ignoring."
    )
    group_col <- NULL
  }
  if (!is.null(facet_col) && !facet_col %in% names(df)) {
    cli::cli_alert_warning(
      "{.arg facet_col} '{facet_col}' not found in {.arg df}. Ignoring."
    )
    facet_col <- NULL
  }

  # -- 10b. Municipality labels and optional city filter -----------------------
  muni_cols <- unique(c(group_col, facet_col))
  muni_cols <- muni_cols[!is.na(muni_cols) & vapply(muni_cols, .ts_is_muni_col, logical(1L))]

  city_muni_col <- NULL
  if (!is.null(city) && length(city) > 0L) {
    city_muni_col <- .ts_detect_muni_col(df, preferred = c(facet_col, group_col))
    if (is.null(city_muni_col)) {
      cli::cli_abort(.tsm("no_muni_col", lang))
    }
    muni_cols <- unique(c(muni_cols, city_muni_col))
  }

  if (length(muni_cols) > 0L) {
    if (verbose) cli::cli_alert_info(.tsm("loading_meta", lang))
    muni_meta <- .ts_load_muni_meta(cache_dir, use_cache, lang, verbose)

    if (!is.null(city) && length(city) > 0L) {
      resolved <- resolve_city_input_internal(city, muni_meta, lang, verbose)
      city_codes6 <- unique(substr(resolved$codes, 1L, 6L))
      city_label <- paste(city, collapse = ", ")
      if (verbose) cli::cli_alert_info(.tsm("city_filter", lang, city = city_label))
      df <- df |>
        dplyr::mutate(._ts_muni_key = substr(as.character(.data[[city_muni_col]]), 1L, 6L)) |>
        dplyr::filter(.data$._ts_muni_key %in% city_codes6) |>
        dplyr::select(-._ts_muni_key)
    }

    labelled <- .ts_add_municipality_labels(df, muni_cols, muni_meta)
    df <- labelled$df

    if (!is.null(group_col) && group_col %in% names(labelled$replacements)) {
      group_col <- labelled$replacements[[group_col]]
    }
    if (!is.null(facet_col) && facet_col %in% names(labelled$replacements)) {
      facet_col <- labelled$replacements[[facet_col]]
    }
  }

  # -- 11. Build palette --------------------------------------------------------
  pal <- .ts_palette(palette, n = 8L)

  if (verbose) cli::cli_h1(.tsm("title", lang))

  # -- 11b. Auto-subtitle and caption -------------------------------------------
  n_obs  <- nrow(df)
  period <- range(as.Date(df$date), na.rm = TRUE)
  my <- function(d) paste(.plot_month_abbr[[lang]][as.integer(format(d, "%m"))], format(d, "%Y"))
  auto_subtitle <- if (.ts_is_mean(value_col)) {
    .tsm("subtitle_mean", lang, from = my(period[1]), to = my(period[2]))
  } else {
    .tsm("subtitle_total", lang, total = .plot_num(lang)(sum(df[[value_col]], na.rm = TRUE)),
         what = tolower(.ts_outcome(value_col, lang)), from = my(period[1]), to = my(period[2]))
  }
  plot_subtitle <- subtitle %||% auto_subtitle
  plot_caption  <- caption  %||% paste0(.tsm("caption", lang), " | climasus4r")

  one <- .ts_one_per_date(df, value_col, c(group_col, facet_col))
  df  <- one$df
  if (verbose && !is.null(one$combined)) {
    cli::cli_alert_info(.tsm(paste0("combined_", one$combined), lang,
      n_from = scales::comma(n_obs), n_to = scales::comma(nrow(df))))
  }

  if ("seasonal" %in% plot_type) {
    n_days <- tryCatch(as.numeric(diff(range(as.Date(df$date), na.rm = TRUE))), error = function(e) NA_real_)
    if (!is.na(n_days) && n_days < 730) {
      cli::cli_alert_warning(.tsm("warn_short_period_seasonal", lang,
        n_days = round(n_days), n_yrs = round(n_days / 365.25, 1)))
    }
  }

  # Adaptive localized date axis unless the user supplied date_labels/year_breaks
  date_labels_eff <- if (missing(date_labels)) NULL else date_labels
  year_breaks_eff <- if (missing(year_breaks)) NULL else year_breaks

  y_lab <- .ts_y_label(value_col, time_unit, lang, log_transform)
  # several plots: subtitle and source once, for the whole figure
  several <- length(plot_type) > 1L
  if (several) {
    fig_subtitle  <- plot_subtitle
    fig_caption   <- plot_caption
    plot_subtitle <- plot_caption <- NULL
  }

  # -- 12. Dispatch to plot engines ---------------------------------------------
  plots <- lapply(plot_type, function(tp) {
    switch(
      tp,
      epidemic = .ts_epidemic(
        df            = df,
        value_col     = value_col,
        group_col     = group_col,
        facet_col     = facet_col,
        facet_ncol    = facet_ncol,
        smooth_method = smooth_method,
        smooth_span   = smooth_span,
        log_transform = log_transform,
        free_scales   = free_scales,
        pal           = pal,
        title         = title,
        subtitle      = plot_subtitle,
        caption       = plot_caption,
        date_labels   = date_labels_eff,
        year_breaks   = year_breaks_eff,
        base_size     = base_size,
        lang          = lang,
        y_lab         = y_lab
      ),
      seasonal = .ts_seasonal(
        df            = df,
        value_col     = value_col,
        group_col     = group_col,
        facet_col     = facet_col,
        facet_ncol    = facet_ncol,
        log_transform = log_transform,
        free_scales   = free_scales,
        pal           = pal,
        title         = title,
        subtitle      = plot_subtitle,
        caption       = plot_caption,
        base_size     = base_size,
        lang          = lang,
        y_lab         = y_lab
      ),
      heatmap = .ts_heatmap(
        df            = df,
        value_col     = value_col,
        facet_col     = facet_col,
        facet_ncol    = facet_ncol,
        log_transform = log_transform,
        free_scales   = free_scales,
        pal           = pal,
        title         = title,
        subtitle      = plot_subtitle,
        caption       = plot_caption,
        base_size     = base_size,
        lang          = lang,
        y_lab         = y_lab,
        monthly       = identical(time_unit, "month")
      ),
      trend = .ts_trend(
        df          = df,
        value_col   = value_col,
        facet_col   = facet_col,
        facet_ncol  = facet_ncol,
        free_scales = free_scales,
        pal         = pal,
        title       = title,
        subtitle    = plot_subtitle,
        caption     = plot_caption,
        base_size   = base_size,
        lang        = lang
      )
    )
  })

  # -- 13. Assemble output ------------------------------------------------------
  if (length(plots) == 1L) {
    out <- plots[[1L]]
  } else {
    rlang::check_installed("patchwork", reason = "to combine multiple plot types")
    # three or more in one column leave no height for the axes
    out <- patchwork::wrap_plots(plots, ncol = if (length(plots) > 2L) 2L else 1L) +
      patchwork::plot_annotation(
        subtitle = fig_subtitle, caption = fig_caption,
        theme = .ts_theme(base_size) + ggplot2::theme(plot.margin = ggplot2::margin(6, 6, 6, 6))
      )
  }

  # -- 14. Interactive conversion -----------------------------------------------
  if (interactive) {
    rlang::check_installed("plotly", reason = "to use {.arg interactive = TRUE}")
    out <- plotly::ggplotly(out)
  }

  # -- 15. Done message ---------------------------------------------------------
  if (verbose) {
    n    <- n_obs
    type <- paste(plot_type, collapse = "+")
    cli::cli_alert_success(.tsm("done", lang, n = n, type = type))
  }

  # draw once, where someone is looking; elsewhere (Rscript, knitr, the Studio) the
  # caller renders the returned plot, and printing here doubled the work
  if (base::interactive()) {
    print(out)
    return(invisible(out))
  }
  out
}
