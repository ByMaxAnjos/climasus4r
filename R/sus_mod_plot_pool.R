# =============================================================================
# sus_mod_plot_pool.R
# Visualisations from a climasus_pool object (pooled DLNM meta-analysis)
#
# Types:
#   "overall"   -- pooled exposure-response curve with CI ribbon
#   "forest"    -- city-specific RR forest plot (original + BLUP)
#   "spaghetti" -- city BLUP curves overlaid on the pooled curve
# =============================================================================

utils::globalVariables(c(
  "exposure", "rr", "lo", "hi",
  "city", "n", "blup_rr", "blup_lo", "blup_hi",
  "lag", "rr_lag", "est_orig", "est_blup", "series"
))

# -- Local i18n ---------------------------------------------------------------
.pool_plot_labels <- list(

  overall_title = list(
    pt = "Curva Exposi\u00E7\u00E3o-Resposta Agrupada",
    en = "Pooled Exposure-Response Curve",
    es = "Curva Exposici\u00F3n-Respuesta Agrupada"
  ),
  forest_title = list(
    pt = "Estimativas por Cidade (\u00B1 IC) \u2014 p75 da Exposi\u00E7\u00E3o",
    en = "City-Specific Estimates (\u00B1 CI) \u2014 Exposure p75",
    es = "Estimativas por Ciudad (\u00B1 IC) \u2014 p75 de Exposici\u00F3n"
  ),
  spaghetti_title = list(
    pt = "Curvas BLUP por Cidade + Estimativa Agrupada",
    en = "City BLUP Curves + Pooled Estimate",
    es = "Curvas BLUP por Ciudad + Estimativa Agrupada"
  ),

  x_exposure = list(
    pt = "Exposi\u00E7\u00E3o",
    en = "Exposure",
    es = "Exposici\u00F3n"
  ),
  y_rr   = list(
    pt = "Risco relativo (RR, IC 95%)",
    en = "Relative risk (RR, 95% CI)",
    es = "Riesgo relativo (RR, IC 95%)"
  ),
  y_city = list(pt = "Cidade",        en = "City",        es = "Ciudad"),

  forest_cap_blup = list(
    pt = "\u25C6 estimativa original  \u25CF BLUP",
    en = "\u25C6 original estimate  \u25CF BLUP",
    es = "\u25C6 estimativa original  \u25CF BLUP"
  ),
  cities = list(pt = "cidades", en = "cities", es = "ciudades"),

  leg_title = list(pt = "Estimativa", en = "Estimate", es = "Estimaci\u00F3n"),
  leg_original = list(
    pt = "Original (cidade)", en = "Original (city)", es = "Original (ciudad)"
  ),
  leg_blup = list(
    pt = "BLUP (encolhida)", en = "BLUP (shrunken)", es = "BLUP (encogida)"
  ),
  leg_city_blup = list(
    pt = "BLUP por cidade", en = "City BLUP", es = "BLUP por ciudad"
  ),
  leg_pooled = list(
    pt = "Agrupada (efeitos aleat\u00F3rios)",
    en = "Pooled (random effects)",
    es = "Agrupada (efectos aleatorios)"
  ),
  y_rr_city = list(
    pt = "Risco relativo (RR, IC 95%)",
    en = "Relative risk (RR, 95% CI)",
    es = "Riesgo relativo (RR, IC 95%)"
  ),

  ref_line_note = list(
    pt = "Linha tracejada: RR = 1 (sem efeito)",
    en = "Dashed line: RR = 1 (no effect)",
    es = "L\u00EDnea discontinua: RR = 1 (sin efecto)"
  ),
  ref_value_note = list(
    pt = "Linha pontilhada: exposi\u00E7\u00E3o de refer\u00EAncia",
    en = "Dotted line: reference exposure",
    es = "L\u00EDnea punteada: exposici\u00F3n de referencia"
  ),
  spaghetti_legend_note = list(
    pt = "Cinza: curvas BLUP por cidade  \u2022  Azul: estimativa agrupada",
    en = "Gray: per-city BLUP curves  \u2022  Blue: pooled estimate",
    es = "Gris: curvas BLUP por ciudad  \u2022  Azul: estimativa agrupada"
  ),
  source_cap = list(
    pt = "climasus4r \u2022 sus_mod_pool()",
    en = "climasus4r \u2022 sus_mod_pool()",
    es = "climasus4r \u2022 sus_mod_pool()"
  ),

  err_not_pool = list(
    pt = "{.arg x} deve ser um {.cls climasus_pool} de {.fn sus_mod_pool}.",
    en = "{.arg x} must be a {.cls climasus_pool} from {.fn sus_mod_pool}.",
    es = "{.arg x} debe ser un {.cls climasus_pool} de {.fn sus_mod_pool}."
  ),
  err_no_curve = list(
    pt = "Sem curva agrupada em {.code x$exposure_curve}. O agrupamento falhou.",
    en = "No pooled curve in {.code x$exposure_curve}. Pooling failed.",
    es = "Sin curva agrupada en {.code x$exposure_curve}. El agrupamiento fall\u00F3."
  ),
  warn_no_blup = list(
    pt = "Sem BLUPs em {.code x$blup_preds}. Mostrando apenas a curva agrupada.",
    en = "No BLUPs in {.code x$blup_preds}. Showing pooled curve only.",
    es = "Sin BLUPs en {.code x$blup_preds}. Mostrando solo la curva agrupada."
  ),
  warn_lang = list(
    pt = "Idioma '{lang}' n\u00E3o suportado. Usando 'pt'.",
    en = "Language '{lang}' not supported. Using 'pt'.",
    es = "Idioma '{lang}' no admitido. Usando 'pt'."
  )
)

.poolpl <- function(key, lang) {
  entry <- .pool_plot_labels[[key]]
  if (is.null(entry)) return(key)
  entry[[lang]] %||% entry[["pt"]]
}


# =============================================================================
# EXPORTED FUNCTION
# =============================================================================

#' Plots and Tables from a Pooled DLNM Meta-Analysis
#'
#' Produces exposure-response curves, city-specific forest plots, and BLUP
#' spaghetti plots from a `climasus_pool` object returned by [sus_mod_pool()].
#'
#' @section Plot types (`type`):
#' | `type` | Description |
#' |--------|-------------|
#' | `"overall"` | Pooled exposure-response curve with CI ribbon |
#' | `"forest"` | City-specific RR at exposure p75 with CI (original and BLUP) |
#' | `"spaghetti"` | Per-city BLUP curves overlaid on the pooled curve |
#'
#' @param x A `climasus_pool` object produced by [sus_mod_pool()]. Other
#'   classes error.
#' @param type Character scalar: `"overall"` (default; pooled curve from
#'   `$exposure_curve`, errors if empty), `"forest"` (per-city RR from
#'   `$city_table`, raw and BLUP) or `"spaghetti"` (per-city BLUP curves over
#'   the pooled curve; needs `$blup_preds`, otherwise a warning is issued and
#'   the `"overall"` plot is returned). Partial matching applies; other values
#'   error.
#' @param output_type Character scalar: `"plot"` (default), `"table"` (plotted
#'   data) or `"all"` (list with `$plot`, `$table`, `$data`).
#' @param interactive Logical scalar. `TRUE` converts the ggplot to a
#'   \pkg{plotly} widget (requires \pkg{plotly}). Default `FALSE`.
#' @param base_size Numeric scalar. Base font size in points for the ggplot2
#'   theme. Default `12L`.
#' @param save_plot Character scalar or `NULL` (default). Output path, e.g.
#'   `"pool.png"` (saved with [ggplot2::ggsave()], 9 x 5 in); with
#'   `interactive = TRUE` use an `.html` path (needs \pkg{htmlwidgets}).
#'   `NULL` does not save.
#' @param lang Character scalar: `"pt"` (default), `"en"`, `"es"`. Language of
#'   labels; unsupported values warn and fall back to `"pt"`.
#' @param verbose Logical scalar. If `TRUE` prints progress messages. Default
#'   `FALSE`.
#'
#' @return Depending on `output_type`:
#'   - `"plot"`: a `ggplot` (or `plotly` when `interactive = TRUE`) object.
#'   - `"table"`: the plotted data: `x$exposure_curve` for `"overall"`,
#'     `x$city_table` for `"forest"` and `"spaghetti"`.
#'   - `"all"`: a named list with `$plot`, `$table` and `$data` (identical to
#'     `$table`).
#'
#' @examples
#' \dontrun{
#' pool <- sus_mod_pool(fits, lang = "pt")
#'
#' sus_mod_plot_pool(pool, type = "overall",   lang = "pt")
#' sus_mod_plot_pool(pool, type = "forest",    lang = "en")
#' sus_mod_plot_pool(pool, type = "spaghetti", lang = "en")
#' out <- sus_mod_plot_pool(pool, output_type = "all")
#' out$table
#' }
#'
#' @seealso [sus_mod_pool()], [sus_mod_metaregression()],
#'   [sus_mod_plot_dlnm()]
#'
#' @export
#' @importFrom cli cli_h1 cli_alert_success cli_alert_warning cli_abort
#' @importFrom rlang check_installed
#' @importFrom glue glue
#' @importFrom purrr imap compact list_rbind
#' @importFrom tibble tibble
sus_mod_plot_pool <- function(
    x,
    type        = c("overall", "forest", "spaghetti"),
    output_type = c("plot", "table", "all"),
    interactive = FALSE,
    base_size   = 12L,
    save_plot   = NULL,
    lang        = c("pt", "en", "es"),
    verbose     = FALSE
) {
  type        <- match.arg(type)
  output_type <- match.arg(output_type)
  lang <- if (is.character(lang) && length(lang) == 1L) {
    if (!lang %in% c("pt", "en", "es")) {
      cli::cli_alert_warning(glue::glue(.poolpl("warn_lang", "pt")))
      "pt"
    } else {
      lang
    }
  } else {
    match.arg(lang)
  }

  if (!inherits(x, "climasus_pool"))
    cli::cli_abort(.poolpl("err_not_pool", lang))

  rlang::check_installed("ggplot2", reason = "to create plots with sus_mod_plot_pool()")
  if (verbose) cli::cli_h1("climasus4r \u2014 Pooled DLNM Plot")

  # -- Build plot and table ---------------------------------------------------
  if (type == "overall") {
    if (is.null(x$exposure_curve) || nrow(x$exposure_curve) == 0L)
      cli::cli_abort(.poolpl("err_no_curve", lang))
    p   <- .poolplot_overall(x, lang, base_size)
    tbl <- x$exposure_curve

  } else if (type == "forest") {
    if (is.null(x$city_table) || nrow(x$city_table) == 0L)
      cli::cli_abort(.poolpl("err_no_curve", lang))
    p   <- .poolplot_forest(x, lang, base_size)
    tbl <- x$city_table

  } else {  # spaghetti
    blup <- x$blup_preds
    if (is.null(blup) || all(vapply(blup, is.null, logical(1L)))) {
      cli::cli_alert_warning(.poolpl("warn_no_blup", lang))
      if (is.null(x$exposure_curve) || nrow(x$exposure_curve) == 0L)
        cli::cli_abort(.poolpl("err_no_curve", lang))
      p <- .poolplot_overall(x, lang, base_size)
    } else {
      p <- .poolplot_spaghetti(x, lang, base_size)
    }
    tbl <- x$city_table
  }

  # -- Interactive / save -----------------------------------------------------
  if (interactive) {
    rlang::check_installed("plotly", reason = "for interactive pool plots")
    p <- plotly::ggplotly(p)
  }
  if (!is.null(save_plot)) {
    if (interactive && inherits(p, "plotly")) {
      rlang::check_installed("htmlwidgets", reason = "to save interactive plots as HTML")
      htmlwidgets::saveWidget(p, save_plot, selfcontained = TRUE)
    } else {
      ggplot2::ggsave(save_plot, plot = p, width = 9, height = 5)
    }
    if (verbose) cli::cli_alert_success("Plot salvo em {.file {save_plot}}")
  }

  if (output_type == "plot")  return(p)
  if (output_type == "table") return(tbl)
  list(plot = p, table = tbl, data = tbl)
}


# =============================================================================
# INTERNAL BUILDERS
# =============================================================================

# Shared theme, aligned to the .cpa_theme() publication style used across the
# package's other plotting families (white panel, thin dark axis lines, only
# light major-y gridlines, bold left-aligned title, grey subtitle/caption).
#' @keywords internal
#' @noRd
.poolplot_theme <- function(base_size = 12) {
  ggplot2::theme_classic(base_size = base_size) +
    ggplot2::theme(
      panel.grid.minor   = ggplot2::element_blank(),
      panel.grid.major.x = ggplot2::element_blank(),
      panel.grid.major.y = ggplot2::element_line(
        color = "#EBEBEB", linewidth = 0.3),
      axis.line          = ggplot2::element_line(
        color = "#333333", linewidth = 0.5),
      plot.title         = ggplot2::element_text(
        face = "bold", size = base_size + 1, hjust = 0),
      plot.subtitle      = ggplot2::element_text(
        color = "#4A4A4A", size = base_size - 2, hjust = 0),
      plot.caption       = ggplot2::element_text(
        color = "#777777", size = base_size - 4, hjust = 1),
      axis.title         = ggplot2::element_text(size = base_size - 2, color = "#444441"),
      axis.text          = ggplot2::element_text(size = base_size - 3, color = "#5F5E5A"),
      legend.position    = "bottom",
      legend.key.size    = ggplot2::unit(0.4, "cm"),
      strip.text         = ggplot2::element_text(face = "bold", size = base_size - 2),
      plot.margin        = ggplot2::margin(12, 14, 10, 10)
    )
}

# Builds the shared "reference lines + data source" caption used by all
# three pool plot types, so the null-effect (RR = 1) and reference-exposure
# lines are always explicitly labelled instead of left for the reader to
# infer.
#' @keywords internal
#' @noRd
.poolplot_caption <- function(lang, extra = NULL, ref_value_line = TRUE) {
  parts <- c(
    .poolpl("ref_line_note", lang),
    if (ref_value_line) .poolpl("ref_value_note", lang),
    extra,
    .poolpl("source_cap", lang)
  )
  paste(parts, collapse = "\n")
}

#' @keywords internal
#' @noRd
.poolplot_overall <- function(x, lang, base_size) {
  ec   <- x$exposure_curve
  meta <- x$meta
  unit <- .cpa_unit_label(meta$climate_col)

  ggplot2::ggplot(ec, ggplot2::aes(x = exposure, y = rr)) +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lo, ymax = hi),
                         fill = "#4472C4", alpha = 0.15) +
    ggplot2::geom_line(color = "#4472C4", linewidth = 1.1) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = "gray30") +
    ggplot2::geom_vline(xintercept = meta$ref_value,
                        linetype = "dotted", color = "gray50") +
    ggplot2::labs(
      title    = .poolpl("overall_title", lang),
      subtitle = glue::glue(
        "{meta$outcome_col} \u2014 {meta$climate_col} | {meta$n_cities} {.poolpl('cities', lang)}"
      ),
      x       = paste0(.poolpl("x_exposure", lang), unit),
      y       = .poolpl("y_rr", lang),
      caption = .poolplot_caption(lang)
    ) +
    .poolplot_theme(base_size)
}

#' @keywords internal
#' @noRd
.poolplot_forest <- function(x, lang, base_size) {
  ct   <- x$city_table
  meta <- x$meta

  # Order by ascending RR so highest city is at the top of a horizontal plot
  ct      <- ct[order(ct$rr), ]
  ct$city <- factor(gsub("_", " ", ct$city), levels = gsub("_", " ", ct$city))

  has_blup    <- !all(is.na(ct$blup_rr))
  caption_txt <- .poolplot_caption(lang, ref_value_line = FALSE)

  lbl_orig <- .poolpl("leg_original", lang)
  lbl_blup <- .poolpl("leg_blup", lang)
  ct$est_orig <- factor(lbl_orig, levels = c(lbl_orig, lbl_blup))
  ct$est_blup <- factor(lbl_blup, levels = c(lbl_orig, lbl_blup))

  p <- ggplot2::ggplot(ct, ggplot2::aes(y = city)) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed", color = "gray40") +
    ggplot2::geom_errorbar(ggplot2::aes(xmin = lo, xmax = hi, color = est_orig),
                           width = 0.2, linewidth = 0.8, show.legend = FALSE,
                           orientation = "y") +
    ggplot2::geom_point(ggplot2::aes(x = rr, color = est_orig, shape = est_orig),
                        size = 3.5)

  if (has_blup) {
    p <- p +
      ggplot2::geom_errorbar(
        ggplot2::aes(xmin = blup_lo, xmax = blup_hi, color = est_blup),
        width = 0.2, linewidth = 0.8, show.legend = FALSE,
        orientation = "y",
        position = ggplot2::position_nudge(y = -0.3),
        na.rm = TRUE
      ) +
      ggplot2::geom_point(
        ggplot2::aes(x = blup_rr, color = est_blup, shape = est_blup),
        size = 3.0,
        position = ggplot2::position_nudge(y = -0.3),
        na.rm = TRUE
      )
  }

  leg_name <- .poolpl("leg_title", lang)
  p +
    ggplot2::scale_color_manual(
      name = leg_name, drop = FALSE,
      values = stats::setNames(c("gray45", "#4472C4"), c(lbl_orig, lbl_blup))
    ) +
    ggplot2::scale_shape_manual(
      name = leg_name, drop = FALSE,
      values = stats::setNames(c(18L, 16L), c(lbl_orig, lbl_blup))
    ) +
    ggplot2::labs(
      title    = .poolpl("forest_title", lang),
      subtitle = glue::glue(
        "{meta$outcome_col} \u2014 {meta$climate_col} | {meta$n_cities} {.poolpl('cities', lang)}"
      ),
      caption  = caption_txt,
      x        = .poolpl("y_rr", lang),
      y        = .poolpl("y_city", lang)
    ) +
    .poolplot_theme(base_size) +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank()) +
    .plot_legend_theme(base_size)
}

#' @keywords internal
#' @noRd
.poolplot_spaghetti <- function(x, lang, base_size) {
  meta   <- x$meta
  pooled <- x$exposure_curve
  unit   <- .cpa_unit_label(meta$climate_col)

  city_curves <- purrr::imap(x$blup_preds, function(pred, nm) {
    if (is.null(pred)) return(NULL)
    tibble::tibble(
      city     = nm,
      exposure = as.numeric(pred$predvar),
      rr       = as.numeric(pred$allRRfit)
    )
  }) |> purrr::compact() |> purrr::list_rbind()

  lbl_city <- .poolpl("leg_city_blup", lang)
  lbl_pool <- .poolpl("leg_pooled", lang)
  city_curves$series <- factor(lbl_city, levels = c(lbl_city, lbl_pool))
  pooled$series      <- factor(lbl_pool, levels = c(lbl_city, lbl_pool))

  ggplot2::ggplot() +
    ggplot2::geom_line(
      data = city_curves,
      ggplot2::aes(x = exposure, y = rr, group = city, color = series,
                   linewidth = series),
      alpha = 0.8
    ) +
    ggplot2::geom_ribbon(
      data = pooled,
      ggplot2::aes(x = exposure, ymin = lo, ymax = hi),
      fill = "#4472C4", alpha = 0.15
    ) +
    ggplot2::geom_line(
      data = pooled,
      ggplot2::aes(x = exposure, y = rr, color = series, linewidth = series)
    ) +
    ggplot2::scale_color_manual(
      name = .poolpl("leg_title", lang), drop = FALSE,
      values = stats::setNames(c("gray65", "#4472C4"), c(lbl_city, lbl_pool))
    ) +
    ggplot2::scale_linewidth_manual(
      name = .poolpl("leg_title", lang), drop = FALSE,
      values = stats::setNames(c(0.5, 1.3), c(lbl_city, lbl_pool))
    ) +
    ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = "gray30") +
    ggplot2::geom_vline(xintercept = meta$ref_value,
                        linetype = "dotted", color = "gray50") +
    ggplot2::labs(
      title    = .poolpl("spaghetti_title", lang),
      subtitle = glue::glue(
        "{meta$outcome_col} \u2014 {meta$climate_col} | {meta$n_cities} {.poolpl('cities', lang)}"
      ),
      x       = paste0(.poolpl("x_exposure", lang), unit),
      y       = .poolpl("y_rr", lang),
      caption = .poolplot_caption(lang)
    ) +
    .poolplot_theme(base_size) +
    .plot_legend_theme(base_size)
}
