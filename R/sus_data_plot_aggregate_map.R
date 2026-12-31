# =============================================================================
# sus_data_plot_aggregate_map.R
# Choropleth / bubble map of aggregated health counts -- climasus4r package
#
# Exported:
#   sus_data_plot_aggregate_map()   -- main dispatcher
#
# Internal helpers (@noRd):
#   .map_detect_outcome_col()       -- auto-detect outcome column
#   .map_detect_muni_col()          -- auto-detect municipality code column
#   .map_palette_colors()           -- resolve palette string to colour vector
#   .map_msgs                       -- i18n message list
# =============================================================================

# \u2500\u2500 NSE variable declarations \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
utils::globalVariables(c(
  "municipio", "lon", "lat", "name", "uf_code", "is_capital", "pop_25",
  "total_cases", "fill_var", "fill_class", "rate", "n_periods",
  "abbrev_state", "lon_lbl", "lat_lbl",
  ".data"
))

# =============================================================================
#  MAIN EXPORTED FUNCTION
# =============================================================================

#' Plot Municipal Map of Aggregated Health Data
#'
#' @description
#' Renders a bubble or choropleth map showing the spatial distribution of
#' health events (counts or incidence rates) at the Brazilian municipal level.
#' Designed for data produced by [sus_data_aggregate()].
#'
#' **Bubble map** (`map_type = "bubble"`) places proportionally sized,
#' colour-encoded circles at each municipality centroid.  State boundaries are
#' drawn as a background polygon layer.
#'
#' **Choropleth map** (`map_type = "choropleth"`) fills municipality polygons
#' downloaded via [geobr::read_municipality()].  Requires `geobr` and `sf`.
#' If these packages are unavailable the function falls back to a bubble map
#' with a warning.
#'
#' @param df A `climasus_df` at `stage = "aggregate"` or later (output of
#'   [sus_data_aggregate()]).
#' @param value_col Character.  Name of the health-count column to map.
#'   If `NULL` (default) the column is auto-detected using the same priority
#'   order as [sus_climate_plot_aggregate()]:
#'   `n_obitos`, `n_internacoes`, `n_nascimentos`, `n_casos`,
#'   `n_procedimentos`, `n_estabelecimentos` and their English / Spanish
#'   equivalents.
#' @param map_type Character scalar, one of `"bubble"` (default),
#'   `"choropleth"` or `"quantile_choropleth"` (partial matching allowed).
#' @param rate_per_100k Logical.  If `TRUE`, divides `total_cases` by `pop_25`
#'   (from `municipio_meta`) and multiplies by 1e5 to compute incidence per
#'   100,000 inhabitants.  Default `FALSE`.
#' @param population `NULL` (default) or a data frame with the denominator of
#'   the rate, one row per municipality: columns `code_muni` (6- or 7-digit
#'   IBGE code) and `pop`. Only used when `rate_per_100k = TRUE`. Takes
#'   precedence over `age_range`.
#' @param age_range `NULL` (default) or `c(min, max)` in years (ends inclusive,
#'   as in [sus_data_filter_demographics()]), e.g. `c(65, Inf)`, `c(0, 4)`.
#'   When given (and `population` is `NULL`), the denominator is the population
#'   of that age group in each municipality, from the 2010 and 2022 IBGE
#'   Censuses (SIDRA API, cached) interpolated to the years present in `df`.
#'   Use the same range used to filter the cases: with the default total
#'   population (`pop_25`), municipalities with older populations appear to have
#'   higher risk. Bounds must follow five-year groups (`min` multiple of 5;
#'   `max` a multiple of 5 minus 1, or `Inf`). Needs internet on first use.
#' @param n_years `NULL` (default) or a positive number. Number of years covered
#'   by `df`. When given, the rate is divided by it (cases per year), so the
#'   result is an **annual** rate; `NULL` gives the cumulative rate over the
#'   whole period of `df`. The legend says "Annual rate" only when `n_years` is
#'   supplied.
#' @param period `NULL` (default, all rows), a start date, or `c(start, end)`;
#'   `Date` or strings coercible by `as.Date()` (e.g. `"2022-01-01"`,
#'   `c("2022-01-01", "2022-06-30")`), bounds inclusive. A single value means
#'   **from that date until today**, not a single day. Rows of `df` whose
#'   `date` column falls outside are removed before summing; skipped with a
#'   warning if `df` has no `date` column.
#' @param city Character vector of municipality names or 6-/7-digit IBGE codes.
#'   When supplied, the map is restricted to those municipalities. Names are
#'   resolved through `municipio_meta` with accent tolerance.
#' @param top_n Integer.  If supplied, only the top N municipalities by
#'   `total_cases` are labelled on the map.  `NULL` disables top-N labels.
#' @param state_borders Logical.  Overlay state boundary polygons
#'   (downloaded via `geobr`).  Default `TRUE`.
#' @param show_labels Logical.  Annotate capital cities with text labels
#'   (bubble map only).  Default `TRUE`.
#' @param palette Character.  Colour palette for the fill / bubble fill scale.
#'   Any [RColorBrewer::brewer.pal()] sequential/diverging palette name
#'   (e.g. `"YlOrRd"`, `"Blues"`, `"RdYlBu"`) or one of the `ggsci` aliases
#'   `"lancet"` / `"nejm"`.  Default `"YlOrRd"`.
#' @param log_scale Logical.  Apply `log1p` transformation to the colour
#'   scale.  Default `TRUE`.
#' @param title Character.  Map title.  `NULL` uses a built-in multilingual
#'   default.
#' @param subtitle Character.  Map subtitle.  `NULL` auto-generates one from
#'   the number of municipalities, metric and period.
#' @param caption Character.  Figure caption.  `NULL` uses the DATASUS source
#'   string for the selected language.
#' @param theme_style Character.  Reserved for future theme variants.
#'   Currently only `"publication"` (default) is implemented.
#' @param base_size Numeric.  Base font size for `theme_void()`.  Default `11`.
#' @param interactive Logical.  If `TRUE`, returns a `leaflet` widget (pan,
#'   zoom, click-for-popup) built from the same municipality data instead of
#'   the static ggplot2 map.  Requires `leaflet` and, at view time, an
#'   internet connection to load the basemap tiles.  Default `FALSE`.
#' @param return_sf Logical.  If `TRUE`, return the underlying `sf` object
#'   used to build the map (municipality points for `map_type = "bubble"`,
#'   polygons for `"choropleth"` / `"quantile_choropleth"`) instead of the
#'   `ggplot2` object. Pipe the result into [sus_data_export()] to write it
#'   as a shapefile, GeoPackage, GeoJSON or GeoParquet file. Default `FALSE`.
#' @param use_cache Logical.  Cache municipality metadata to disk.
#'   Default `TRUE`.
#' @param cache_dir Character.  Directory for the disk cache.
#'   Default `"~/.climasus4r_cache/spatial"`.
#' @param lang Character.  Language for messages and axis labels:
#'   `"pt"` (default), `"en"`, `"es"`.
#' @param verbose Logical.  Print progress messages.  Default `TRUE`.
#'
#' @return A `ggplot2` object (class `"gg"` / `"ggplot"`), a `leaflet`
#'   widget when `interactive = TRUE`, or an `sf` object when
#'   `return_sf = TRUE`.  The function does **not** modify `df` or advance
#'   the pipeline `stage`.  When a plain `ggplot2` object is returned, it
#'   also carries the underlying `sf` data as a `"climasus_sf"` attribute
#'   (`attr(p, "climasus_sf")`) for callers that want to export it without
#'   a second `return_sf = TRUE` call.
#'
#' @seealso [sus_data_aggregate()], [sus_climate_plot_aggregate()]
#'
#' @examples
#' \dontrun{
#' library(climasus4r)
#'
#' # Monthly deaths by municipality
#' df_agg <- sus_data_import(uf = "RN", year = 2022, system = "SIM-DO") |>
#'   sus_data_standardize() |>
#'   sus_data_aggregate(time_unit = "month",
#'                      group_by  = "codigo_municipio_residencia")
#'
#' # Default bubble map (Portuguese labels)
#' sus_data_plot_aggregate_map(df_agg, lang = "pt")
#'
#' # Choropleth with incidence rate per 100k, English labels
#' sus_data_plot_aggregate_map(
#'   df_agg,
#'   map_type      = "choropleth",
#'   rate_per_100k = TRUE,
#'   palette       = "Blues",
#'   lang          = "en"
#' )
#'
#' # Interactive leaflet bubble map
#' sus_data_plot_aggregate_map(df_agg, interactive = TRUE, lang = "pt")
#'
#' # Get the map data as sf and export it as GeoPackage
#' sus_data_plot_aggregate_map(df_agg, map_type = "choropleth",
#'                              return_sf = TRUE) |>
#'   sus_data_export(file_path = "map_data.gpkg", format = "gpkg")
#' }
#'
#' @importFrom dplyr summarise left_join n_distinct group_by across all_of
#'   mutate filter arrange desc slice_max ungroup
#' @importFrom stats quantile
#' @export
sus_data_plot_aggregate_map <- function(
    df,
    value_col      = NULL,
    map_type       = c("bubble", "choropleth", "quantile_choropleth"),
    rate_per_100k  = FALSE,
    period         = NULL,
    city           = NULL,
    top_n          = NULL,
    state_borders  = TRUE,
    show_labels    = TRUE,
    palette        = "YlOrRd",
    log_scale      = TRUE,
    title          = NULL,
    subtitle       = NULL,
    caption        = NULL,
    theme_style    = "publication",
    base_size      = 11,
    interactive    = FALSE,
    return_sf      = FALSE,
    use_cache      = TRUE,
    cache_dir      = "~/.climasus4r_cache/spatial",
    lang           = "pt",
    verbose        = TRUE,
    population     = NULL,
    age_range      = NULL,
    n_years        = NULL
) {

  # ---------------------------------------------------------------------------
  # 0.  Package checks
  # ---------------------------------------------------------------------------
  rlang::check_installed("ggplot2",
    reason = "required to build the map plot.")

  # ---------------------------------------------------------------------------
  # 1.  Validate lang
  # ---------------------------------------------------------------------------
  lang <- match.arg(lang, c("pt", "en", "es"))

  # ---------------------------------------------------------------------------
  # 2.  i18n message bundle
  # ---------------------------------------------------------------------------
  .msgs <- list(
    pt = list(
      title_bubble      = "Distribui\u00e7\u00e3o espacial de eventos de sa\u00fade notificados",
      title_choropleth  = "Incid\u00eancia municipal de eventos de sa\u00fade notificados",
      loading_meta      = "Carregando metadados municipais...",
      computing_rate    = "Calculando taxa por 100.000 habitantes...",
      n_muni            = "{n} munic\u00edpios mapeados",
      geobr_missing     = "geobr n\u00e3o dispon\u00edvel: fronteiras estaduais omitidas.",
      fallback_bubble   = "Coropl\u00e9tico requer geobr+sf. Usando mapa de bolhas.",
      done              = "{n} munic\u00edpios, tipo '{type}'.",
      stage_warn        = "stage '{stage}' n\u00e3o \u00e9 'aggregate' ou posterior. O mapa pode estar incompleto.",
      no_outcome        = "Nenhuma coluna de desfecho detectada em {.arg df}. Informe {.arg value_col}.",
      no_muni_col       = "Nenhuma coluna de c\u00f3digo municipal detectada em {.arg df}.",
      no_join           = "Nenhum munic\u00edpio foi pareado com municipio_meta. Verifique os c\u00f3digos.",
      col_used          = "Coluna de desfecho usada: {col}",
      muni_col_used     = "Coluna municipal usada: {col}",
      period_filter     = "Filtrando per\u00edodo: {s} \u2013 {e}",
      city_filter       = "Filtrando municipio(s): {city}",
      no_city_match     = "Nenhum municipio informado em {.arg city} foi encontrado nos dados.",
      title_quantile    = "Incid\u00eancia municipal classificada por quintis",
      fill_label        = "Eventos notificados (n)",
      rate_label        = "Taxa por 100.000 habitantes",
      fill_label_log    = "Eventos notificados (n, escala log)",
      rate_label_log    = "Taxa por 100.000 hab. (escala log)",
      rate_label_annual     = "Taxa anual por 100.000 habitantes",
      rate_label_annual_log = "Taxa anual por 100.000 hab. (escala log)",
      size_label        = "Total de eventos (n)",
      caption           = "Fonte: DATASUS / Minist\u00e9rio da Sa\u00fade",
      municipalities    = "munic\u00edpios",
      to                = " a ",
      sep               = " | "
    ),
    en = list(
      title_bubble      = "Spatial distribution of reported health events",
      title_choropleth  = "Municipal incidence of reported health events",
      title_quantile    = "Classified municipal incidence (quintiles)",
      loading_meta      = "Loading municipality metadata...",
      computing_rate    = "Computing rate per 100,000 pop.",
      n_muni            = "{n} municipalities mapped",
      geobr_missing     = "geobr unavailable: state borders omitted.",
      fallback_bubble   = "Choropleth requires geobr+sf. Using bubble map.",
      done              = "{n} municipalities, type '{type}'.",
      stage_warn        = "stage '{stage}' is not 'aggregate' or later. Map may be incomplete.",
      no_outcome        = "No health-outcome column detected in {.arg df}. Supply {.arg value_col}.",
      no_muni_col       = "No municipality-code column detected in {.arg df}.",
      no_join           = "No municipality matched municipio_meta. Check your codes.",
      col_used          = "Outcome column used: {col}",
      muni_col_used     = "Municipality column used: {col}",
      period_filter     = "Filtering period: {s} \u2013 {e}",
      city_filter       = "Filtering municipality/cities: {city}",
      no_city_match     = "No municipality supplied in {.arg city} was found in the data.",
      fill_label        = "Reported events (n)",
      rate_label        = "Rate per 100,000 population",
      title_quantile    = "Classified municipal incidence (quintiles)",
      fill_label_log    = "Reported events (n, log scale)",
      rate_label_log    = "Rate per 100,000 pop. (log scale)",
      rate_label_annual     = "Annual rate per 100,000 population",
      rate_label_annual_log = "Annual rate per 100,000 pop. (log scale)",
      size_label        = "Total events (n)",
      caption           = "Source: DATASUS / Brazilian Ministry of Health",
      municipalities    = "municipalities",
      to                = " to ",
      sep               = " | "
    ),
    es = list(
      title_bubble      = "Distribuci\u00f3n espacial de eventos de salud notificados",
      title_choropleth  = "Incidencia municipal de eventos de salud notificados",
      loading_meta      = "Cargando metadatos municipales...",
      computing_rate    = "Calculando tasa por 100.000 hab.",
      n_muni            = "{n} municipios mapeados",
      geobr_missing     = "geobr no disponible: l\u00edmites estatales omitidos.",
      fallback_bubble   = "Coropl\u00e9tico requiere geobr+sf. Usando burbujas.",
      done              = "{n} municipios, tipo '{type}'.",
      stage_warn        = "stage '{stage}' no es 'aggregate' ni posterior. El mapa puede estar incompleto.",
      no_outcome        = "Ninguna columna de desenlace detectada en {.arg df}. Indique {.arg value_col}.",
      no_muni_col       = "Ninguna columna de c\u00f3digo municipal detectada en {.arg df}.",
      no_join           = "Ning\u00fan municipio se emparej\u00f3 con municipio_meta. Verifique los c\u00f3digos.",
      col_used          = "Columna de desenlace usada: {col}",
      muni_col_used     = "Columna municipal usada: {col}",
      period_filter     = "Filtrando per\u00edodo: {s} \u2013 {e}",
      city_filter       = "Filtrando municipio(s): {city}",
      no_city_match     = "Ningun municipio indicado en {.arg city} fue encontrado en los datos.",
      title_quantile    = "Incidencia municipal clasificada (quintiles)",
      fill_label        = "Eventos notificados (n)",
      rate_label        = "Tasa por 100.000 habitantes",
      fill_label_log    = "Eventos notificados (n, escala log)",
      rate_label_log    = "Tasa por 100.000 hab. (escala log)",
      rate_label_annual     = "Tasa anual por 100.000 habitantes",
      rate_label_annual_log = "Tasa anual por 100.000 hab. (escala log)",
      size_label        = "Total de eventos (n)",
      caption           = "Fuente: DATASUS / Ministerio de Salud de Brasil",
      municipalities    = "municipios",
      to                = " a ",
      sep               = " | "
    )
  )
  msg <- .msgs[[lang]]

  map_type <- match.arg(map_type)

  # ---------------------------------------------------------------------------
  # 3.  Materialise Arrow lazy table if needed
  # ---------------------------------------------------------------------------
  if (inherits(df, "ArrowObject") ||
      isTRUE(attr(df, "is_arrow_lazy")) ||
      inherits(df, "arrow_dplyr_query")) {
    df <- as.data.frame(df)
  }

  # ---------------------------------------------------------------------------
  # 4.  Class & stage validation
  # ---------------------------------------------------------------------------
  if (!inherits(df, "climasus_df")) {
    cli::cli_warn(c(
      "!" = "{.arg df} is not a {.cls climasus_df} object.",
      "i" = "Results may be unreliable. Run through the climasus4r pipeline first."
    ))
  }

  meta  <- tryCatch(sus_meta(df), error = function(e) NULL)
  stage <- if (!is.null(meta)) meta$stage else "unknown"
  type  <- if (!is.null(meta)) meta$type  else "unknown"

  # Stage order: aggregate is position 7 (1-indexed)
  .valid_stages <- c("aggregate", "spatial", "climate", "census")
  if (!is.na(stage) && !stage %in% .valid_stages) {
    s <- stage
    cli::cli_warn(glue::glue(msg$stage_warn, stage = s))
  }

  # ---------------------------------------------------------------------------
  # 5.  Auto-detect outcome column
  # ---------------------------------------------------------------------------
  if (is.null(value_col)) {
    value_col <- .map_detect_outcome_col(df)
    if (is.null(value_col)) {
      cli::cli_abort(msg$no_outcome)
    }
    if (verbose) {
      col <- value_col
      col <- value_col; cli::cli_alert_success(msg$col_used)
    }
  } else {
    if (!value_col %in% names(df)) {
      cli::cli_abort("Column {.val {value_col}} not found in {.arg df}.")
    }
  }

  # ---------------------------------------------------------------------------
  # 6.  Auto-detect municipality code column
  # ---------------------------------------------------------------------------
  muni_col <- .map_detect_muni_col(df)
  if (is.null(muni_col)) {
    cli::cli_abort(msg$no_muni_col)
  }
  if (verbose) {
    col <- muni_col
    col <- muni_col; cli::cli_alert_success(msg$muni_col_used)
  }

  # ---------------------------------------------------------------------------
  # 7.  Optional period filter
  # ---------------------------------------------------------------------------
  if (!is.null(period)) {
    if (!"date" %in% names(df)) {
      cli::cli_warn("Column 'date' not found; period filter skipped.")
    } else {
      period <- as.Date(period)
      p_start <- period[1]
      p_end   <- if (length(period) >= 2) period[2] else Sys.Date()
      if (verbose) {
        s <- format(p_start); e <- format(p_end)
        cli::cli_alert_info(glue::glue(msg$period_filter, s = s, e = e))
      }
      df <- df[!is.na(df$date) &
                 df$date >= p_start &
                 df$date <= p_end, ]
    }
  }

  # ---------------------------------------------------------------------------
  # 8.  Aggregate df by municipality code
  # ---------------------------------------------------------------------------
  df[[muni_col]] <- as.character(df[[muni_col]])

  # Trim to 6 digits if 7-digit codes are present
  df$._muni6 <- substr(df[[muni_col]], 1L, 6L)

  if ("date" %in% names(df)) {
    muni_agg <- df |>
      dplyr::group_by(.data$._muni6) |>
      dplyr::summarise(
        total_cases = sum(.data[[value_col]], na.rm = TRUE),
        n_periods   = dplyr::n_distinct(.data$date),
        .groups     = "drop"
      )
  } else {
    muni_agg <- df |>
      dplyr::group_by(.data$._muni6) |>
      dplyr::summarise(
        total_cases = sum(.data[[value_col]], na.rm = TRUE),
        n_periods   = dplyr::n(),
        .groups     = "drop"
      )
  }

  # ---------------------------------------------------------------------------
  # 9.  Load municipality metadata
  # ---------------------------------------------------------------------------
  if (verbose) cli::cli_alert_info(msg$loading_meta)

  muni_meta <- tryCatch(
    get_spatial_municipio_cache(cache_dir, use_cache, lang, verbose),
    error = function(e) {
      cli::cli_warn(c(
        "!" = "Could not load municipio_meta: {e$message}",
        "i" = "Map will have no spatial reference."
      ))
      NULL
    }
  )

  if (is.null(muni_meta) || nrow(muni_meta) == 0L) {
    cli::cli_abort("municipio_meta could not be loaded. Cannot build map.")
  }

  # Ensure 6-digit join key in meta
  muni_meta$._code6 <- substr(as.character(muni_meta$municipio), 1L, 6L)

  # ---------------------------------------------------------------------------
  # 10.  Join
  # ---------------------------------------------------------------------------
  muni_data <- dplyr::left_join(
    muni_agg,
    muni_meta,
    by = c("._muni6" = "._code6")
  )

  if (!is.null(city) && length(city) > 0L) {
    resolved <- resolve_city_input_internal(city, muni_meta, lang, verbose)
    city_codes6 <- unique(substr(resolved$codes, 1L, 6L))
    city_label <- paste(city, collapse = ", ")
    if (verbose) cli::cli_alert_info(glue::glue(msg$city_filter, city = city_label))
    muni_data <- muni_data[muni_data$._muni6 %in% city_codes6, , drop = FALSE]
    if (nrow(muni_data) == 0L) {
      cli::cli_abort(msg$no_city_match)
    }
  }

  n_matched <- sum(!is.na(muni_data$lon))
  if (n_matched == 0L) {
    cli::cli_abort(msg$no_join)
  }

  if (verbose) {
    n <- n_matched
    cli::cli_alert_success(glue::glue(msg$n_muni, n = n))
  }

  # ---------------------------------------------------------------------------
  # 11.  Incidence rate (optional)
  # ---------------------------------------------------------------------------
  annual_rate <- FALSE
  if (rate_per_100k) {
    if (verbose) cli::cli_alert_info(msg$computing_rate)
    denom <- NULL

    if (is.null(population) && !is.null(age_range)) {
      if (!"date" %in% names(df)) {
        cli::cli_abort(
          "{.arg age_range} needs a {.field date} column in {.arg df} to know the study years; supply {.arg population} instead."
        )
      }
      pop_years <- sort(unique(as.integer(format(df$date[!is.na(df$date)], "%Y"))))
      pop_ufs   <- intersect(unique(substr(df$._muni6, 1L, 2L)),
                             as.character(.pop_uf_codes))   # skip invalid codes
      population <- .sus_population_age(
        uf        = pop_ufs,
        age_range = age_range,
        years     = pop_years,
        lang      = lang,
        verbose   = verbose
      )
    }

    if (!is.null(population)) {
      if (!is.data.frame(population) ||
          !all(c("code_muni", "pop") %in% names(population))) {
        cli::cli_abort(
          "{.arg population} must be a data frame with columns {.field code_muni} and {.field pop}."
        )
      }
      pop6  <- substr(as.character(population$code_muni), 1L, 6L)
      denom <- population$pop[match(muni_data$._muni6, pop6)]
    } else if ("pop_25" %in% names(muni_data)) {
      denom <- muni_data$pop_25
    } else {
      cli::cli_warn(c(
        "!" = "Column {.val pop_25} not found in municipio_meta.",
        "i" = "Falling back to raw counts."
      ))
      rate_per_100k <- FALSE
    }

    if (rate_per_100k) {
      yrs <- 1
      if (!is.null(n_years)) {
        if (!is.numeric(n_years) || length(n_years) != 1L || n_years <= 0) {
          cli::cli_abort("{.arg n_years} must be a single positive number.")
        }
        yrs <- n_years
        annual_rate <- TRUE
      }
      muni_data$rate <- ifelse(
        !is.na(denom) & denom > 0,
        (muni_data$total_cases / yrs / denom) * 1e5,
        NA_real_
      )
    }
  }

  muni_data$fill_var <- if (rate_per_100k) muni_data$rate else muni_data$total_cases

  # Remove rows with missing coordinates
  muni_plot <- muni_data[!is.na(muni_data$lon) & !is.na(muni_data$lat), ]

  # ---------------------------------------------------------------------------
  # 12.  Colour palette
  # ---------------------------------------------------------------------------
  color_vec <- .map_palette_colors(palette, n = 9L)

  # ---------------------------------------------------------------------------
  # 13.  Axis / legend labels
  # ---------------------------------------------------------------------------
  fill_lbl_base <- if (rate_per_100k && annual_rate) msg$rate_label_annual
                   else if (rate_per_100k) msg$rate_label
                   else msg$fill_label
  fill_lbl_log  <- if (rate_per_100k && annual_rate) msg$rate_label_annual_log
                   else if (rate_per_100k) msg$rate_label_log
                   else msg$fill_label_log
  fill_lbl <- if (log_scale) fill_lbl_log else fill_lbl_base
  size_lbl <- msg$size_label

  default_cap <- paste0(msg$caption, " | climasus4r")
  cap_lbl     <- caption %||% default_cap

  # Title
  default_title <- switch(map_type,
    bubble               = msg$title_bubble,
    choropleth           = msg$title_choropleth,
    quantile_choropleth  = msg$title_quantile,
    msg$title_choropleth
  )
  map_title <- if (!is.null(title)) title else default_title

  # Subtitle (auto-generated from n municipalities, metric and period)
  n_muni_sub <- nrow(muni_plot)
  per_sub    <- ""
  if (!is.null(period)) {
    p1      <- format(as.Date(period[1]))
    p2      <- if (length(period) >= 2) format(as.Date(period[2])) else NULL
    per_sub <- if (!is.null(p2)) {
      paste0(msg$sep, p1, msg$to, p2)
    } else {
      paste0(msg$sep, p1)
    }
  }
  auto_subtitle <- paste0(n_muni_sub, " ", msg$municipalities, msg$sep, if (map_type == "quantile_choropleth") fill_lbl_base else fill_lbl, per_sub)
  map_subtitle  <- subtitle %||% auto_subtitle

  # Scale transformation
  sc_trans <- if (log_scale) "log1p" else "identity"

  # Colorbar breaks: on a log1p scale ggplot2 auto-breaks cluster and overlap;
  # compute 5 evenly-spaced positions in transformed space instead.
  .fv_rng <- range(muni_data$fill_var, na.rm = TRUE)
  fill_breaks <- if (log_scale && .fv_rng[2L] > 0) {
    raw <- expm1(seq(log1p(max(.fv_rng[1L], 0)),
                     log1p(.fv_rng[2L]),
                     length.out = 5L))
    signif(raw, 2L)
  } else {
    ggplot2::waiver()
  }

  # ---------------------------------------------------------------------------
  # 14.  State borders (geobr)
  # ---------------------------------------------------------------------------
  state_sf <- NULL
  if (state_borders || map_type %in% c("choropleth", "quantile_choropleth")) {
    has_geobr <- requireNamespace("geobr",  quietly = TRUE)
    has_sf    <- requireNamespace("sf",     quietly = TRUE)
    if (!has_geobr || !has_sf) {
      cli::cli_warn(msg$geobr_missing)
      state_borders <- FALSE
      if (map_type %in% c("choropleth", "quantile_choropleth")) {
        cli::cli_warn(msg$fallback_bubble)
        map_type <- "bubble"
      }
    } else {
      state_sf <- tryCatch(
        {
          s <- get_spatial_data_with_cache(
            level     = "state",
            year      = 2020,
            cache_dir = cache_dir,
            use_cache = use_cache,
            lang      = lang,
            verbose   = verbose
          )
          sf::st_transform(s, crs = 4326)
        },
        error = function(e) {
          cli::cli_warn(c(
            "!" = "geobr::read_state() failed: {e$message}",
            "i" = "State borders will be omitted."
          ))
          NULL
        }
      )
      if (is.null(state_sf)) state_borders <- FALSE
    }
  }

  # ---------------------------------------------------------------------------
  # 15.  Continuous fill scale (base \u2014 guide added per branch)
  # ---------------------------------------------------------------------------
  fill_scale_base <- ggplot2::scale_fill_gradientn(
    colors   = color_vec,
    trans    = sc_trans,
    name     = fill_lbl,
    breaks   = fill_breaks,
    labels   = .plot_num(lang),
    na.value = "#EBEBEB",
    guide    = "none"
  )

  # Dynamic zoom limits (computed inside each branch)
  .zoom_xlim <- NULL
  .zoom_ylim <- NULL

  # ---------------------------------------------------------------------------
  # 16.  Map-type branch
  # ---------------------------------------------------------------------------

  # best-effort sf snapshot of the plotted data, attached to the returned ggplot (attribute
  # "climasus_sf") so a caller can export it as a shapefile/GeoPackage without return_sf = TRUE
  .spatial_out <- NULL

  if (map_type == "bubble") {
    # \u2500\u2500 16a. Bubble map \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500

    # Capital city labels
    capitals <- NULL
    if (show_labels && "is_capital" %in% names(muni_plot)) {
      is_cap   <- muni_plot$is_capital %in% c(TRUE, 1L, "TRUE", "1")
      caps_raw <- muni_plot[is_cap, ]
      if (nrow(caps_raw) > 0L && "uf_code" %in% names(caps_raw)) {
        # One label per state: city with most cases
        caps_raw$._uf <- as.character(caps_raw$uf_code)
        caps_by_uf <- split(caps_raw, caps_raw$._uf)
        capitals <- do.call(rbind, lapply(caps_by_uf, function(sub) {
          sub[which.max(sub$total_cases), , drop = FALSE]
        }))
      } else if (nrow(caps_raw) > 0L) {
        capitals <- caps_raw
      }
    }

    # Top-N municipality labels (overrides capital labels if both non-NULL)
    top_labels <- NULL
    if (!is.null(top_n) && is.numeric(top_n) && top_n > 0L) {
      top_labels <- muni_plot[
        order(muni_plot$total_cases, decreasing = TRUE)[
          seq_len(min(top_n, nrow(muni_plot)))
        ], , drop = FALSE
      ]
    }

    # Arrange by descending total_cases so large bubbles are drawn first (back)
    muni_plot <- muni_plot[order(muni_plot$total_cases, decreasing = TRUE), ]

    .spatial_out <- tryCatch(
      sf::st_as_sf(muni_plot, coords = c("lon", "lat"), crs = 4326, remove = FALSE),
      error = function(e) NULL
    )

    if (return_sf) {
      rlang::check_installed("sf", reason = "required when return_sf = TRUE.")
      return(.spatial_out %||% sf::st_as_sf(muni_plot, coords = c("lon", "lat"), crs = 4326,
                           remove = FALSE))
    }

    p <- ggplot2::ggplot()

    # State outlines
    if (!is.null(state_sf)) {
      p <- p + ggplot2::geom_sf(
        data      = state_sf,
        fill      = "#F8F8F8",
        color     = "#AAAAAA",
        linewidth = 0.30,
        inherit.aes = FALSE
      )
    }

    # Bubble layer
    p <- p + ggplot2::geom_point(
      data  = muni_plot,
      ggplot2::aes(
        x    = .data$lon,
        y    = .data$lat,
        size = .data$total_cases,
        fill = .data$fill_var
      ),
      shape  = 21,
      color  = "white",
      stroke = 0.3,
      alpha  = 0.80
    )

    # Size scale: representative breaks spanning the data range
    .sz_max    <- max(muni_plot$total_cases, na.rm = TRUE)
    .sz_min    <- max(1L, min(muni_plot$total_cases[muni_plot$total_cases > 0L],
                              na.rm = TRUE))
    .sz_breaks <- unique(round(exp(seq(log(.sz_min + 1), log(.sz_max + 1),
                                      length.out = 4L)) - 1))

    p <- p + ggplot2::scale_size_continuous(
      range  = c(1, 8),
      trans  = "log1p",
      name   = size_lbl,
      breaks = .sz_breaks,
      labels = .plot_num(lang, accuracy = 1)
    )

    # Fill scale (continuous gradient, colorbar below the map)
    p <- p + fill_scale_base

    # Explicit legend layout: size legend (circles) above colorbar
    p <- p + ggplot2::guides(
      size = ggplot2::guide_legend(
        nrow           = 1L,
        override.aes   = list(
          shape  = 21,
          fill   = "grey72",
          color  = "grey40",
          stroke = 0.35,
          alpha  = 0.80
        ),
        order = 1L
      ),
      fill = .plot_colorbar(width = 14, height = 1)
    )

    # Dynamic zoom from data bounding box
    .lon_rng   <- diff(range(muni_plot$lon, na.rm = TRUE))
    .lat_rng   <- diff(range(muni_plot$lat, na.rm = TRUE))
    .pad_x     <- max(.lon_rng * 0.12, 1.5)
    .pad_y     <- max(.lat_rng * 0.12, 1.2)
    .zoom_xlim <- range(muni_plot$lon, na.rm = TRUE) + c(-.pad_x, .pad_x)
    .zoom_ylim <- range(muni_plot$lat, na.rm = TRUE) + c(-.pad_y, .pad_y)

    # Capital / top-N text labels
    label_data <- if (!is.null(top_labels)) top_labels else capitals
    if (!is.null(label_data) && nrow(label_data) > 0L &&
        "name" %in% names(label_data)) {
      if (requireNamespace("ggrepel", quietly = TRUE)) {
        p <- p + ggrepel::geom_label_repel(
          data          = label_data,
          ggplot2::aes(x = .data$lon, y = .data$lat,
                       label = .data$name),
          size          = 2.2,
          fontface      = "bold",
          color         = "#1A252F",
          fill          = scales::alpha("white", 0.85),
          label.padding = ggplot2::unit(0.12, "lines"),
          label.size    = 0.15,
          box.padding   = 0.40,
          segment.color = "#555555",
          segment.size  = 0.25,
          max.overlaps  = 15,
          na.rm         = TRUE,
          inherit.aes   = FALSE
        )
      } else {
        p <- p + ggplot2::geom_text(
          data        = label_data,
          ggplot2::aes(x = .data$lon, y = .data$lat,
                       label = .data$name),
          size        = 2.2,
          color       = "#3A3A3A",
          fontface    = "bold",
          alpha       = 0.8,
          inherit.aes = FALSE
        )
      }
    }

  } else {
    # \u2500\u2500 16b/16c. Choropleth / Quantile-choropleth \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
    # geobr and sf are available (checked in step 14)

    muni_poly <- tryCatch(
      {
        mp <- get_spatial_munic_cache(
          level     = "munic",
          cache_dir = cache_dir,
          use_cache = use_cache,
          lang      = lang,
          verbose   = verbose
        )
        sf::st_transform(mp, crs = 4326)
      },
      error = function(e) {
        cli::cli_warn(c(
          "!" = "geobr::read_municipality() failed: {e$message}",
          "i" = msg$fallback_bubble
        ))
        NULL
      }
    )

    if (is.null(muni_poly)) {
      # Fallback to bubble
      return(
        sus_data_plot_aggregate_map(
          df            = df,
          value_col     = value_col,
          map_type      = "bubble",
          rate_per_100k = rate_per_100k,
          period        = NULL,
          city          = city,
          top_n         = top_n,
          state_borders = state_borders,
          show_labels   = show_labels,
          palette       = palette,
          log_scale     = log_scale,
          title         = title,
          base_size     = base_size,
          interactive   = interactive,
          return_sf     = return_sf,
          use_cache     = FALSE,
          cache_dir     = cache_dir,
          lang          = lang,
          verbose       = FALSE
        )
      )
    }

    # Standardise code column in geobr output
    code_col_poly <- if ("code_muni" %in% names(muni_poly)) "code_muni" else
      names(muni_poly)[grepl("code|muni|ibge", names(muni_poly),
                             ignore.case = TRUE)][1]

    muni_poly$._code6_poly <- substr(
      as.character(muni_poly[[code_col_poly]]), 1L, 6L
    )

    # Join health data to polygons
    poly_joined <- dplyr::left_join(
      muni_poly,
      muni_data[, c("._muni6", "total_cases", "fill_var"), drop = FALSE],
      by = c("._code6_poly" = "._muni6")
    )

    .spatial_out <- poly_joined

    if (return_sf) {
      return(poly_joined)
    }

    # Dynamic zoom to data extent (where fill_var is not NA)
    .data_poly <- poly_joined[!is.na(poly_joined$fill_var), ]
    if (nrow(.data_poly) > 0L) {
      .bb <- sf::st_bbox(.data_poly)
      .pad_x     <- max((.bb["xmax"] - .bb["xmin"]) * 0.06, 0.4)
      .pad_y     <- max((.bb["ymax"] - .bb["ymin"]) * 0.06, 0.4)
      .zoom_xlim <- c(unname(.bb["xmin"]) - .pad_x, unname(.bb["xmax"]) + .pad_x)
      .zoom_ylim <- c(unname(.bb["ymin"]) - .pad_y, unname(.bb["ymax"]) + .pad_y)
    }

    p <- ggplot2::ggplot()

    if (map_type == "choropleth") {
      # \u2500\u2500 Continuous choropleth \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
      p <- p + ggplot2::geom_sf(
        data        = poly_joined,
        ggplot2::aes(fill = .data$fill_var),
        color       = "#C8C8C8",
        linewidth   = 0.05,
        inherit.aes = FALSE
      )

      p <- p + fill_scale_base
      p <- p + ggplot2::guides(
        fill = .plot_colorbar(width = 14, height = 1)
      )

    } else {
      # \u2500\u2500 Quantile choropleth (5-class classified) \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
      .n_cls    <- 5L
      .q_probs  <- seq(0, 1, length.out = .n_cls + 1L)
      .q_breaks <- unique(quantile(muni_data$fill_var, probs = .q_probs,
                                   na.rm = TRUE))
      if (length(.q_breaks) < 2L) {
        .q_breaks <- c(0, max(muni_data$fill_var, na.rm = TRUE))
      }
      .q_labels <- paste0(
        .plot_num(lang)(round(utils::head(.q_breaks, -1L), 1)),
        " \u2013 ",
        .plot_num(lang)(round(utils::tail(.q_breaks, -1L), 1))
      )

      poly_joined$fill_class <- cut(
        poly_joined$fill_var,
        breaks         = .q_breaks,
        labels         = .q_labels,
        include.lowest = TRUE,
        ordered_result = TRUE
      )

      .n_lvl    <- length(levels(stats::na.omit(poly_joined$fill_class)))
      .cls_cols <- grDevices::colorRampPalette(color_vec)(max(.n_lvl, 2L))

      p <- p + ggplot2::geom_sf(
        data        = poly_joined,
        ggplot2::aes(fill = .data$fill_class),
        color       = "#C8C8C8",
        linewidth   = 0.05,
        inherit.aes = FALSE
      )

      p <- p + ggplot2::scale_fill_manual(
        values   = .cls_cols,
        name     = fill_lbl_base,  # classes are quantiles of the raw values (no log)
        na.value = "#EBEBEB",
        breaks   = levels(poly_joined$fill_class),
        drop     = FALSE,
        guide    = ggplot2::guide_legend(
          nrow           = 2L,
          byrow          = TRUE,
          reverse        = FALSE,
          order          = 1L
        )
      )
    }

    # State borders on top (both choropleth variants)
    if (!is.null(state_sf)) {
      p <- p + ggplot2::geom_sf(
        data        = state_sf,
        fill        = NA,
        color       = "#4A4A4A",
        linewidth   = 0.35,
        inherit.aes = FALSE
      )
    }
  }

  # ---------------------------------------------------------------------------
  # 17.  Common theme & labels
  # ---------------------------------------------------------------------------
  # Apply dynamic zoom if computed in branch, otherwise show full extent
  .coord <- if (!is.null(.zoom_xlim)) {
    ggplot2::coord_sf(xlim = .zoom_xlim, ylim = .zoom_ylim, expand = FALSE)
  } else {
    ggplot2::coord_sf(expand = FALSE)
  }

  p <- p +
    .coord +
    ggplot2::labs(
      title    = map_title,
      subtitle = map_subtitle,
      caption  = cap_lbl,
      fill     = if (map_type == "quantile_choropleth") fill_lbl_base else fill_lbl
    ) +
    ggplot2::theme_void(base_size = base_size) +
    ggplot2::theme(
      legend.box         = "horizontal",
      # theme_void() is transparent: black in some viewers and in dark mode
      plot.background    = ggplot2::element_rect(fill = "white", colour = NA),
      plot.margin        = ggplot2::margin(4, 4, 4, 4),
      plot.title         = ggplot2::element_text(face = "bold",
                                                  size = base_size + 1,
                                                  hjust = 0),
      plot.subtitle      = ggplot2::element_text(colour = "grey45",
                                                  size   = base_size * 0.88,
                                                  hjust  = 0,
                                                  margin = ggplot2::margin(b = 4)),
      plot.caption       = ggplot2::element_text(size   = base_size - 2,
                                                  color  = "#888888",
                                                  hjust  = 0)
    ) +
    .plot_legend_theme(base_size)

  # ---------------------------------------------------------------------------
  # 18.  Verbose summary
  # ---------------------------------------------------------------------------
  if (verbose) {
    n    <- n_matched
    tp   <- map_type
    cli::cli_alert_success(glue::glue(msg$done, n = n, type = tp))
  }

  # ---------------------------------------------------------------------------
  # 19.  Interactive wrapper
  # ---------------------------------------------------------------------------
  # plotly::ggplotly() cannot convert coord_sf/geom_sf maps (or the point map's
  # size + colour double legend) -- it always errors on this function's output.
  # Build a leaflet widget straight from the sf data instead when available.
  if (interactive) {
    if (!is.null(.spatial_out) && requireNamespace("leaflet", quietly = TRUE)) {
      return(.map_leaflet_widget(.spatial_out, palette, log_scale, fill_lbl))
    }
    rlang::check_installed("leaflet",
      reason = "required when interactive = TRUE.")
  }

  if (!is.null(.spatial_out)) attr(p, "climasus_sf") <- .spatial_out

  p
}


# =============================================================================
#  INTERNAL HELPERS
# =============================================================================

#' Auto-detect health-outcome column
#' @keywords internal
#' @noRd
.map_detect_outcome_col <- function(df) {
  # Exclude known non-outcome columns
  meta_cols <- c(
    "date", "code_muni", "code_muni_7", "name_muni",
    "codigo_municipio_residencia", "codigo_municipio_ocorrencia",
    "codigo_municipio_nascimento", "codigo_municipio",
    "residence_municipality_code", "municipality_code",
    "codigo_municipio_notificacao", "codigo_municipio_paciente",
    "uf_municipio_estabelecimento", "CODMUNRES", "MUNI_RES",
    "code_state", "abbrev_state", "name_state",
    "geom", "geometry", "._muni6"
  )
  candidate <- setdiff(names(df), meta_cols)
  num_cols  <- candidate[vapply(candidate, function(col) {
    is.integer(df[[col]]) || is.numeric(df[[col]])
  }, logical(1))]

  # Priority: canonical outcome-column name patterns
  preferred_rx <- c(
    "^n_obitos$", "^n_internacoes$", "^n_nascimentos$",
    "^n_casos$",  "^n_procedimentos$", "^n_estabelecimentos$",
    "^n_deaths$", "^n_hospitalizations$", "^n_births$",
    "^n_cases$",  "^n_procedures$", "^n_establishments$",
    "^n_muertes$", "^n_hospitalizaciones$", "^n_nacimientos$",
    "^n_procedimientos$", "^n_establecimientos$",
    "^n_", "obito", "internac", "caso", "morte",
    "hospitaliz", "death", "case", "admission", "birth", "nascimento"
  )

  for (rx in preferred_rx) {
    matched <- num_cols[grepl(rx, num_cols, ignore.case = TRUE, perl = TRUE)]
    if (length(matched) > 0L) return(matched[1])
  }

  if (length(num_cols) > 0L) return(num_cols[1])
  NULL
}

#' Auto-detect municipality code column
#' @keywords internal
#' @noRd
.map_detect_muni_col <- function(df) {
  priority <- c(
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
  found <- priority[priority %in% names(df)]
  if (length(found) > 0L) return(found[1])

  # Fallback: any column whose name looks like a municipality code
  rx <- "muni|municipio|municipality|ibge"
  fallback <- names(df)[grepl(rx, names(df), ignore.case = TRUE)]
  if (length(fallback) > 0L) return(fallback[1])

  NULL
}

#' Resolve palette string to colour vector
#' @keywords internal
#' @noRd
.map_palette_colors <- function(palette, n = 9L) {
  # viridis family
  if (palette %in% c("viridis", "magma", "inferno", "cividis", "plasma")) {
    if (requireNamespace("viridisLite", quietly = TRUE)) {
      fn <- switch(palette,
        viridis = viridisLite::viridis,
        magma   = viridisLite::magma,
        inferno = viridisLite::inferno,
        cividis = viridisLite::cividis,
        plasma  = viridisLite::plasma
      )
      return(fn(n, direction = 1))
    }
    # Fallback to built-in perceptual blue
    return(grDevices::colorRampPalette(
      c("#F7FBFF", "#D0E1F2", "#8AB6D6", "#3B7EA1", "#0B3C5D")
    )(n))
  }

  # Science / Nature sequential aliases
  if (palette %in% c("nature", "science")) {
    return(grDevices::colorRampPalette(
      c("#F7FBFF", "#D0E1F2", "#8AB6D6", "#3B7EA1", "#0B3C5D")
    )(n))
  }

  # ggsci aliases (categorical / qualitative \u2014 interpolated for continuous)
  if (palette %in% c("lancet", "nejm")) {
    if (requireNamespace("ggsci", quietly = TRUE)) {
      pal_fn <- switch(palette,
        lancet = ggsci::pal_lancet(),
        nejm   = ggsci::pal_nejm()
      )
      cols <- pal_fn(min(n, 9L))
      if (n > length(cols)) cols <- grDevices::colorRampPalette(cols)(n)
      return(cols)
    }
    palette <- "YlOrRd"
  }

  # RColorBrewer palettes
  if (requireNamespace("RColorBrewer", quietly = TRUE)) {
    all_pals <- rownames(RColorBrewer::brewer.pal.info)
    if (palette %in% all_pals) {
      max_n <- RColorBrewer::brewer.pal.info[palette, "maxcolors"]
      cols  <- RColorBrewer::brewer.pal(min(n, max_n), palette)
      if (n > length(cols)) cols <- grDevices::colorRampPalette(cols)(n)
      return(cols)
    }
  }

  # Built-in perceptual blue fallback (colorblind-safe)
  grDevices::colorRampPalette(
    c("#F7FBFF", "#D0E1F2", "#8AB6D6", "#3B7EA1", "#0B3C5D")
  )(n)
}

#' Build a leaflet widget for the map's underlying sf data
#'
#' Used in place of `plotly::ggplotly()`, which cannot render `coord_sf`/
#' `geom_sf` output. Colours either `fill_class` (quantile_choropleth,
#' discrete) or `fill_var` (bubble/choropleth, continuous, `log1p`-scaled
#' when `log_scale = TRUE`) with the same palette as the static plot.
#' @keywords internal
#' @noRd
.map_leaflet_widget <- function(spatial, palette, log_scale, fill_lbl) {
  is_point <- all(sf::st_geometry_type(spatial) %in% c("POINT", "MULTIPOINT"))

  if ("fill_class" %in% names(spatial) && any(!is.na(spatial$fill_class))) {
    values  <- spatial$fill_class
    pal_fun <- leaflet::colorFactor(
      .map_palette_colors(palette, n = nlevels(values)),
      domain = values, na.color = "#cccccc"
    )
  } else {
    values  <- spatial$fill_var
    scaled  <- if (isTRUE(log_scale)) log1p(pmax(values, 0, na.rm = TRUE)) else values
    pal_fun <- leaflet::colorNumeric(
      .map_palette_colors(palette, n = 9L),
      domain = scaled, na.color = "#cccccc"
    )
    values <- scaled
  }

  label <- if ("name" %in% names(spatial)) spatial$name else NULL
  fill_val <- if ("fill_var" %in% names(spatial)) scales::comma(round(spatial$fill_var, 1)) else as.character(values)
  popup <- paste0(
    if (!is.null(label)) paste0("<strong>", label, "</strong><br/>") else "",
    fill_lbl, ": ", fill_val
  )

  m <- leaflet::leaflet(spatial) |>
    .map_openfreemap()

  m <- if (is_point) {
    m |> leaflet::addCircleMarkers(
      radius = 6, stroke = FALSE, fillOpacity = 0.8,
      color = pal_fun(values), popup = popup
    )
  } else {
    m |> leaflet::addPolygons(
      fillColor = pal_fun(values), fillOpacity = 0.75,
      color = "#666666", weight = 0.5, popup = popup
    )
  }

  m |> leaflet::addLegend(pal = pal_fun, values = values, title = fill_lbl, position = "bottomright")
}
