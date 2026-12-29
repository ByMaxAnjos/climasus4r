#' Display the climasus4r Pipeline Overview
#'
#' Prints a colour-coded pipeline overview to the console and, optionally,
#' opens a self-contained HTML page in the browser (or RStudio viewer) showing
#' all ten stages of the climasus4r health-climate-environment workflow plus
#' utility functions.
#'
#' @param lang Character scalar, `"pt"` (default), `"en"` or `"es"`.
#' @param output Character scalar or vector, subset of `"console"` and `"html"`;
#'   the default `c("console", "html")` produces both, `"console"` only prints.
#'   Invalid values abort.
#' @param open Logical scalar, default `TRUE`. If `TRUE` and the session is
#'   interactive, opens the HTML page in the browser/viewer; ignored when
#'   `"html"` is not in `output`.
#'
#' @return Invisibly, the path (character) of the generated HTML file, or
#'   `NULL` when `"html"` is not in `output`. Called for its side effects.
#'
#' @examples
#' \dontrun{
#' sus_welcome()
#' sus_welcome(lang = "en")
#' sus_welcome(output = "html", open = TRUE)
#' sus_welcome(lang = "es", output = c("console", "html"))
#' }
#'
#' @seealso [sus_data_import()], [sus_data_standardize()], [sus_data_create_variables()]
#'
#' @export
#' @importFrom cli cli_rule cli_text style_bold style_italic col_blue col_green col_cyan col_magenta col_yellow
#' @importFrom rlang is_interactive
sus_welcome <- function(
    lang   = "pt",
    output = c("console", "html"),
    open   = TRUE
) {
  lang   <- match.arg(lang,   c("pt", "en", "es"))
  output <- match.arg(output, c("console", "html"), several.ok = TRUE)

  ver <- tryCatch(
    as.character(utils::packageVersion("climasus4r")),
    error = function(e) "1.0.0"
  )

  stages <- .welcome_stages(lang)

  if ("console" %in% output) .welcome_console(stages, lang, ver)

  html_path <- NULL
  if ("html" %in% output) {
    html_path <- .welcome_html(stages, lang, ver)
    if (open && rlang::is_interactive()) {
      if (requireNamespace("rstudioapi", quietly = TRUE) &&
          rstudioapi::isAvailable()) {
        rstudioapi::viewer(html_path)
      } else {
        utils::browseURL(html_path)
      }
    }
  }

  invisible(html_path)
}

# -- Stage definitions ---------------------------------------------------------
# num = 0 marks the utility section (rendered differently: no number badge,
# no arrow, distinct colour scheme).

.welcome_stages <- function(lang) {
  raw <- list(
    list(num = 1, color = "blue",
         name = c(pt = "IMPORTA\u00c7\u00c3O",          en = "IMPORT",                    es = "IMPORTACI\u00d3N"),
         fns  = c("sus_data_import()", "sus_data_read()"),
         desc = c(
           pt = "Importa dados do DATASUS (SIM, SIH, SINAN, SIA, CNES, SINASC) com cache autom\u00e1tico e processamento paralelo",
           en = "Imports DATASUS data (SIM, SIH, SINAN, SIA, CNES, SINASC) with automatic caching and parallel processing",
           es = "Importa datos del DATASUS (SIM, SIH, SINAN, SIA, CNES, SINASC) con cach\u00e9 autom\u00e1tico y procesamiento paralelo"
         )),
    list(num = 2, color = "blue",
         name = c(pt = "PREPARA\u00c7\u00c3O E LIMPEZA", en = "DATA PREPARATION",         es = "PREPARACI\u00d3N"),
         fns  = c("sus_data_clean_encoding()", "sus_data_standardize()", "sus_data_check()"),
         desc = c(
           pt = "Corrige encoding Latin1/UTF-8, padroniza 80+ nomes de colunas e valores categ\u00f3ricos e verifica a consist\u00eancia dos registros",
           en = "Fixes Latin1/UTF-8 encoding, standardises 80+ column names and categorical values and checks record consistency",
           es = "Corrige encoding Latin1/UTF-8, estandariza 80+ nombres de columnas y valores categ\u00f3ricos y verifica la consistencia de los registros"
         )),
    list(num = 3, color = "blue",
         name = c(pt = "FILTRAGEM E DERIVA\u00c7\u00c3O",  en = "FILTERING & VARIABLES",  es = "FILTRADO Y DERIVACI\u00d3N"),
         fns  = c("sus_data_filter_cid()", "sus_data_filter_demographics()", "sus_data_filter_classification()",
                  "sus_data_create_variables()", "sus_data_cid_select()"),
         desc = c(
           pt = "Filtra por CID-10, vari\u00e1veis demogr\u00e1ficas e classifica\u00e7\u00e3o final (SINAN), cria vari\u00e1veis derivadas e explora grupos de doen\u00e7as",
           en = "Filters by ICD-10, demographics and final case classification (SINAN), creates derived variables and explores disease groups",
           es = "Filtra por CIE-10, variables demogr\u00e1ficas y clasificaci\u00f3n final (SINAN), crea variables derivadas y explora grupos de enfermedades"
         )),
    list(num = 4, color = "blue",
         name = c(pt = "AGREGA\u00c7\u00c3O",              en = "AGGREGATION",             es = "AGREGACI\u00d3N"),
         fns  = c("sus_data_aggregate()", "sus_data_quality_report()", "sus_data_ts_quality()"),
         desc = c(
           pt = "Agrega registros individuais por munic\u00edpio/data, gera relat\u00f3rio de qualidade e avalia completude de s\u00e9ries temporais",
           en = "Aggregates individual records by municipality/date, generates a quality report and evaluates time series completeness",
           es = "Agrega registros individuales por municipio/fecha, genera reporte de calidad y eval\u00faa completitud de series temporales"
         )),
    list(num = 5, color = "green",
         name = c(pt = "INTEGRA\u00c7\u00c3O ESPACIAL",    en = "SPATIAL JOIN",            es = "INTEGRACI\u00d3N ESPACIAL"),
         fns  = c("sus_spatial_join()"),
         desc = c(
           pt = "Vincula dados de sa\u00fade a pol\u00edgonos municipais e estaduais brasileiros via geobr + sf",
           en = "Links health data to Brazilian municipal and state polygons via geobr + sf",
           es = "Vincula datos de salud a pol\u00edgonos municipales y estatales de Brasil via geobr + sf"
         )),
    list(num = 6, color = "cyan",
         name = c(pt = "INTEGRA\u00c7\u00c3O CLIM\u00c1TICA",   en = "CLIMATE DATA",            es = "DATOS CLIM\u00c1TICOS"),
         fns  = c("sus_climate_inmet()", "sus_climate_fill_inmet()", "sus_climate_aggregate()",
                  "sus_climate_uniplu()", "sus_climate_normals()", "sus_climate_normals_meta()",
                  "sus_climate_anomaly()", "sus_climate_compute_indicators()", "sus_climate_compute_heatwaves()",
                  "sus_climate_compute_coldwaves()", "sus_climate_compute_spi()", "sus_climate_compute_spei()",
                  "hw_get_events()", "hw_count_by_year()", "hw_active_days()",
                  "cw_get_events()", "cw_count_by_year()", "cw_active_days()",
                  "sus_grid_era5()", "sus_grid_brdwgd()", "sus_grid_chirps()",
                  "sus_grid_pdsi()", "sus_grid_smvi()", "sus_grid_pollution_cams()",
                  "sus_grid_pollution_merra2()", "sus_grid_pollution_ghap()", "sus_grid_fires()",
                  "sus_grid_prodes()", "sus_grid_meta_tree()", "sus_grid_koppen()",
                  "sus_grid_join()"),
         desc = c(
           pt = "Esta\u00e7\u00f5es INMET, UNIPLU-BR, normais e anomalias, ERA5, BR-DWGD, CHIRPS, secas (PDSI, SMVI, SPI/SPEI), polui\u00e7\u00e3o do ar (CAMS, MERRA-2, GHAP), inc\u00eandios, desmatamento (PRODES), altura do dossel, K\u00f6ppen, \u00edndices bioclim\u00e1ticos e ondas de calor e frio",
           en = "INMET stations, UNIPLU-BR, normals and anomalies, ERA5, BR-DWGD, CHIRPS, drought (PDSI, SMVI, SPI/SPEI), air pollution (CAMS, MERRA-2, GHAP), fires, deforestation (PRODES), canopy height, K\u00f6ppen, bioclimatic indices and heat and cold waves",
           es = "Estaciones INMET, UNIPLU-BR, normales y anomal\u00edas, ERA5, BR-DWGD, CHIRPS, sequ\u00edas (PDSI, SMVI, SPI/SPEI), contaminaci\u00f3n del aire (CAMS, MERRA-2, GHAP), incendios, deforestaci\u00f3n (PRODES), altura del dosel, K\u00f6ppen, \u00edndices bioclim\u00e1ticos y olas de calor y fr\u00edo"
         )),
    list(num = 7, color = "cyan",
         name = c(pt = "SOCIOECON\u00d4MICO",          en = "SOCIOECONOMIC",           es = "SOCIOECON\u00d3MICO"),
         fns  = c("sus_census_join()", "sus_census_select()", "sus_socio_compute_indicators()",
                  "sus_socio_list_indicators()"),
         desc = c(
           pt = "Adiciona indicadores do Censo IBGE e \u00edndices compostos de vulnerabilidade socioecon\u00f4mica",
           en = "Adds IBGE Census indicators and composite socioeconomic vulnerability indices",
           es = "Agrega indicadores del Censo IBGE e \u00edndices compuestos de vulnerabilidad socioecon\u00f3mica"
         )),
    list(num = 8, color = "magenta",
         name = c(pt = "MODELAGEM EPIDEMIOL\u00d3GICA", en = "EPIDEMIOLOGICAL MODELLING", es = "MODELADO EPIDEMIOL\u00d3GICO"),
         fns  = c("sus_mod_dlnm()", "sus_mod_af()", "sus_mod_burden()",
                  "sus_mod_casecrossover()", "sus_mod_excess()", "sus_mod_its()",
                  "sus_mod_pool()", "sus_mod_metaregression()", "sus_mod_sensitivity()",
                  "sus_mod_ml()", "sus_mod_spatial_weights()", "sus_mod_spatial_moran()",
                  "sus_mod_spatial_scan()", "sus_mod_spatial_reg()", "sus_mod_spatial_bayes()",
                  "sus_mod_spacetime_bayes()", "sus_mod_spacetime_predict()", "sus_mod_spacetime_exceedance()",
                  "sus_mod_vulnerability_index()", "sus_mod_swot()"),
         desc = c(
           pt = "DLNM, fra\u00e7\u00e3o atribu\u00edvel, carga de doen\u00e7a, caso-cruzado, ITS, meta-an\u00e1lise, ML, an\u00e1lise espacial e espa\u00e7o-temporal Bayesiana, vulnerabilidade e SWOT",
           en = "DLNM, attributable fraction, disease burden, case-crossover, ITS, meta-analysis, ML, spatial and Bayesian space-time analysis, vulnerability and SWOT",
           es = "DLNM, fracci\u00f3n atribuible, carga de enfermedad, caso-cruzado, ITS, meta-an\u00e1lisis, ML, an\u00e1lisis espacial y espacio-temporal Bayesiano, vulnerabilidad y SWOT"
         )),
    list(num = 9, color = "yellow",
         name = c(pt = "VISUALIZA\u00c7\u00c3O",            en = "VISUALIZATION",           es = "VISUALIZACI\u00d3N"),
         fns  = c(
           # Dados de saude
           "sus_data_plot_demographics()", "sus_data_plot_aggregate_ts()", "sus_data_plot_aggregate_map()",
           # Clima
           "sus_climate_plot_aggregate()", "sus_climate_plot_fill()",
           "sus_climate_plot_heatwaves()", "sus_climate_plot_coldwaves()", "sus_grid_plot()",
           # Modelos
           "sus_mod_plot_dlnm()", "sus_mod_plot_af()", "sus_mod_plot_burden()",
           "sus_mod_plot_pool()", "sus_mod_plot_sensitivity()", "sus_mod_plot_ml()",
           "sus_mod_plot_spacetime()", "sus_mod_plot_spatial_bayes()", "sus_mod_plot_spatial_moran()",
           "sus_mod_plot_spatial_scan()", "sus_mod_plot_swot()", "sus_mod_plot_vulnerability()"
         ),
         desc = c(
           pt = "Pir\u00e2mide et\u00e1ria, s\u00e9rie temporal, mapa coropl\u00e9tico; ondas de calor e frio; superf\u00edcies DLNM, forest plot, carga, spatial scan, vulnerabilidade",
           en = "Demographic pyramid, time series, choropleth map; heat and cold waves; DLNM surfaces, forest plot, burden, spatial scan, vulnerability",
           es = "Pir\u00e1mide demogr\u00e1fica, serie temporal, mapa coropl\u00e9tico; olas de calor y fr\u00edo; superficies DLNM, forest plot, carga, spatial scan, vulnerabilidad"
         )),
    list(num = 10, color = "yellow",
         name = c(pt = "EXPORTA\u00c7\u00c3O",              en = "EXPORT",                  es = "EXPORTACI\u00d3N"),
         fns  = c("sus_data_export()", "write_parquet_climasus()", "write_duckdb_climasus()",
                  "sus_as_arrow()", "sus_as_duckdb()"),
         desc = c(
           pt = "Exporta para CSV, Parquet ou DuckDB preservando todos os metadados do pipeline (sus_meta)",
           en = "Exports to CSV, Parquet or DuckDB preserving all pipeline metadata (sus_meta)",
           es = "Exporta a CSV, Parquet o DuckDB preservando todos los metadatos del pipeline (sus_meta)"
         )),
    # num = 0 ? utility section (no stage number, no connecting arrow)
    list(num = 0, color = "slate",
         name = c(pt = "UTILIT\u00c1RIOS",             en = "UTILITIES",               es = "UTILIDADES"),
         fns  = c("sus_meta()", "sus_chat()", "sus_install_deps()",
                  "sus_cache_info()", "sus_cache_clear()"),
         desc = c(
           pt = "Metadados do pipeline, assistente de IA, instala\u00e7\u00e3o de depend\u00eancias opcionais e gest\u00e3o do cache",
           en = "Pipeline metadata, AI assistant, optional dependency installation and cache management",
           es = "Metadatos del pipeline, asistente de IA, instalaci\u00f3n de dependencias opcionales y gesti\u00f3n del cach\u00e9"
         )),
    list(num = 0, color = "slate",
         name = c(pt = "RAP (Pipelines Reprodut\u00edveis)", en = "RAP (Reproducible Pipelines)", es = "RAP (Pipelines Reproducibles)"),
         fns  = c("sus_rap_export()", "sus_rap_read()", "sus_rap_inspect()", "sus_rap_run()",
                  "sus_rap_update()", "sus_rap_targets()", "sus_rap_make()",
                  "sus_rap_recipe()", "sus_rap_from_recipe()", "sus_rap_gui()", "sus_rap_template()"),
         desc = c(
           pt = "Exporte, compartilhe e reexecute pipelines como RAPs. Integra com targets, Shiny GUI, receitas YAML e scaffolding de projetos",
           en = "Export, share and re-run pipelines as RAPs. Integrates with targets, Shiny GUI, YAML recipes and project scaffolding",
           es = "Exporte, comparta y reejecutue pipelines como RAPs. Integra con targets, Shiny GUI, recetas YAML y scaffolding de proyectos"
         ))
  )

  lapply(raw, function(s) {
    s$name_l <- s$name[[lang]]
    s$desc_l <- s$desc[[lang]]
    s
  })
}

# -- Console output ------------------------------------------------------------

.welcome_console <- function(stages, lang, ver) {
  title <- switch(lang,
    pt = "Pipeline Integrado de An\u00e1lise Sa\u00fade\u2013Clima\u2013Ambiente no Brasil",
    en = "Integrated Health\u2013Climate\u2013Environment Analysis Pipeline for Brazil",
    es = "Pipeline Integrado de An\u00e1lisis Salud\u2013Clima\u2013Ambiente en Brasil"
  )
  lbl <- switch(lang,
    pt = list(lang = "Idioma",   docs = "Docs", cite = "Cita\u00e7\u00e3o",  util = "Utilit\u00e1rios"),
    en = list(lang = "Language", docs = "Docs", cite = "Citation", util = "Utilities"),
    es = list(lang = "Idioma",   docs = "Docs", cite = "Citar",    util = "Utilidades")
  )

  color_fn <- function(col) {
    switch(col,
      blue    = cli::col_blue,
      green   = cli::col_green,
      cyan    = cli::col_cyan,
      magenta = cli::col_magenta,
      yellow  = cli::col_yellow,
      slate   = function(x) cli::col_grey(x),
      identity
    )
  }

  cli::cli_rule(
    left  = cli::style_bold(paste0("climasus4r ", ver)),
    right = "github.com/ByMaxAnjos/climasus4r"
  )
  cli::cli_text(cli::style_italic(title))
  cli::cli_rule()
  cat("\n")

  # Pipeline stages (num > 0)
  pipe_stages <- Filter(function(s) s$num > 0, stages)
  for (i in seq_along(pipe_stages)) {
    s  <- pipe_stages[[i]]
    fn <- color_fn(s$color)
    cat(fn(cli::style_bold(paste0("  ", s$num, ". ", s$name_l))), "\n")
    # Wrap function names: 3 per line for readability
    fns_rows <- split(s$fns, ceiling(seq_along(s$fns) / 3))
    for (row in fns_rows) cat("     ", paste(row, collapse = "  "), "\n")
    cat("\n")
    if (i < length(pipe_stages)) cat("               \u2193\n\n")
  }

  # Utility section (num == 0)
  util_stages <- Filter(function(s) s$num == 0, stages)
  if (length(util_stages) > 0) {
    cli::cli_rule()
    for (s in util_stages) {
      fn <- color_fn(s$color)
      cat(fn(cli::style_bold(paste0("  \u25c6 ", s$name_l))), "\n")
      cat("     ", paste(s$fns, collapse = "  "), "\n\n")
    }
  }

  cli::cli_rule()
  cli::cli_text(paste0(lbl$lang, ": {.val ", lang, "} \u00b7 Backends: tibble \u00b7 parquet \u00b7 duckdb"))
  cli::cli_text(paste0(lbl$docs, ": {.url https://byMaxAnjos.github.io/climasus4r}"))
  cli::cli_text(paste0(lbl$cite, ': {.code citation("climasus4r")}'))
  cli::cli_rule()

  invisible(NULL)
}

# -- HTML output ---------------------------------------------------------------

.welcome_html <- function(stages, lang, ver) {
  title <- switch(lang,
    pt = "Pipeline Integrado de An\u00e1lise Sa\u00fade\u2013Clima\u2013Ambiente",
    en = "Integrated Health\u2013Climate\u2013Environment Analysis Pipeline",
    es = "Pipeline Integrado de An\u00e1lisis Salud\u2013Clima\u2013Ambiente"
  )
  subtitle <- switch(lang,
    pt = paste0("Brasil \u00b7 climasus4r v", ver),
    en = paste0("Brazil \u00b7 climasus4r v", ver),
    es = paste0("Brasil \u00b7 climasus4r v", ver)
  )
  footer_label <- switch(lang,
    pt = paste0("climasus4r v", ver,
      " &middot; Idioma: ", lang,
      " &middot; Backends: tibble &middot; parquet &middot; duckdb &middot; ",
      "<a href='https://github.com/ByMaxAnjos/climasus4r'>GitHub</a>"),
    en = paste0("climasus4r v", ver,
      " &middot; Language: ", lang,
      " &middot; Backends: tibble &middot; parquet &middot; duckdb &middot; ",
      "<a href='https://github.com/ByMaxAnjos/climasus4r'>GitHub</a>"),
    es = paste0("climasus4r v", ver,
      " &middot; Idioma: ", lang,
      " &middot; Backends: tibble &middot; parquet &middot; duckdb &middot; ",
      "<a href='https://github.com/ByMaxAnjos/climasus4r'>GitHub</a>")
  )

  palette <- list(
    blue    = list(bg = "#dbe4ff", border = "#4c6ef5", text = "#1e3a8a", badge = "#4c6ef5"),
    green   = list(bg = "#d3f9d8", border = "#2f9e44", text = "#1b5e20", badge = "#2f9e44"),
    cyan    = list(bg = "#c3fae8", border = "#0ca678", text = "#004d38", badge = "#0ca678"),
    magenta = list(bg = "#e5dbff", border = "#7950f2", text = "#3b0764", badge = "#7950f2"),
    yellow  = list(bg = "#fff3bf", border = "#e67700", text = "#7c4a00", badge = "#f08c00"),
    slate   = list(bg = "#f1f5f9", border = "#94a3b8", text = "#1e293b", badge = "#64748b")
  )

  pipe_stages <- Filter(function(s) s$num > 0, stages)
  util_stages <- Filter(function(s) s$num == 0, stages)

  # Build pipeline cards
  pipe_cards <- vapply(seq_along(pipe_stages), function(i) {
    s <- pipe_stages[[i]]
    p <- palette[[s$color]]
    pills <- paste(
      sprintf('<span class="pill" style="background:%s">%s</span>', p$badge, s$fns),
      collapse = "\n        "
    )
    arrow <- if (i < length(pipe_stages))
      sprintf('\n  <div class="arrow" style="color:%s">&#8595;</div>', p$border)
    else ""
    paste0(
      sprintf('\n  <div class="card" style="border-color:%s;background:%s">\n', p$border, p$bg),
      sprintf('    <div class="card-head">\n      <span class="num" style="background:%s">%d</span>\n      <span class="name" style="color:%s">%s</span>\n    </div>\n',
              p$badge, s$num, p$text, s$name_l),
      sprintf('    <div class="pills">\n        %s\n    </div>\n', pills),
      sprintf('    <p class="desc" style="color:%s">%s</p>\n  </div>', p$text, s$desc_l),
      arrow
    )
  }, character(1))

  # Build utility cards
  util_cards <- if (length(util_stages) > 0) {
    util_label <- switch(lang,
      pt = "Utilit\u00e1rios", en = "Utilities", es = "Utilidades"
    )
    inner <- vapply(util_stages, function(s) {
      p <- palette[["slate"]]
      pills <- paste(
        sprintf('<span class="pill" style="background:%s">%s</span>', p$badge, s$fns),
        collapse = "\n        "
      )
      paste0(
        sprintf('<div class="util-card" style="border-color:%s;background:%s">', p$border, p$bg),
        sprintf('<div class="card-head"><span class="util-icon" style="background:%s">&#9670;</span><span class="name" style="color:%s">%s</span></div>',
                p$badge, p$text, s$name_l),
        sprintf('<div class="pills">\n        %s\n    </div>', pills),
        sprintf('<p class="desc" style="color:%s">%s</p></div>', p$text, s$desc_l)
      )
    }, character(1))
    paste0(
      '\n  <div class="util-section">\n',
      '    <div class="util-divider"><span>', util_label, '</span></div>\n',
      '    ', paste(inner, collapse = "\n    "), '\n',
      '  </div>'
    )
  } else ""

  css <- paste0(
    '*,*::before,*::after{box-sizing:border-box;margin:0;padding:0}',
    'body{font-family:-apple-system,BlinkMacSystemFont,"Segoe UI",Roboto,sans-serif;',
         'background:#0f172a;color:#e2e8f0;min-height:100vh;padding:2rem 1rem}',
    '.wrap{max-width:760px;margin:0 auto}',
    'header{text-align:center;margin-bottom:2.5rem}',
    '.logo{font-size:2.4rem;font-weight:800;letter-spacing:-1px;',
          'background:linear-gradient(135deg,#4c6ef5 0%,#0ca678 50%,#7950f2 100%);',
          '-webkit-background-clip:text;-webkit-text-fill-color:transparent;background-clip:text}',
    '.sub{color:#94a3b8;font-size:.9rem;margin-top:.35rem}',
    '.card{width:100%;border:2px solid;border-radius:12px;padding:1rem 1.3rem;',
          'transition:transform .15s,box-shadow .15s;cursor:default}',
    '.card:hover{transform:translateX(5px);box-shadow:-5px 5px 18px rgba(0,0,0,.35)}',
    '.card-head{display:flex;align-items:center;gap:.7rem;margin-bottom:.6rem}',
    '.num{color:#fff;font-weight:700;font-size:.75rem;border-radius:50%;',
         'width:26px;height:26px;display:flex;align-items:center;justify-content:center;flex-shrink:0}',
    '.name{font-weight:700;font-size:.88rem;letter-spacing:.04em;text-transform:uppercase}',
    '.pills{display:flex;flex-wrap:wrap;gap:.3rem;margin-bottom:.5rem}',
    '.pill{font-family:"SF Mono","Fira Code",Consolas,monospace;font-size:.67rem;',
          'padding:.17rem .42rem;border-radius:5px;color:#fff;font-weight:600;opacity:.92}',
    '.desc{font-size:.78rem;line-height:1.55;opacity:.82}',
    '.arrow{text-align:center;font-size:1.5rem;padding:.15rem 0;opacity:.65;user-select:none}',
    '.util-section{margin-top:1.8rem}',
    '.util-divider{display:flex;align-items:center;gap:.8rem;margin-bottom:1rem;color:#64748b;font-size:.78rem;font-weight:600;letter-spacing:.06em;text-transform:uppercase}',
    '.util-divider::before,.util-divider::after{content:"";flex:1;height:1px;background:#1e293b}',
    '.util-card{border:2px solid;border-radius:12px;padding:1rem 1.3rem;',
               'transition:transform .15s,box-shadow .15s;cursor:default}',
    '.util-card:hover{transform:translateX(5px);box-shadow:-5px 5px 18px rgba(0,0,0,.25)}',
    '.util-icon{color:#fff;font-size:.7rem;border-radius:4px;',
               'width:26px;height:26px;display:flex;align-items:center;justify-content:center;flex-shrink:0}',
    'footer{text-align:center;margin-top:2.5rem;color:#64748b;font-size:.76rem;line-height:1.9}',
    'footer a{color:#818cf8;text-decoration:none}',
    'footer a:hover{text-decoration:underline}'
  )

  html <- paste0(
    '<!DOCTYPE html>\n<html lang="', lang, '">\n<head>\n',
    '<meta charset="UTF-8">\n',
    '<meta name="viewport" content="width=device-width,initial-scale=1.0">\n',
    '<title>climasus4r v', ver, '</title>\n',
    '<style>', css, '</style>\n</head>\n<body>\n',
    '<div class="wrap">\n',
    '  <header>\n',
    '    <div class="logo">climasus4r</div>\n',
    '    <div class="sub">', title, '<br><small>', subtitle, '</small></div>\n',
    '  </header>\n',
    paste(pipe_cards, collapse = "\n"),
    util_cards,
    '\n  <footer>', footer_label, '</footer>\n',
    '</div>\n</body>\n</html>'
  )

  path <- tempfile(fileext = ".html")
  writeLines(html, path, useBytes = FALSE)
  path
}
