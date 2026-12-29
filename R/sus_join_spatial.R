#' @title Spatially Link SUS Data to Brazilian Geographic Units
#' @description Joins a standardized SUS `climasus_df` to official Brazilian
#' geographic boundaries (municipality, health region, biome, census-related
#' and environmental layers, neighborhoods) or geocodes postal codes (CEP), and
#' returns an `sf` object. Run it after [sus_data_standardize()] (stage
#' `"stand"` or later, e.g. after filtering/derivation/aggregation steps) and
#' before [sus_census_join()] / the `sus_grid_*()` + [sus_grid_join()]
#' steps and the spatial models (`sus_mod_spatial_*()`). It works for all
#' DATASUS systems with a municipality column (SIM, SIH, SINAN, SIA, CNES,
#' SINASC); `level = "cep"` needs SIH or CNES, `"health_facilities"` needs CNES
#' and `"neighborhood"` needs CNES or SIH.
#'
#' @param df A `climasus_df`, or a lazy Arrow/DuckDB table from the pipeline: its
#'   rows are filtered to known municipalities before being loaded, since the
#'   result has one geometry per row (other inputs, including a plain
#'   `data.frame`, error) whose `sus_meta` stage is `"stand"` or later, with
#'   at least one row. It needs a geographic identifier column (see
#'   `join_col`); a `date` column is expected when the result is stored in the
#'   metadata. Created by [sus_data_import()] -> [sus_data_clean_encoding()] ->
#'   [sus_data_standardize()] (optionally followed by filtering/aggregation).
#' @param level Character scalar. Geographic unit to join; default `"munic"`.
#'   Invalid values error. Options:
#'   \itemize{
#'     \item Administrative: `"munic"` (municipality polygons, default).
#'     \item Health: `"health_region"`, `"health_facilities"` (CNES only,
#'       joined by CNES code), `"schools"`.
#'     \item Environmental: `"amazon"`, `"biomes"`, `"conservation_units"`,
#'       `"disaster_risk_area"`, `"semiarid"`, `"indigenous_land"`.
#'     \item Urban: `"neighborhood"` (SIH or CNES), `"urban_area"`,
#'       `"metro_area"`, `"urban_concentrations"`, `"pop_arrangements"`.
#'     \item Postal code: `"cep"` (SIH or CNES only; geocoded to POINTs with
#'       `geocodebr`).
#'   }
#'   Except for `"cep"`, `"health_facilities"` and `"neighborhood"`, the link
#'   is made through the municipality code; municipality codes of 6 or 7 digits
#'   are matched against the 6-digit IBGE code. Rows with no match in the
#'   boundary layer are dropped (inner join) and rows can be repeated when a
#'   municipality falls in several units (many-to-many).
#' @param join_col Character scalar naming the column of `df` that holds the
#'   geographic identifier (municipality code, or CEP for `level = "cep"`).
#'   `NULL` (default) auto-detects: for `"munic"` the first present of
#'   `codigo_municipio_ocorrencia`, `codigo_municipio_residencia`,
#'   `codigo_municipio`, `codigo_municipio_nascimento`,
#'   `codigo_municipio_paciente`, `uf_municipio_estabelecimento`,
#'   `CODMUNRES` (and their English/Spanish equivalents) in that priority;
#'   for `"cep"` the CEP/zip-code column. A name not in `df` errors; if
#'   auto-detection fails an error lists the expected columns. The column is
#'   coerced to character (CEPs are zero-padded to 8 digits) and renamed to
#'   `code_muni` (or `cep`) in the result.
#' @param lang Character scalar. Message language: `"pt"` (default), `"en"` or
#'   `"es"`; other values fall back to `"pt"` with a warning.
#' @param use_cache Logical scalar. If `TRUE` (default), boundary layers are
#'   cached on disk in `cache_dir` (Parquet/GeoPackage) and reused; `FALSE`
#'   downloads them again.
#' @param cache_dir Character scalar. Directory for the cache; created if
#'   missing. Default `"~/.climasus4r_cache/spatial"`.
#' @param verbose Logical scalar. If `TRUE` (default), prints progress, cache
#'   status and join statistics.
#' @param sf_object Logical scalar. If `TRUE`, the result is also an `sf`
#'   object, ready for `plot()`, `sf::st_*()` or `ggplot2::geom_sf()`. If
#'   `FALSE` (default), it is a `climasus_df` table that keeps the geometry
#'   column; `sf::st_as_sf()` converts it later.
#'
#' @return A `climasus_df` (also an `sf` object when `sf_object = TRUE`): all
#'   columns of `df` plus the attributes of the joined layer and a geometry column
#'   (POLYGON/MULTIPOLYGON for areal levels, POINT for `"cep"` and
#'   `"health_facilities"`). For `level = "munic"` it adds `code_muni` (6
#'   digits), `code_muni_7` (7 digits), `name_muni`, etc. `sus_meta` is
#'   updated to `stage = "spatial"`, `type = <level>`, `spatial = TRUE`; the
#'   `system` is preserved and a history entry is appended.
#'
#' @details
#' **Caching**: boundary layers are downloaded once (via `geobr` and related
#' sources) and cached in `cache_dir`, which makes repeated calls much faster
#' and allows offline reuse.
#'
#' **Code normalization**: all join columns become character; 7-digit
#' municipality codes are matched on their first 6 digits; CEPs are
#' left-padded with zeros to 8 characters.
#'
#' @references
#' Pereira, R.H.M.; Goncalves, C.N.; et. all (2019) geobr: Loads Shapefiles of Official Spatial Data Sets of Brazil. GitHub repository - https://github.com/ipeaGIT/geobr.
#' Pereira, Rafael H. M.; Barbosa, Rogerio J. (2023) censobr: Download Data from Brazil's Population Census. R package version v0.4.0, https://CRAN.R-project.org/package=censobr. DOI: 10.32614/CRAN.package.censobr.
#'
#' @seealso [sus_data_standardize()], [sus_data_aggregate()],
#'   [sus_census_join()], [sus_grid_join()], [sus_data_plot_aggregate_map()]
#'
#' @examples
#' \dontrun{
#' library(climasus4r)
#'
#' # Example 1: link mortality data to municipalities
#' df_sim <- sus_data_import(uf = "SP", year = 2023, system = "SIM-DO") |>
#'   sus_data_standardize(lang = "pt")
#'
#' sf_sim <- sus_spatial_join(df = df_sim, level = "munic", sf_object = TRUE)
#'
#' # Example 2: geocode CEP for hospitalization data (SIH/CNES only)
#' df_sih <- sus_data_import(uf = "RJ", year = 2023, system = "SIH-RD") |>
#'   sus_data_standardize(lang = "pt")
#'
#' sf_cep <- sus_spatial_join(df = df_sih, level = "cep", lang = "pt")
#'
#' # Example 3: link to health regions, naming the municipality column
#' sf_reg <- sus_spatial_join(
#'   df       = df_sim,
#'   level    = "health_region",
#'   join_col = "codigo_municipio_residencia"
#' )
#' }
#' @export
#' @importFrom glue glue
#' @importFrom rlang .data
sus_spatial_join <- function(
  df,
  level = "munic",
  join_col = NULL,
  lang = "pt",
  use_cache = TRUE,
  cache_dir = "~/.climasus4r_cache/spatial",
  verbose = TRUE,
  sf_object = FALSE
) {
  # ============================================================================
  # 1. INPUT VALIDATION
  # ============================================================================

  # Lazy inputs (Arrow, DuckDB) stay lazy until section 4: detection of the join
  # column only needs the names, and the rows are filtered before being loaded
  is_lazy <- !is.data.frame(df) && inherits(df, c(
    "arrow_dplyr_query", "Dataset", "ArrowTabular", "Table", "tbl_lazy", "tbl_sql"
  ))
  if (!is.data.frame(df) && !is_lazy) {
    cli::cli_abort("Input 'df' must be a data.frame or a lazy Arrow/DuckDB table.")
  }

  if (!is_lazy && nrow(df) == 0) {
    cli::cli_abort("Input 'df' is empty (0 rows).")
  }

  if (!isTRUE(sf_object) && !isFALSE(sf_object)) {
    cli::cli_abort("{.arg sf_object} must be TRUE or FALSE.")
  }

  # Validate language
  if (!lang %in% c("en", "pt", "es")) {
    cli::cli_alert_warning("lang must be one of: 'en', 'pt', 'es'")
    lang <- "pt"
  }
  check_spatial(lang)
  # Get multilingual messages
  msg <- get_spatial_messages(lang)
  if (verbose) cli::cli_h1(msg$title)

  # Validate level
  valid_levels <- c("munic", "cep", "schools","health_region","amazon",
    "semiarid", "biomes", "conservation_units", "disaster_risk_area", 
    "indigenous_land", "urban_area", "metro_area", "urban_concentrations",
    "pop_arrangements", "health_facilities", "neighborhood" 
    )
  if (!level %in% valid_levels) {
    cli::cli_alert_danger(msg$invalid_level)
    cli::cli_alert_info("Valid levels: {.val {valid_levels}}")
    cli::cli_abort(paste0("Invalid level: '", level, "'"))
  }

  # Check if data is climasus_df
  if (inherits(df, "climasus_df") || (is_lazy && !is.null(.lazy_meta(df)))) {

    # Minimum required stage
    required_stage <- "stand"
    current_stage  <- sus_meta(df, "stage")

    if (!is_stage_at_least(current_stage, required_stage)) {

      msg_error <- list(
        en = paste0(
          "Data must be standardized before spatial aggregation\n",
          "Current stage: ", current_stage %||% "unknown", "\n",
          "Required stage: ", required_stage, "\n\n",
          "Please run:\n",
          "  df <- sus_data_standardize(df)"
        ),
        pt = paste0(
          "Dados devem ser padronizados antes de agregar espacialmente.\n",
          "Estagio atual: ", current_stage %||% "desconhecido", "\n",
          "Estagio requerido: ", required_stage, "\n\n",
          "Por favor, execute:\n",
          "  df <- sus_data_standardize(df)"
        ),
        es = paste0(
          "Los datos deben estar estandarizados antes de agregar espacialmente.\n",
          "Etapa actual: ", current_stage %||% "desconocida", "\n",
          "Etapa requerida: ", required_stage, "\n\n",
          "Por favor, ejecute:\n",
          "  df <- sus_data_standardize(df)"
        )
      )

      cli::cli_abort(msg_error[[lang]] %||% msg_error[["en"]])
    }

    # Stage validated
    if (verbose) {
      msg_stage_ok <- list(
        en = "Data stage validated",
        pt = "Estagio de dados validado",
        es = "Etapa de datos validada"
      )

      cli::cli_alert_success(msg_stage_ok[[lang]] %||% msg_stage_ok[["en"]])
    }

    # Update metadata
    df <- sus_meta(df, stage = "spatial", type = level)
  } else {
    
    # NOT climasus_df - ABORT execution
    msg_error <- list(
        en = c(
          "{.red {cli::symbol$cross} Input is not a {.cls climasus_df} object.}",
          "i" = "This function requires data formatted by the {.pkg climasus4r} pipeline.",
          " " = "",
          "Please prepare your data first:",
          "*" = "{.strong 1. Import:} {.code df <- sus_data_import(...)} or {.code sus_data_read(...)}",
          "*" = "{.strong 2. Clean:} {.code df <- sus_data_clean_encoding(df)}",
          "*" = "{.strong 3. Standardize:} {.code df <- sus_data_standardize(df)}",
          "*" = "{.strong 4. Aggregate:} {.code df <- sus_data_aggregate(...)}",
          " " = "",
          "v" = "Tip: If using external data, run {.fn sus_data_standardize} first."
        ),
        pt = c(
          "{.red {cli::symbol$cross} A entrada como nao objeto {.cls climasus_df}.}",
          "i" = "Esta funcao requer dados processados pelo pipeline {.pkg climasus4r}.",
          " " = "",
          "Por favor, prepare seus dados primeiro:",
          "*" = "{.strong 1. Importar:} {.code df <- sus_data_import(...)} ou {.code sus_data_read(...)}",
          "*" = "{.strong 2. Limpar:} {.code df <- sus_data_clean_encoding(df)}",
          "*" = "{.strong 3. Padronizar:} {.code df <- sus_data_standardize(df)}",
          "*" = "{.strong 4. Agregar:} {.code df <- sus_data_aggregate(...)}",
          " " = "",
          "v" = "Dica: Se usar dados externos, execute {.fn sus_data_standardize} primeiro."
        ),
        es = c(
          "{.red {cli::symbol$cross} La entrada no es un objeto {.cls climasus_df}.}",
          "i" = "Esta funcion requiere datos procesados por el pipeline {.pkg climasus4r}.",
          " " = "",
          "Por favor, prepare sus datos primero:",
          "*" = "{.strong 1. Importar:} {.code df <- sus_data_import(...)} o {.code sus_data_read(...)}",
          "*" = "{.strong 2. Limpiar:} {.code df <- sus_data_clean_encoding(df)}",
          "*" = "{.strong 3. Estandarizar:} {.code df <- sus_data_standardize(df)}",
          "*" = "{.strong 4. Agregar:} {.code df <- sus_data_aggregate(...)}",
          " " = "",
          "v" = "Consejo: Si usa datos externos, ejecute {.fn sus_data_standardize} primero."
        )
      )
    
    cli::cli_abort(msg_error[[lang]])
  }

  system <- sus_meta(df, "system")
  original_meta <- attr(df, "sus_meta")

  # ============================================================================
  # 2. SYSTEM-AWARE VALIDATION (CEP restriction)
  # ============================================================================

  if (level == "cep") {

    # Get unique systems in the data
    systems_in_data <- system
    allowed_systems <- c("SIH", "CNES")

    # Check if any system is allowed (accepts sub-types like "SIH-SP", "CNES-LT")
    if (!any(startsWith(systems_in_data, "SIH") | startsWith(systems_in_data, "CNES"))) {
      cli::cli_abort(msg$cep_restricted)
    }

    if (verbose) {
      cli::cli_alert_info(msg$cep_allowed)
    }
  }

  # ============================================================================
  # 3. AUTOMATIC JOIN COLUMN DETECTION
  # ============================================================================

  if (is.null(join_col)) {
    
    if (verbose) {cli::cli_alert_info(msg$detecting_column)}

    # Define column candidates based on level
    common_cols <- switch(
      level,
      "state" = c("SG_UF", "UF", "UF_ZI", "state_code", "codigo_uf"),
      "cep" = c("cep", "cep_paciente", "codigo_postal", "codigo_postal_paciente", "zip_code", "patient_zip_code"),
      
      # Para 'munic' E TODOS OS OUTROS NiVEIS (schools, amazon, biomes, etc), 
      # procure pelas colunas de municipio.
      c(
        "codigo_municipio_ocorrencia", "codigo_municipio_ocurrencia", "occurrence_municipality_code",
        "codigo_municipio_residencia", "residence_municipality_code",
        "codigo_municipio", "municipality_code",
        "municipio_residencia_paciente_sp", "sp_patient_municipality", "sp_municipio_paciente",
        "codigo_municipio_nascimento", "codigo_municipio_nacimiento", "birth_municipality_code",
        "codigo_municipio_paciente", "patient_municipality_code",
        "uf_municipio_estabelecimento", "facility_uf_municipality", "uf_municipio_establecimiento",
        "CODMUNRES"
      )
    )

    if (level == "munic") {
      #Priority
      existent_cols <- names(df)[names(df) %in% common_cols]

      priority_order <- c(
        "codigo_municipio_ocorrencia",
        "codigo_municipio_ocurrencia",
        "occurrence_municipality_code",

        "codigo_municipio_residencia",
        "residence_municipality_code",

        "codigo_municipio",
        "municipality_code",

        "codigo_municipio_nascimento",
        "codigo_municipio_nacimiento",
        "birth_municipality_code",

        "codigo_municipio_paciente",
        "patient_municipality_code",

        "uf_municipio_estabelecimento",
        "facility_uf_municipality",
        "uf_municipio_establecimiento",

        "CODMUNRES"
      )
      join_col <- priority_order[priority_order %in% existent_cols][1]
    } else {
      # Find first matching column
      join_col <- names(df)[names(df) %in% common_cols][1]
    }

    if (is.na(join_col) || length(join_col) == 0) {
      cli::cli_alert_danger(msg$no_column_found)
      cli::cli_alert_info(paste0(
        msg$expected_columns,
        paste(common_cols, collapse = ", ")
      ))
      cli::cli_abort(paste0(
        "No valid geographic column found for level: ",
        level
      ))
    }

    if (verbose) {
      cli::cli_alert_success(paste0(msg$column_detected, join_col))
    }
  } else {
    # Validate user-provided join_col
    if (!join_col %in% names(df)) {
      cli::cli_abort(paste0(msg$column_not_found, join_col))
    }
  }

  # ============================================================================
  # 4. CODE NORMALIZATION
  # ============================================================================

  if (is_lazy) df <- .collect_for_join(df, join_col, level, cache_dir, use_cache, lang, verbose)

  # Convert join column to character
  df[[join_col]] <- as.character(df[[join_col]])

  # Normalize municipality codes (remove verification digit if 7 digits)
  # if (level == "munic") {
  #   df <- df %>%
  #     dplyr::mutate(
  #       dplyr::across(
  #         dplyr::all_of(join_col),
  #         ~ ifelse(nchar(.x) == 7, substr(.x, 1, 6), .x)
  #       )
  #     )
  # }

  # Normalize CEP (zero-pad to 8 characters)
  if (level == "cep") {
    df[[join_col]] <- stringr::str_pad(df[[join_col]], 8, pad = "0")
  }

  # ============================================================================
  # 5. CACHE SETUP
  # ============================================================================

  if (use_cache) {
    cache_dir <- path.expand(cache_dir)
    if (!fs::dir_exists(cache_dir)) {
      if (verbose) {
        cli::cli_alert_info(paste0(msg$creating_cache, cache_dir))
      }
      fs::dir_create(cache_dir, recursive = TRUE)
    }

    if (verbose) {
      cli::cli_alert_info(msg$cache_enabled)
    }
  }

  # ============================================================================
  # 6. SPATIAL DATA RETRIEVAL
  # ============================================================================

  if (level == "munic") {
    # Use cache-enabled retrieval for polygon-based levels
    spatial_df <- get_spatial_munic_cache(
      level = "munic",
      cache_dir = cache_dir,
      use_cache = use_cache,
      lang = lang,
      verbose = verbose
    )

    # Determine the code column name in spatial data
    code_col_spatial <- switch(
      "munic",
      "munic" = "code_muni"
    )

    # Ensure code column is character
    spatial_df[[code_col_spatial]] <- as.character(spatial_df[[code_col_spatial]])
    # Drop municipalities without geometry here (5,570 rows), not after the join
    # (one geometry per data row)
    spatial_df <- spatial_df[!is.na(sf::st_dimension(sf::st_geometry(spatial_df))), ]
    #Create code_muni with 7 digits for census integration
    spatial_df <- dplyr::mutate(spatial_df, code_muni_7 = code_muni)
    #Convert code_muni to 6 digits
    spatial_df <- dplyr::mutate(spatial_df, code_muni = substr(as.character(code_muni), 1, 6))

    # ============================================================================
    # 7. PERFORM SPATIAL JOIN
    # ============================================================================

    if (verbose) {
      cli::cli_alert_info(msg$joining_data)
    }

    # if (nchar(df[[join_col]][1]) == 6) {
    #   cli::cli_alert_info(
    #     switch(
    #       lang,
    #       "pt" = "Convertendo codigos de municipio (6 to 7 digitos - IBGE)",
    #       "en" = "Converting municipality codes (6 to 7 digits - IBGE)",
    #       "es" = "Convirtiendo codigos municipales (6 to 7 digitos - IBGE)"
    #     )
    #   )

    #   df[[join_col]] <- .convert_muni_6_to_7(
    #     muni_code_6 = df[[join_col]],
    #     spatial_df = spatial_df
    #   )
    # }

    df <- df %>% dplyr::arrange(.data[[join_col]])
    spatial_df <- spatial_df %>% dplyr::arrange(.data[[code_col_spatial]])

    # Perform left join
    result_sf <- .join_munic_geometry(df, spatial_df, join_col, code_col_spatial)

    if (join_col != code_col_spatial) {
      names(result_sf)[names(result_sf) == join_col] <- code_col_spatial
    }

    # Convert to sf object
    result_sf <- result_sf %>% sf::st_as_sf()

  }

  if (level %in% c("cep", "health_facilities", "neighborhood")) {
    # ============================================================================
    # 8. CEP GEOCODING (API-based, no cache)
    # ============================================================================

    if (verbose) {
      cli::cli_alert_info(msg$geocoding_cep)
    }

    # Get unique CEPs
    unique_ceps <- unique(df[[join_col]])

    if (verbose) {
      cli::cli_alert_info(paste0(msg$geocoding_count, length(unique_ceps)))
    }

    # Geocode using geocodebr
    tryCatch(
      {
        geo_points <- geocodebr::busca_por_cep(
          cep = unique_ceps,
          resultado_sf = TRUE,
          verboso = FALSE,
          cache = FALSE
        )
        geo_points$cep <- stringr::str_replace_all(geo_points$cep, "\\D", "")

        df <- df %>% dplyr::arrange(.data[[join_col]])


        # Join geocoded points back to original data
        result_sf <- dplyr::left_join(
          df,
          geo_points,
          by = stats::setNames("cep", join_col),
          relationship = "many-to-many", multiple = "first"
        )

        if (join_col != "cep") {
          names(result_sf)[names(result_sf) == join_col] <- "cep"
        }
        result_sf <- sf::st_as_sf(result_sf)
      },
      error = function(e) {
        cli::cli_abort(paste0(msg$geocoding_error, e$message))
      }
    )
  }

  # ============================================================================
  # 9. CHECK OTHER LEVEL 
  # ============================================================================
  
  if (!level %in% c("munic", "cep")) {
  # Use cache-enabled retrieval for polygon-based levels
    spatial_df <- get_spatial_munic_cache(
      level = "munic",
      cache_dir = cache_dir,
      use_cache = use_cache,
      lang = lang,
      verbose = verbose
    )

    # Determine the code column name in spatial data
    code_col_spatial <- switch(
      "munic",
      "munic" = "code_muni"
    )

    # Ensure code column is character
    spatial_df[[code_col_spatial]] <- as.character(spatial_df[[code_col_spatial]])
    spatial_df <- dplyr::mutate(spatial_df, code_muni = substr(as.character(code_muni), 1, 6))

    # ============================================================================
    # 7. PERFORM SPATIAL JOIN
    # ============================================================================

    if (verbose) {cli::cli_alert_info(msg$joining_data)}

    # if (nchar(df[[join_col]][1]) == 6) {
    #   cli::cli_alert_info(
    #     switch(
    #       lang,
    #       "pt" = "Convertendo codigos de municipio (6 to 7 digitos - IBGE)",
    #       "en" = "Converting municipality codes (6 to 7 digits - IBGE)",
    #       "es" = "Convirtiendo codigos municipales (6 to 7 digitos - IBGE)"
    #     )
    #   )

    #   df[[join_col]] <- .convert_muni_6_to_7(
    #     muni_code_6 = df[[join_col]],
    #     spatial_df = spatial_df
    #   )
    # }

    df <- df %>% dplyr::arrange(.data[[join_col]])
    spatial_df <- spatial_df %>% dplyr::arrange(.data[[code_col_spatial]])

    # Perform left join
    result_sf <- .join_munic_geometry(df, spatial_df, join_col, code_col_spatial)

    if (join_col != code_col_spatial) {
      names(result_sf)[names(result_sf) == join_col] <- code_col_spatial
    }

  }
  
 # ============================================================================
  # 9. CHECK OTHER LEVEL
  # ============================================================================

  if (level == "schools") { 

    spatial_var <- get_spatial_data_with_cache(
      level = "schools", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    
    # Previne geom.x/geom.y
    df_temp <- sf::st_drop_geometry(result_sf) %>% dplyr::select(-dplyr::any_of(c("geom", "geometry")))

    result_sf <- dplyr::inner_join(
      spatial_var, # Spatial sempre na esquerda
      df_temp,
      by = c("name_muni", "abbrev_state"),
      relationship = "many-to-many"
     )
  }

  if (level == "health_region") {
     
    spatial_var <- get_spatial_data_with_cache(
      level = "health_region", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var <- sf::st_as_sf(spatial_var)
    spatial_var <- sf::st_make_valid(spatial_var)
    
    # these layers have no municipality code: place each municipality by its centroid
    result_sf <- .join_layer_by_centroid(result_sf, spatial_var, cache_dir, use_cache, lang, verbose)
  }

  if (level == "amazon") {
     
    spatial_var <- get_spatial_data_with_cache(
      level = "amazon", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var <- sf::st_as_sf(spatial_var)
    spatial_var <- sf::st_make_valid(spatial_var)

    # these layers have no municipality code: place each municipality by its centroid
    result_sf <- .join_layer_by_centroid(result_sf, spatial_var, cache_dir, use_cache, lang, verbose)
  }

  if (level == "semiarid") {
     
    spatial_var <- get_spatial_data_with_cache(
      level = "semiarid", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var <- sf::st_as_sf(spatial_var)
    spatial_var <- sf::st_make_valid(spatial_var)
    spatial_var$name_muni <- NULL
    spatial_var$code_state <- NULL
    
    # Ajuste de 7 para 6 digitos do IBGE
    spatial_var$code_muni <- substr(as.character(spatial_var$code_muni), 1, 6)
    result_sf$code_muni <- as.character(result_sf$code_muni)
    
    df_temp <- sf::st_drop_geometry(result_sf) %>% dplyr::select(-dplyr::any_of(c("geom", "geometry")))
    result_sf <- dplyr::inner_join(
      spatial_var, df_temp, by = c("code_muni", "abbrev_state"), relationship = "many-to-many"
     )
  }

  if (level == "biomes") { 

    spatial_var <- get_spatial_data_with_cache(
      level = "biomes", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var <- sf::st_as_sf(spatial_var)
    spatial_var <- sf::st_make_valid(spatial_var)

    # these layers have no municipality code: place each municipality by its centroid
    result_sf <- .join_layer_by_centroid(result_sf, spatial_var, cache_dir, use_cache, lang, verbose)
  }

  if (level == "conservation_units") { 

    spatial_var <- get_spatial_data_with_cache(
      level = "conservation_units", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var$date <- NULL
    spatial_var <- sf::st_as_sf(spatial_var)
    spatial_var <- sf::st_make_valid(spatial_var)
    # these layers have no municipality code: place each municipality by its centroid
    result_sf <- .join_layer_by_centroid(result_sf, spatial_var, cache_dir, use_cache, lang, verbose)
  }

  if (level == "disaster_risk_area") { 

    spatial_var <- get_spatial_data_with_cache(
      level = "disaster_risk_area", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var <- sf::st_make_valid(spatial_var)
    spatial_var$name_muni <- NULL
    
    spatial_var$code_muni <- substr(as.character(spatial_var$code_muni), 1, 6)
    result_sf$code_muni <- as.character(result_sf$code_muni)
    
    df_temp <- sf::st_drop_geometry(result_sf) %>% dplyr::select(-dplyr::any_of(c("geom", "geometry", "code_state")))

    result_sf <- dplyr::inner_join(
      spatial_var, df_temp, by = c("code_muni", "abbrev_state"), relationship = "many-to-many"
     )
  }

  if (level == "indigenous_land") { 

    spatial_var <- get_spatial_data_with_cache(
      level = "indigenous_land", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var$date <- NULL
    spatial_var <- sf::st_make_valid(spatial_var)
    df_temp <- sf::st_drop_geometry(result_sf) %>% dplyr::select(-dplyr::any_of(c("geom", "geometry", "code_state")))
    
    result_sf <- dplyr::inner_join(
      spatial_var, df_temp, by = c("name_muni", "abbrev_state"), relationship = "many-to-many"
     )
  }

  if (level == "urban_area") {
     
    spatial_var <- get_spatial_data_with_cache(
      level = "urban_area", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var$name_muni <- NULL
    spatial_var$code_state <- NULL
    spatial_var$name_state <- NULL
    
    spatial_var$code_muni <- substr(as.character(spatial_var$code_muni), 1, 6)
    result_sf$code_muni <- as.character(result_sf$code_muni)
    
    df_temp <- sf::st_drop_geometry(result_sf) %>% dplyr::select(-dplyr::any_of(c("geom", "geometry")))

    result_sf <- dplyr::inner_join(
      spatial_var, df_temp, by = c("code_muni", "abbrev_state"), relationship = "many-to-many"
     )
  }

  if (level == "metro_area") {
     
    spatial_var <- get_spatial_data_with_cache(
      level = "metro_area", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var$name_muni <- NULL
    spatial_var$code_state <- NULL
    
    spatial_var$code_muni <- substr(as.character(spatial_var$code_muni), 1, 6)
    result_sf$code_muni <- as.character(result_sf$code_muni)
    
    df_temp <- sf::st_drop_geometry(result_sf) %>% dplyr::select(-dplyr::any_of(c("geom", "geometry")))

    result_sf <- dplyr::inner_join(
      spatial_var, df_temp, by = c("code_muni", "abbrev_state"), relationship = "many-to-many"
     )
  }

  if (level == "urban_concentrations") {
     
    spatial_var <- get_spatial_data_with_cache(
      level = "urban_concentrations", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var <- sf::st_make_valid(spatial_var)
    spatial_var$name_muni <- NULL
    spatial_var$code_state <- NULL
    spatial_var$name_state <- NULL
    
    spatial_var$code_muni <- substr(as.character(spatial_var$code_muni), 1, 6)
    result_sf$code_muni <- as.character(result_sf$code_muni)
    
    df_temp <- sf::st_drop_geometry(result_sf) %>% dplyr::select(-dplyr::any_of(c("geom", "geometry")))

    result_sf <- dplyr::inner_join(
      spatial_var, df_temp, by = c("code_muni", "abbrev_state"), relationship = "many-to-many"
     )
  }

  if (level == "pop_arrangements") {
     
    spatial_var <- get_spatial_data_with_cache(
      level = "pop_arrangements", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var$name_muni <- NULL
    spatial_var$code_state <- NULL
    spatial_var$name_state <- NULL
    
    spatial_var$code_muni <- substr(as.character(spatial_var$code_muni), 1, 6)
    result_sf$code_muni <- as.character(result_sf$code_muni)
    
    df_temp <- sf::st_drop_geometry(result_sf) %>% dplyr::select(-dplyr::any_of(c("geom", "geometry")))
    
    result_sf <- dplyr::inner_join(
      spatial_var, df_temp, by = c("code_muni", "abbrev_state"), relationship = "many-to-many"
     )
  }
  
  if (level == "health_facilities" && !startsWith(system %||% "", "CNES")) {
    if (verbose) {cli::cli_abort("The level {.val health_facilities} is only available for the {.code CNES} system.")}
  }
  if (level == "health_facilities") {
    spatial_var <- get_spatial_data_with_cache(
      level = "health_facilities", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    
    df_temp <- sf::st_drop_geometry(df) %>% dplyr::select(-dplyr::any_of(c("geom", "geometry")))
    
    result_sf <- dplyr::inner_join(
      spatial_var, df_temp, by = stats::setNames("code_cnes", "cnes"), relationship = "many-to-many"
    )
  }

  if (level == "neighborhood" &&
      !startsWith(system %||% "", "CNES") &&
      !startsWith(system %||% "", "SIH")) {
    if (verbose) {cli::cli_abort("The level {.val neighborhood} is only available for the {.code CNES} or {.code SIH} system.")}
  }
  if (level == "neighborhood") { 

    spatial_var <- get_spatial_data_with_cache(
      level = "neighborhood", cache_dir = cache_dir, use_cache = use_cache, lang = lang, verbose = verbose
    )
    spatial_var <- sf::st_make_valid(spatial_var)

    # Join espacial nativo (assumindo que result_sf ja possui os pontos geocodificados dos CEPs)
    result_sf <- sf::st_join(result_sf, spatial_var)
  }

  # ============================================================================
  # 10. FINAL VALIDATION AND SUCCESS MESSAGE
  # ============================================================================

  if (!inherits(result_sf, "sf")) {
    result_sf <- result_sf %>% sf::st_as_sf()
  }
  # Remove rows with missing geometries
  #result_sf <- result_sf %>% dplyr::filter(!is.na(sf::st_dimension(.data$geom)))

  # layers joined on the left return a plain sf, without sus_meta
  time_unit <- attr(result_sf, "sus_meta")$temporal$resolution
  if(is.null(time_unit)){time_unit <- "day"}

  if (!inherits(result_sf, "climasus_df")) {
    # Create new climasus_df
    meta <- list(
      system = system,
      stage = "spatial",
      type = level,
      spatial = inherits(result_sf, "sf"),
      temporal = list(
        start = min(result_sf$date),
        end = max(result_sf$date)
      ),
      created = Sys.time(),
      modified = Sys.time(),
      history = sprintf(
        "[%s] Spatial Data Aggregation",
        format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      ),
      user = list()
    )

    base_classes <- setdiff(class(result_sf), "climasus_df")
    result_sf <- structure(
      result_sf,
      sus_meta = meta,
      class = c("climasus_df", base_classes)
    )
  } else { 
    result_sf <- sus_meta(
    result_sf,
    system = system,  # Preserve original system
    stage = "spatial",
    type = level,
    spatial = TRUE
  )
    # after the flag: adding history validates it against the geometry
    result_sf <- sus_meta(result_sf, add_history = "Spatial Data aggregated")
  }

  # same return type for every level
  if (sf_object) {
    result_sf <- sf::st_as_sf(result_sf)
  } else {
    class(result_sf) <- setdiff(class(result_sf), "sf")
  }

  if (verbose) {
    cli::cli_alert_success(msg$join_success)
    cli::cli_alert_info(paste0(msg$final_rows, nrow(result_sf)))
  }
  
  return(result_sf)
}


# ============================================================================
# HELPER FUNCTIONS
# ============================================================================


#' Inner join of data rows with the municipality layer
#'
#' Same result as `dplyr::inner_join(df, spatial_df)`, but the bounding box is
#' computed over the municipalities found, not over one polygon per data row
#' (17 of 21 seconds with 2 million rows).
#' @keywords internal
#' @noRd
.join_munic_geometry <- function(df, spatial_df, join_col, code_col) {
  by <- stats::setNames(code_col, join_col)
  if (!inherits(spatial_df, "sf") || anyDuplicated(spatial_df[[code_col]])) {
    return(dplyr::inner_join(df, spatial_df, by = by))
  }
  geom_col <- attr(spatial_df, "sf_column")
  geom <- sf::st_geometry(spatial_df)
  out <- dplyr::inner_join(df, sf::st_drop_geometry(spatial_df), by = by)
  if (geom_col %in% names(out)) return(dplyr::inner_join(df, spatial_df, by = by))
  idx <- match(out[[join_col]], spatial_df[[code_col]])
  full <- unclass(geom)[idx]
  attributes(full) <- attributes(geom)[setdiff(names(attributes(geom)), c("names", "bbox"))]
  attr(full, "bbox") <- sf::st_bbox(geom[unique(idx)])
  out[[geom_col]] <- full
  out
}

#' Add the polygon of a layer (biome, health region, ...) to each data row
#'
#' Each municipality gets the layer polygon that contains its centroid.
#' @keywords internal
#' @noRd
.join_layer_by_centroid <- function(result_sf, layer, cache_dir, use_cache, lang, verbose) {
  layer$.layer_id <- seq_len(nrow(layer))
  centroids <- get_spatial_munic_centroids_cache(cache_dir, use_cache, lang, verbose)
  centroids <- centroids[centroids$code_muni %in% result_sf$code_muni, "code_muni"]
  centroids <- sf::st_transform(centroids, sf::st_crs(layer))
  places <- suppressMessages(sf::st_join(centroids, layer[".layer_id"], left = FALSE)) |>
    sf::st_drop_geometry() |>
    dplyr::distinct(.data$code_muni, .keep_all = TRUE)
  rows <- dplyr::as_tibble(result_sf) |>
    dplyr::select(-dplyr::any_of(c("geom", "geometry"))) |>
    dplyr::inner_join(places, by = "code_muni")
  attr(rows, "sus_meta") <- NULL
  out <- .join_munic_geometry(rows, layer, ".layer_id", ".layer_id")
  out$.layer_id <- NULL
  sf::st_as_sf(out)
}

#' Load a lazy table for the spatial join, bringing only rows that can match
#'
#' The result has one geometry per row, so it must end up in memory. Rows
#' without a known municipality would be dropped by the join: they are filtered
#' by Arrow/DuckDB, before loading.
#' @keywords internal
#' @noRd
.collect_for_join <- function(df, join_col, level, cache_dir, use_cache, lang, verbose) {
  meta <- .lazy_meta(df)
  if (level != "cep") {
    munis <- get_spatial_munic_cache(
      level = "munic", cache_dir = path.expand(cache_dir), use_cache = use_cache,
      lang = lang, verbose = FALSE
    )
    codes <- unique(substr(as.character(munis$code_muni), 1L, 6L))
    df <- dplyr::filter(df, as.character(.data[[join_col]]) %in% !!codes)
  }
  n <- as.numeric(dplyr::collect(dplyr::summarise(dplyr::ungroup(df), n = dplyr::n()))$n)
  if (n == 0) cli::cli_abort("Input 'df' is empty (0 rows).")
  if (verbose && n > 1e6) {
    n_txt <- format(n, big.mark = ",", scientific = FALSE)
    cli::cli_alert_warning(switch(lang,
      en = "{n_txt} rows will be loaded with their geometry. Running sus_data_aggregate() first is much lighter.",
      es = "Se cargaran {n_txt} filas con su geometria. Ejecutar sus_data_aggregate() antes es mucho mas liviano.",
      "{n_txt} linhas serao carregadas com a geometria. Rodar sus_data_aggregate() antes e bem mais leve."))
  }
  # collect() on a climasus_dataset resets the stage to "import": keep ours
  out <- dplyr::as_tibble(dplyr::collect(df))
  attr(out, "sus_meta") <- NULL
  new_climasus_df(out, utils::modifyList(meta, list(backend = "tibble")))
}

#' Cache municipality centroids (point sf) for spatial joins.
#' Computed once from the polygon cache; stored as GeoParquet or GPKG.
#' @keywords internal
#' @noRd
get_spatial_munic_centroids_cache <- function(cache_dir, use_cache, lang, verbose) {
  # the layer has 7-digit numeric codes; the joined data uses 6-digit text
  as_code6 <- function(x) {
    x$code_muni <- substr(as.character(x$code_muni), 1L, 6L)
    x
  }
  use_sfarrow <- requireNamespace("sfarrow", quietly = TRUE)
  centroid_file <- file.path(
    cache_dir,
    if (use_sfarrow) "munic_centroids_.parquet" else "munic_centroids_.gpkg"
  )

  if (use_cache && file.exists(centroid_file)) {
    result <- tryCatch({
      if (use_sfarrow) sfarrow::st_read_parquet(centroid_file)
      else             sf::st_as_sf(sf::st_read(centroid_file, quiet = TRUE))
    }, error = function(e) NULL)
    if (!is.null(result)) return(as_code6(result))
  }

  munic_poly <- get_spatial_munic_cache("munic", cache_dir, use_cache, lang, verbose)
  munic_centroids <- suppressWarnings(
    sf::st_centroid(sf::st_make_valid(sf::st_transform(munic_poly, crs = 4326)))
  )

  if (use_cache) {
    tryCatch({
      if (use_sfarrow) sfarrow::st_write_parquet(obj = munic_centroids, dsn = centroid_file)
      else             sf::st_write(munic_centroids, centroid_file, driver = "GPKG",
                                    quiet = TRUE, delete_dsn = TRUE)
    }, error = function(e) NULL)
  }
  as_code6(munic_centroids)
}



#' Get Spatial Municipality Data with Caching
#'
#' Retrieves spatial data from IBGE with intelligent caching to improve performance.
#' Spatial data is cached as Parquet files for fast reloading.
#'
#' @param level Geographic level ("munic")
#' @param cache_dir Cache directory path
#' @param use_cache Whether to use cache
#' @param lang Language for messages
#' @param verbose Print messages
#'
#' @return sf object with spatial data
#' @keywords internal
#' @noRd
get_spatial_munic_cache <- function(
  level = "munic",
  cache_dir,
  use_cache,
  lang,
  verbose
) {
  msg <- get_spatial_messages(lang)
  cache_dir <- path.expand(cache_dir)
  fs::dir_create(cache_dir, recurse = TRUE)

  if ((requireNamespace("sfarrow", quietly = TRUE))) {
  # Define cache file name
  cache_file <- file.path(
    cache_dir,
    paste0(level, "_", ".parquet")
  )
  } else { 
  # Define cache file name
  cache_file <- file.path(
    cache_dir,
    paste0(level, "_", ".gpkg")
  )
  }

  # Try to load from cache
  if (use_cache && file.exists(cache_file)) {
    if (verbose) {
      cli::cli_alert_success(paste0(msg$loading_cache, basename(cache_file)))
    }

    tryCatch(
      {
        if ((requireNamespace("sfarrow", quietly = TRUE))) { 
          spatial_df <- sfarrow::st_read_parquet(cache_file)
        } else { 
          spatial_df <- sf::st_read(cache_file)
          spatial_df <- sf::st_as_sf(spatial_df)
        }
        return(spatial_df)
      },
      error = function(e) {
        if (verbose) {
          cli::cli_alert_warning(msg$cache_error)
        }
      }
    )
  }

  # Download from IBGE
  if (verbose) {
    cli::cli_alert_info(msg$downloading_data)
  }

  spatial_df <- switch(
    level,
    # geobr >= 2.0.1 made `year` a required first argument with no default (it defaulted to
    # 2010 in 1.9.1, which is what climasus4r was built against) — pin it explicitly so a
    # fresh geobr install (e.g. CI runners with no version pin) doesn't abort with
    # "argument \"year\" is missing, with no default"
    "munic" = geobr::read_municipality(
      year = 2010,
      code_muni = "all",
      simplified = TRUE,
      showProgress = verbose
    )
  )

  # Save to cache
  if (use_cache) {
    if (verbose) {
      cli::cli_alert_info(msg$saving_cache)
    }

    tryCatch(
      { 
        if ((requireNamespace("sfarrow", quietly = TRUE))) { 
          sfarrow::st_write_parquet(obj = spatial_df, dsn = cache_file)
        } else {
          sf::st_write(spatial_df, cache_file, driver = "GPKG", quiet = TRUE, delete_dsn = TRUE, append = TRUE)
         }
        if (verbose) {
          cli::cli_alert_success(msg$cache_saved)
        }
      },
      error = function(e) {
        if (verbose) {
          cli::cli_alert_warning(paste0(msg$cache_save_error, e$message))
        }
      }
    )
  }

  return(spatial_df)
}



#' Get Spatial Data with Caching
#'
#' Retrieves spatial data from IBGE with intelligent caching to improve performance.
#' Spatial data is cached as Parquet files for fast reloading.
#'
#' @param level Geographic level ("munic")
#' @param cache_dir Cache directory path
#' @param use_cache Whether to use cache
#' @param lang Language for messages
#' @param verbose Print messages
#'
#' @return sf object with spatial data
#' @keywords internal
#' @noRd
get_spatial_data_with_cache <- function(
  level,
  year,
  cache_dir,
  use_cache,
  lang,
  verbose
) {
  msg <- get_spatial_messages(lang)
  cache_dir <- path.expand(cache_dir)
  fs::dir_create(cache_dir, recurse = TRUE)

  if ((requireNamespace("sfarrow", quietly = TRUE))) {
  # Define cache file name
  cache_file <- file.path(
    cache_dir,
    paste0(level, "_", ".parquet")
  )
  } else { 
  # Define cache file name
  cache_file <- file.path(
    cache_dir,
    paste0(level, "_", ".gpkg")
  )
  }

  # Try to load from cache
  if (use_cache && file.exists(cache_file)) {
    if (verbose) {
      cli::cli_alert_success(paste0(msg$loading_cache, basename(cache_file)))
    }

    tryCatch(
      {
        if ((requireNamespace("sfarrow", quietly = TRUE))) { 
          spatial_df <- sfarrow::st_read_parquet(cache_file)
        } else { 
          spatial_df <- sf::st_read(cache_file)
          spatial_df <- sf::st_as_sf(spatial_df)
        }
        return(spatial_df)
      },
      error = function(e) {
        if (verbose) {
          cli::cli_alert_warning(msg$cache_error)
        }
      }
    )
  }

  # Download from IBGE
  if (verbose) {
    cli::cli_alert_info(msg$downloading_data)
  }

  spatial_df <- tryCatch(
    switch(
      level,
       "state" = geobr::read_state(
        simplified   = TRUE,
        cache        = FALSE,
        showProgress = verbose
      ),
    "schools" = geobr::read_schools(
      cache = FALSE,
      showProgress = verbose
    ),
    "health_facilities" = geobr::read_health_facilities(
      date = 202303,
      showProgress = verbose,
      cache = FALSE
    ),
    "health_region" = geobr::read_health_region(
      showProgress = verbose,
      cache = FALSE
    ),
    "amazon" = geobr::read_amazon(
      showProgress = verbose,
      cache = FALSE
    ),
    "semiarid" = geobr::read_semiarid(
      showProgress = verbose,
      cache = FALSE
    ),
    "biomes" = geobr::read_biomes(
      showProgress = verbose,
      cache = FALSE
    ),
    "conservation_units" = geobr::read_conservation_units(
      date = 201909,
      showProgress = verbose,
      cache = FALSE
    ),
    "disaster_risk_area" = geobr::read_disaster_risk_area(
      showProgress = verbose,
      cache = FALSE
    ),
    "indigenous_land" = geobr::read_indigenous_land(
      date= 201907,
      showProgress = verbose,
      cache = FALSE
    ),
    "neighborhood" = geobr::read_neighborhood(
      showProgress = verbose,
      cache = FALSE
    ),
    "urban_area" = geobr::read_urban_area(
      showProgress = verbose,
      cache = FALSE
    ),
    "metro_area" = geobr::read_metro_area(
      showProgress = verbose,
      cache = FALSE
    ),
    "urban_concentrations" = geobr::read_urban_concentrations(
      showProgress = verbose,
      cache = FALSE
    ),
    "pop_arrangements" = geobr::read_pop_arrangements(
      showProgress = verbose,
      cache = FALSE
    )
    ),
    error = function(e) {
      cli::cli_abort(c(
        "Failed to download {.val {level}} boundaries from {.pkg geobr}: {conditionMessage(e)}",
        "i" = "This usually means no internet access, a blocked connection to GitHub/IPEA, or a corrupted geobr cache.",
        "i" = "Try clearing the geobr cache directory (see {.fun geobr::list_geobr}) and re-running with a working internet connection."
      ), call = NULL)
    }
  )

  # Save to cache
  if (use_cache) {
    if (verbose) {
      cli::cli_alert_info(msg$saving_cache)
    }

    tryCatch(
      { 
        if ((requireNamespace("sfarrow", quietly = TRUE))) { 
         suppressWarnings(sfarrow::st_write_parquet(obj = spatial_df, dsn = cache_file))
        } else {
          sf::st_write(spatial_df, cache_file, driver = "GPKG", quiet = TRUE, delete_dsn = TRUE, append = TRUE)
         }
        if (verbose) {
          cli::cli_alert_success(msg$cache_saved)
        }
      },
      error = function(e) {
        if (verbose) {
          cli::cli_alert_warning(paste0(msg$cache_save_error, e$message))
        }
      }
    )
  }

  return(spatial_df)
}

#' Get Multilingual Messages for Spatial Operations
#'
#' Returns user interface messages in the specified language for spatial join operations.
#'
#' @param lang Character. Language code: "en", "pt", "es"
#'
#' @return List of translated UI messages
#' @keywords internal
#' @noRd
get_spatial_messages <- function(lang) {
  messages <- list(
    en = list(
      title = "climasus4r - Spatial Data Join",
      invalid_level = "Invalid geographic level specified.",
      valid_levels = "Valid levels are: 'state', 'munic', 'census', 'cep'.",
      system_column_missing = "Column 'system' not found in data. Please run detect_health_system() first.",
      cep_restricted = "Level 'cep' is only available for SIH and CNES systems.",
      cep_allowed = "CEP geocoding is available for this system.",
      detecting_column = "Auto-detecting geographic column...",
      no_column_found = "No valid geographic column found for the selected level.",
      expected_columns = "Expected columns: ",
      column_detected = "Geographic column detected: ",
      column_not_found = "Column not found in data frame: ",
      creating_cache = "Creating cache directory: ",
      cache_enabled = "Cache: ENABLED",
      loading_cache = "Loading from cache: ",
      cache_error = "Cache loading failed. Downloading fresh data...",
      downloading_data = "Downloading spatial data from IBGE...",
      saving_cache = "Saving to cache...",
      cache_saved = "Spatial data cached successfully.",
      cache_save_error = "Failed to save cache: ",
      joining_data = "Performing spatial join...",
      rows_removed = "Removed rows with missing geometries: ",
      geocoding_cep = "Geocoding postal codes (CEP)...",
      geocoding_count = "Geocoding unique CEPs: ",
      geocoding_error = "Geocoding failed: ",
      join_success = "Spatial join completed successfully!",
      final_rows = "Final dataset rows: "
    ),
    pt = list(
      title = "climasus4r - Jun\u00E7\u00E3o Espacial de Dados",
      invalid_level = "Nivel geografico invalido especificado.",
      valid_levels = "Niveis validos sao: 'state', 'munic', 'census', 'cep'.",
      system_column_missing = "Coluna 'system' nao encontrada nos dados. Execute detect_health_system() primeiro.",
      cep_restricted = "Nivel 'cep' disponivel apenas para os sistemas SIH e CNES.",
      cep_allowed = "Geocodificacao de CEP disponivel para este sistema.",
      detecting_column = "Auto-detectando coluna geografica...",
      no_column_found = "Nenhuma coluna geografica valida encontrada para o nivel selecionado.",
      expected_columns = "Colunas esperadas: ",
      column_detected = "Coluna geografica detectada: ",
      column_not_found = "Coluna nao encontrada no data frame: ",
      creating_cache = "Criando diretorio de cache: ",
      cache_enabled = "Cache: ATIVADO",
      loading_cache = "Carregando do cache: ",
      cache_error = "Falha ao carregar cache. Baixando dados novos...",
      downloading_data = "Baixando dados espaciais do IBGE...",
      saving_cache = "Salvando no cache...",
      cache_saved = "Dados espaciais armazenados em cache com sucesso.",
      cache_save_error = "Falha ao salvar cache: ",
      joining_data = "Realizando juncao espacial...",
      rows_removed = "Linhas removidas com geometrias faltantes: ",
      geocoding_cep = "Geocodificando codigos postais (CEP)...",
      geocoding_count = "Geocodificando CEPs unicos: ",
      geocoding_error = "Geocodificacao falhou: ",
      join_success = "Juncao espacial concluida com sucesso!",
      final_rows = "Linhas no dataset final: "
    ),
    es = list(
      title = "climasus4r - Uni\u00F3n Espacial de Datos",
      invalid_level = "Nivel geografico invalido especificado.",
      valid_levels = "Niveles validos son: 'state', 'munic', 'census', 'cep'.",
      system_column_missing = "Columna 'system' no encontrada en los datos. Ejecute detect_health_system() primero.",
      cep_restricted = "Nivel 'cep' disponible solo para los sistemas SIH y CNES.",
      cep_allowed = "Geocodificacion de CEP disponible para este sistema.",
      detecting_column = "Auto-detectando columna geografica...",
      no_column_found = "Ninguna columna geografica valida encontrada para el nivel seleccionado.",
      expected_columns = "Columnas esperadas: ",
      column_detected = "Columna geografica detectada: ",
      column_not_found = "Columna no encontrada en el data frame: ",
      creating_cache = "Creando directorio de cache: ",
      cache_enabled = "Cache: ACTIVADO",
      loading_cache = "Cargando desde cache: ",
      cache_error = "Fallo al cargar cache. Descargando datos nuevos...",
      downloading_data = "Descargando datos espaciales del IBGE...",
      saving_cache = "Guardando en cache...",
      cache_saved = "Datos espaciales almacenados en cache con exito.",
      cache_save_error = "Fallo al guardar cache: ",
      joining_data = "Realizando union espacial...",
      rows_removed = "Filas eliminadas con geometrias faltantes: ",
      geocoding_cep = "Geocodificando codigos postales (CEP)...",
      geocoding_count = "Geocodificando CEPs unicos: ",
      geocoding_error = "Geocodificacion fallo: ",
      join_success = "Union espacial completada con exito!",
      final_rows = "Filas en el dataset final: "
    )
  )

  return(messages[[lang]])
}

#' Get Multilingual Messages for Spatial Operations
#'
#' Returns user interface messages in the specified language for spatial join operations.
#'
#' @param lang Character. Language code: "en", "pt", "es"
#'
#' @return List of translated UI messages
#' @keywords internal
#' @noRd
# .convert_muni_6_to_7 <- function(muni_code_6, spatial_df) {
#   muni_code_6 <- as.character(muni_code_6)

#   spatial_df %>%
#     dplyr::mutate(
#       code_muni_6 = substr(.data$code_muni, 1, 6)
#     ) %>%
#     dplyr::select(.data$code_muni_6, .data$code_muni) %>%
#     dplyr::distinct() %>%
#     dplyr::right_join(
#       data.frame(code_muni_6 = muni_code_6, stringsAsFactors = FALSE),
#       by = "code_muni_6"
#     ) %>%
#     dplyr::pull(.data$code_muni)
# }

# .convert_muni_6_to_7 <- function(muni_code_6, spatial_df) {
#   muni_code_6 <- as.character(muni_code_6)

#   lookup <- spatial_df %>%
#     dplyr::transmute(
#       code_muni_6 = substr(.data$code_muni, 1, 6),
#       code_muni_7 = .data$code_muni
#     ) %>%
#     dplyr::distinct()

#   lookup$code_muni_7[match(muni_code_6, lookup$code_muni_6)]
# }