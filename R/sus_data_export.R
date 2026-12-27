#' Export Processed Health Data with Metadata
#'
#' Exports processed health data to a file with optional metadata documentation
#' to ensure reproducibility. Supports multiple file formats optimized for
#' different use cases, including GeoArrow/GeoParquet for spatial data.
#'
#' @param df A data frame, `climasus_df` or `sf` object to export. Lazy
#'   Arrow tables are written to Parquet in chunks, without loading them; the
#'   other formats load the data first.
#' @param file_path Character scalar, output path, e.g. `"output/data.rds"`.
#'   Required. The extension is used to infer `format` when `format = NULL`.
#'   Aborts if the file exists and `overwrite = FALSE`.
#' @param format Character scalar, one of `"rds"`, `"parquet"`, `"csv"`,
#'   `"geoparquet"`, `"shapefile"`, `"gpkg"`, `"geojson"`, or `NULL` (default)
#'   to infer. The spatial formats (`"geoparquet"`, `"shapefile"`, `"gpkg"`,
#'   `"geojson"`) require an `sf` object. Inference: non-spatial data use the
#'   extension (`.rds`, `.csv`, `.parquet`; otherwise `"rds"`); `sf` data map
#'   `.shp`, `.parquet`/`.geoparquet`, `.gpkg`, `.geojson`, `.rds`, `.csv`
#'   (otherwise `"geoparquet"`). Any other value aborts. For `"parquet"` and
#'   `"csv"` with `sf` input the geometry is written as WKT text.
#' @param include_metadata Logical scalar, default `TRUE`. Save a companion
#'   `<file>_metadata.txt` next to the file (readable with
#'   [sus_data_read()] `read_metadata = TRUE`).
#' @param metadata Named list of custom metadata written to the companion file,
#'   or `NULL` (default) to generate basic metadata (source, size, rows,
#'   columns, date, compression, spatial flag). Common fields:
#'   \itemize{
#'     \item `source_system`: Health system (e.g., "SIM-DO")
#'     \item `states`: Vector of state codes
#'     \item `years`: Vector of years
#'     \item `filters_applied`: Description of filters
#'     \item `disease_groups`: Disease groups included
#'     \item `processing_date`: Date of processing
#'     \item `package_version`: climasus4r version
#'     \item `author`: Analyst name
#'     \item `notes`: Additional notes
#'   }
#' @param compress Logical scalar, default `TRUE`. Compress the output: RDS
#'   compression, Parquet `snappy` (otherwise uncompressed). Ignored by other
#'   formats.
#' @param compression_level Integer 1-9, default `6`. Currently **not used** by
#'   the export code (kept for compatibility).
#' @param overwrite Logical scalar, default `FALSE`. If `FALSE`, an existing
#'   file causes an error; if `TRUE` it is replaced.
#' @param lang Character scalar, `"pt"` (default), `"en"` or `"es"`. Language
#'   of messages; other values abort.
#' @param verbose Logical scalar, default `TRUE`. Print the export summary.
#'
#' @return Invisibly, the exported `file_path` (character); when metadata was
#'   written, its path is attached as attribute `"metadata_file"`.
#'
#' @details
#' **File Formats**:
#' \itemize{
#'   \item **RDS** (`.rds`): Native R format. Fast, compressed, preserves all
#'     R object attributes. Best for R-only workflows.
#'   \item **Parquet** (`.parquet`): Columnar format. Excellent
#'     compression, fast reading, language-agnostic. Best for large datasets
#'     and interoperability with Python, Spark, etc.
#'   \item **GeoParquet** (`.geoparquet`, `.parquet` for sf objects): Optimized
#'     columnar format for spatial data. Combines benefits of Parquet with
#'     efficient geometry storage. 50-90% smaller than shapefiles, 10-100x faster.
#'   \item **Shapefile** (`.shp`; `format = "gpkg"` for GeoPackage): Traditional GIS format. Widely supported but
#'     inefficient for large datasets. Multiple files generated (.shp, .shx, .dbf, etc.).
#'   \item **CSV** (`.csv`): Universal text format. Human-readable, compatible
#'     with all software. Best for sharing with non-R users. Larger file size.
#'     Note: Geometries are exported as WKT (Well-Known Text) for spatial data.
#' }
#'
#' **Automatic Format Detection**:
#' If `format = NULL`, the function automatically detects the best format:
#' \itemize{
#'   \item If input is an `sf` object and extension is `.parquet` -> `"geoparquet"`
#'   \item If input is an `sf` object and extension is `.shp` -> `"shapefile"`
#'   \item Otherwise, infers from file extension (see `format`)
#' }
#'
#' **Spatial Data Export**:
#' When exporting `sf` objects (spatial data from `sus_spatial_join()`):
#' \itemize{
#'   \item **Recommended**: Use GeoParquet format for optimal performance
#'   \item GeoParquet preserves CRS, geometry types, and all attributes
#'   \item Compatible with QGIS, Python (geopandas), and other GIS software
#'   \item Significantly faster and smaller than shapefiles
#' }
#'
#' @examples
#' \dontrun{
#' library(climasus4r)
#'
#' # Export regular data frame to RDS
#' sus_data_export(df_final, "output/data.rds")
#'
#' # Export spatial data to GeoParquet (RECOMMENDED)
#' sf_result <- sus_spatial_join(df, level = "munic")
#' sus_data_export(
#'   sf_result,
#'   file_path = "output/spatial_data.geoparquet",
#'   format = "geoparquet"  # Auto-detected if extension is .parquet
#' )
#'
#' # Export spatial data to Shapefile (traditional)
#' sus_data_export(
#'   sf_result,
#'   file_path = "output/spatial_data.shp",
#'   format = "shapefile"
#' )
#'
#' # Export to Arrow with custom metadata
#' sus_data_export(
#'   df_final,
#'   file_path = "output/respiratory_sp_2023.parquet",
#'   format = "parquet",
#'   metadata = list(
#'     source_system = "SIM-DO",
#'     states = "SP",
#'     years = 2023,
#'     disease_groups = "respiratory",
#'     author = "Max Anjos"
#'   )
#' )
#' }
#'
#' @seealso [sus_data_read()], [sus_spatial_join()]
#' @export
#' @importFrom glue glue
sus_data_export <- function(df,
                             file_path,
                             format = NULL,
                             include_metadata = TRUE,
                             metadata = NULL,
                             compress = TRUE,
                             compression_level = 6,
                             overwrite = FALSE,
                             lang = "pt",
                             verbose = TRUE) {
  
  # ========================================================================
  # 1. INPUT VALIDATION
  # ========================================================================
  is_lazy <- !is.data.frame(df) && inherits(df, c(
    "arrow_dplyr_query", "Dataset", "ArrowTabular", "Table", "tbl_lazy", "tbl_sql"
  ))
  if (!is.data.frame(df) && !is_lazy) {
    stop("df must be a data frame, an sf object or a lazy Arrow/DuckDB table")
  }
  
  if (missing(file_path) || is.null(file_path)) {
    stop("file_path must be specified")
  }
  
  if (!lang %in% c("en", "pt", "es")) {
    stop("lang must be one of: 'en', 'pt', 'es'")
  }
  
  # Check if file exists
  if (file.exists(file_path) && !overwrite) {
    stop(paste0("File already exists: ", file_path, ". Set overwrite = TRUE to replace."))
  }
  
  # ========================================================================
  # 2. DETECT IF INPUT IS SPATIAL (sf object)
  # ========================================================================
  
  is_spatial <- inherits(df, "sf")

  # sus_spatial_join() returns a table with one polygon per row, not an `sf`. In a
  # plain table the polygons cannot be stored (and would repeat on every date);
  # the municipality code is enough to map it again
  if (!is_spatial && !is_lazy && !identical(tolower(tools::file_ext(file_path)), "rds")) {
    geom_cols <- names(df)[vapply(df, inherits, logical(1), what = "sfc")]
    if (length(geom_cols)) {
      meta_in <- attr(df, "sus_meta")
      df <- dplyr::as_tibble(df)[setdiff(names(df), geom_cols)]
      attr(df, "sus_meta") <- NULL
      if (!is.null(meta_in)) meta_in$spatial <- FALSE
      if (!is.null(meta_in)) df <- new_climasus_df(df, meta_in)
      if (verbose) cli::cli_alert_info(switch(lang,
        en = "Polygons not saved: the file keeps the municipality code (code_muni).",
        es = "Poligonos no guardados: el archivo mantiene el codigo del municipio (code_muni).",
        "Poligonos nao salvos: o arquivo mantem o codigo do municipio (code_muni)."))
    }
  }
  
  if (is_spatial && verbose) {
    msg <- switch(lang,
      "en" = "Spatial data (sf object) detected",
      "pt" = "Dados espaciais (objeto sf) detectados",
      "es" = "Datos espaciales (objeto sf) detectados"
    )
    cli::cli_alert_info(msg)
  }
  
  # ========================================================================
  # 3. INFER FORMAT FROM EXTENSION AND DATA TYPE
  # ========================================================================
  
  if (is.null(format)) {
    ext <- tolower(tools::file_ext(file_path))
    
    # Auto-detect format based on extension and data type
    if (is_spatial) {
      format <- switch(ext,
        "shp" = "shapefile",
        "parquet" = "geoparquet",
        "geoparquet" = "geoparquet",
        "gpkg" = "gpkg",
        "geojson" = "geojson",
        "rds" = "rds",
        "csv" = "csv",
        "geoparquet"  # default for spatial data
      )
    } else {
      format <- switch(ext,
        "rds" = "rds",
        "parquet" = "parquet",
        "csv" = "csv",
        "rds"  # default for non-spatial data
      )
    }
    
    if (verbose) {
      msg <- switch(lang,
        "en" = paste0("Inferred format from extension: ", format),
        "pt" = paste0("Formato inferido da extensao: ", format),
        "es" = paste0("Formato inferido de la extension: ", format)
      )
      cli::cli_alert_info(msg)
    }
  }
  
  # ========================================================================
  # 4. VALIDATE FORMAT
  # ========================================================================
  
  valid_formats <- c("rds", "parquet", "csv", "geoparquet", "shapefile", "gpkg", "geojson")
  
  if (!format %in% valid_formats) {
    cli::cli_abort(paste0("format must be one of: ", paste(valid_formats, collapse = ", ")))
  }
  
  # Check if spatial format is used for non-spatial data
  if (!is_spatial && format %in% c("geoparquet", "shapefile", "gpkg", "geojson")) {
    cli::cli_abort(paste0("Format '", format, "' can only be used with spatial data (sf objects)"))
  }
  
  # Check if non-spatial format is used for spatial data (warn but allow)
  if (is_spatial && format %in% c("parquet", "csv") && verbose) {
    msg <- switch(lang,
      "en" = "Warning: Exporting spatial data to non-spatial format. Geometries will be converted to WKT. Consider using 'geoparquet' format instead.",
      "pt" = "Aviso: Exportando dados espaciais para formato nao-espacial. Geometrias serao convertidas para WKT. Considere usar formato 'geoparquet'.",
      "es" = "Advertencia: Exportando datos espaciales a formato no espacial. Las geometrias se convertiran a WKT. Considere usar formato 'geoparquet'."
    )
    cli::cli_alert_warning(msg)
  }
  
  # ========================================================================
  # 5. CREATE OUTPUT DIRECTORY
  # ========================================================================
  
  output_dir <- dirname(file_path)
  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
    if (verbose) {
      msg <- switch(lang,
        "en" = paste0("Created output directory: ", output_dir),
        "pt" = paste0("Diretorio de saida criado: ", output_dir),
        "es" = paste0("Directorio de salida creado: ", output_dir)
      )
      cli::cli_alert_info(msg)
    }
  }
  
  # ========================================================================
  # 6. EXPORT DATA
  # ========================================================================
  
  if (verbose) {
    msg <- switch(lang,
      "en" = paste0("Exporting data to ", format, " format..."),
      "pt" = paste0("Exportando dados para formato ", format, "..."),
      "es" = paste0("Exportando datos a formato ", format, "...")
    )
    cli::cli_alert_info(msg)
  }
  
  start_time <- Sys.time()

  # Lazy input: Parquet is written in chunks, never holding the whole table in
  # memory; the other formats need it loaded first
  arrow_input <- is_lazy && inherits(df, c("arrow_dplyr_query", "Dataset", "ArrowTabular", "Table"))
  if (is_lazy && !(arrow_input && format == "parquet")) {
    meta_in <- .lazy_meta(df)
    df <- dplyr::as_tibble(dplyr::collect(df))
    if (!is.null(meta_in)) {
      attr(df, "sus_meta") <- NULL
      df <- new_climasus_df(df, utils::modifyList(meta_in, list(backend = "tibble")))
    }
    is_lazy <- FALSE
  }
  
  # Export based on format
  if (format == "rds") {
    # ======================================================================
    # RDS FORMAT (works for both spatial and non-spatial)
    # ======================================================================
    saveRDS(df, file = file_path, compress = compress, 
            version = 3, ascii = FALSE)
    
  } else if (format == "parquet") {
    # ======================================================================
    # ARROW/PARQUET FORMAT (non-spatial)
    # ======================================================================
    
    # Convert sf to regular data.frame if needed (geometries as WKT)
    if (is_lazy) {
      n_rows <- .write_parquet_lazy(df, file_path, ifelse(compress, "snappy", "uncompressed"))
    } else {
      if (is_spatial) {
        df_export <- df
        df_export$geometry <- sf::st_as_text(df$geometry)
        df_export <- as.data.frame(df_export)
        class(df_export) <- "data.frame"
      } else {
        df_export <- df
      }

      arrow::write_parquet(df_export, sink = file_path, 
                           compression = ifelse(compress, "snappy", "uncompressed"))
    }
    
  } else if (format == "geoparquet") {
    # ======================================================================
    # GEOPARQUET FORMAT (spatial only) ⭐ RECOMMENDED FOR SPATIAL DATA
    # ======================================================================
    if (!is_spatial) {
      cli::cli_abort("GeoParquet format requires spatial data (sf object)")
    }
    sfarrow::st_write_parquet(obj = df, dsn = file_path)
  } else if (format == "shapefile") {
    # ======================================================================
    # SHAPEFILE FORMAT (spatial only, traditional)
    # ======================================================================
    if (!is_spatial) {
      cli::cli_abort("Shapefile format requires spatial data (sf object)")
    }
    
    sf::st_write(df, dsn = file_path, driver = "ESRI Shapefile", 
                 delete_dsn = overwrite, quiet = !verbose)
    
  } else if (format == "gpkg") {
    # ======================================================================
    # GEOPACKAGE FORMAT (spatial only)
    # ======================================================================
    if (!is_spatial) {
      cli::cli_abort("GeoPackage format requires spatial data (sf object)")
    }
    
    sf::st_write(df, dsn = file_path, driver = "GPKG", 
                 delete_dsn = overwrite, quiet = !verbose)
    
  } else if (format == "geojson") {
    # ======================================================================
    # GEOJSON FORMAT (spatial only)
    # ======================================================================
    if (!is_spatial) {
      cli::cli_abort("GeoJSON format requires spatial data (sf object)")
    }
    
    sf::st_write(df, dsn = file_path, driver = "GeoJSON", 
                 delete_dsn = overwrite, quiet = !verbose)
    
  } else if (format == "csv") {
    # ======================================================================
    # CSV FORMAT (works for both, geometries as WKT for spatial)
    # ======================================================================
    if (is_spatial) {
      df_export <- df
      df_export$geometry <- sf::st_as_text(df$geometry)
      df_export <- as.data.frame(df_export)
      class(df_export) <- "data.frame"
    } else {
      df_export <- df
    }
    
    data.table::fwrite(df_export, file = file_path, sep = ",", 
                       na = "", quote = "auto")
  }
  
  end_time <- Sys.time()
  if (!is_lazy) n_rows <- nrow(df)
  export_time <- as.numeric(difftime(end_time, start_time, units = "secs"))
  
  # ========================================================================
  # 7. GET FILE SIZE
  # ========================================================================
  
  # For shapefiles, calculate total size of all associated files
  if (format == "shapefile") {
    base_name <- tools::file_path_sans_ext(file_path)
    shp_files <- list.files(dirname(file_path), 
                            pattern = paste0("^", basename(base_name), "\\."),
                            full.names = TRUE)
    file_size_bytes <- sum(file.info(shp_files)$size, na.rm = TRUE)
  } else {
    file_size_bytes <- file.info(file_path)$size
  }
  
  file_size_mb <- round(file_size_bytes / 1024^2, 2)
  
  # ========================================================================
  # 8. SAVE METADATA
  # ========================================================================
  
  metadata_file <- NULL
  
  if (include_metadata) {
    # Generate metadata if not provided
    if (is.null(metadata)) {
      metadata <- list()
    }
    
    # Add automatic metadata
    metadata$export_date <- as.character(Sys.time())
    metadata$package_version <- tryCatch(
      as.character(utils::packageVersion("climasus4r")),
      error = function(e) "unknown"
    )
    metadata$n_rows <- n_rows
    metadata$n_cols <- length(names(df))
    metadata$column_names <- names(df)
    metadata$file_format <- format
    metadata$file_size_mb <- file_size_mb
    metadata$compressed <- compress
    metadata$is_spatial <- is_spatial
    
    # Add spatial-specific metadata
    if (is_spatial) {
      metadata$geometry_type <- as.character(unique(sf::st_geometry_type(df)))
      metadata$crs <- as.character(sf::st_crs(df)$input)
      metadata$bbox <- as.character(sf::st_bbox(df))
    }
    
    # Save metadata
    metadata_file <- paste0(tools::file_path_sans_ext(file_path), "_metadata.txt")
    
    # Write metadata as formatted text
    meta_lines <- c(
      "=" %s% 70,
      "climasus4r - DATA EXPORT METADATA",
      "=" %s% 70,
      "",
      paste0("Export Date: ", metadata$export_date),
      paste0("Package Version: ", metadata$package_version),
      "",
      "--- DATA INFORMATION ---",
      paste0("Rows: ", format(metadata$n_rows, big.mark = ",")),
      paste0("Columns: ", metadata$n_cols),
      paste0("Spatial Data: ", metadata$is_spatial),
      ""
    )
    
    # Add spatial info
    if (is_spatial) {
      meta_lines <- c(meta_lines,
                     "--- SPATIAL INFORMATION ---",
                     paste0("Geometry Type: ", paste(metadata$geometry_type, collapse = ", ")),
                     paste0("CRS: ", metadata$crs),
                     paste0("Bounding Box: ", paste(metadata$bbox, collapse = ", ")),
                     "")
    }
    
    meta_lines <- c(meta_lines,
                   "--- FILE INFORMATION ---",
                   paste0("Format: ", metadata$file_format),
                   paste0("File Size: ", metadata$file_size_mb, " MB"),
                   paste0("Compressed: ", metadata$compressed),
                   paste0("File Path: ", file_path),
                   "")
    
    # Add custom metadata fields
    custom_fields <- setdiff(names(metadata), 
                             c("export_date", "package_version", "n_rows", 
                               "n_cols", "column_names", "file_format", 
                               "file_size_mb", "compressed", "is_spatial",
                               "geometry_type", "crs", "bbox"))
    
    if (length(custom_fields) > 0) {
      meta_lines <- c(meta_lines, "--- CUSTOM METADATA ---")
      for (field in custom_fields) {
        value <- metadata[[field]]
        if (length(value) > 1) {
          value <- paste(value, collapse = ", ")
        }
        meta_lines <- c(meta_lines, paste0(field, ": ", value))
      }
      meta_lines <- c(meta_lines, "")
    }
    
    # Add column names
    meta_lines <- c(meta_lines,
                   "--- COLUMN NAMES ---",
                   paste(metadata$column_names, collapse = ", "),
                   "",
                   "=" %s% 70)
    
    writeLines(meta_lines, metadata_file)
  }
  
  # ========================================================================
  # 9. SUMMARY MESSAGE
  # ========================================================================
  
  if (verbose) {
    success_msg <- switch(lang,
      "en" = paste0("Successfully exported ", format(n_rows, big.mark = ","),
                   " rows to ", file_path),
      "pt" = paste0("Exportados com sucesso ", format(n_rows, big.mark = ","),
                   " registros para ", file_path),
      "es" = paste0("Exportados exitosamente ", format(n_rows, big.mark = ","),
                   " registros a ", file_path)
    )
    cli::cli_alert_success(success_msg)
    
    size_msg <- switch(lang,
      "en" = paste0("File size: ", file_size_mb, " MB"),
      "pt" = paste0("Tamanho do arquivo: ", file_size_mb, " MB"),
      "es" = paste0("Tamano del archivo: ", file_size_mb, " MB")
    )
    cli::cli_alert_info(size_msg)
    
    time_msg <- switch(lang,
      "en" = paste0("Export time: ", round(export_time, 2), " seconds"),
      "pt" = paste0("Tempo de exportacao: ", round(export_time, 2), " segundos"),
      "es" = paste0("Tiempo de exportacion: ", round(export_time, 2), " segundos")
    )
    cli::cli_alert_info(time_msg)
    
    if (!is.null(metadata_file)) {
      meta_msg <- switch(lang,
        "en" = paste0("Metadata saved to: ", metadata_file),
        "pt" = paste0("Metadados salvos em: ", metadata_file),
        "es" = paste0("Metadatos guardados en: ", metadata_file)
      )
      cli::cli_alert_info(meta_msg)
    }
    
    # Recommendation for spatial data
    if (is_spatial && format != "geoparquet" && verbose) {
      rec_msg <- switch(lang,
        "en" = "Tip: For optimal performance with spatial data, consider using 'geoparquet' format (50-90% smaller, 10-100x faster than shapefiles)",
        "pt" = "Dica: Para melhor desempenho com dados espaciais, considere usar formato 'geoparquet' (50-90% menor, 10-100x mais rapido que shapefiles)",
        "es" = "Consejo: Para un rendimiento optimo con datos espaciales, considere usar formato 'geoparquet' (50-90% mas pequeno, 10-100x mas rapido que shapefiles)"
      )
      cli::cli_alert_info(rec_msg)
    }
  }
  
  # Return file path invisibly
  result <- file_path
  if (!is.null(metadata_file)) {
    attr(result, "metadata_file") <- metadata_file
  }
  
  invisible(result)
}


# ============================================================================
# HELPER FUNCTIONS
# ============================================================================

# String repeat operator
`%s%` <- function(x, n) {
  paste(rep(x, n), collapse = "")
}

#' Write a lazy Arrow table to one Parquet file, in chunks
#'
#' The `climasus_df` attributes travel in the schema, as they do when a
#' `climasus_df` is written, so sus_data_read() gives back the same object.
#' @return Number of rows written.
#' @keywords internal
#' @noRd
.write_parquet_lazy <- function(df, path, compression = "snappy", chunk = 500000L) {
  meta <- .lazy_meta(df)
  bare <- if (inherits(df, "arrow_dplyr_query")) df else dplyr::select(df, dplyr::everything())
  class(bare) <- setdiff(class(bare), "climasus_dataset")
  empty <- dplyr::as_tibble(dplyr::collect(utils::head(bare, 0L)))
  if (!is.null(meta)) empty <- new_climasus_df(empty, utils::modifyList(meta, list(backend = "tibble")))

  reader <- arrow::as_record_batch_reader(bare)
  schema <- reader$schema$WithMetadata(arrow::as_arrow_table(empty)$schema$metadata)
  part <- paste0(path, ".part")
  out  <- arrow::FileOutputStream$create(part)
  writer <- arrow::ParquetFileWriter$create(
    schema, out,
    properties = arrow::ParquetWriterProperties$create(names(schema), compression = compression)
  )
  total <- 0
  held <- list(); n_held <- 0
  flush <- function() {
    if (n_held > 0) writer$WriteTable(do.call(arrow::arrow_table, held), chunk_size = chunk)
    held <<- list(); n_held <<- 0
  }
  repeat {
    batch <- reader$read_next_batch()
    if (is.null(batch)) break
    if (batch$num_rows == 0L) next
    held[[length(held) + 1L]] <- batch
    n_held <- n_held + batch$num_rows
    total  <- total + batch$num_rows
    if (n_held >= chunk) flush()
  }
  flush()
  writer$Close()
  out$close()
  if (!file.rename(part, path)) stop("Could not write ", path)
  total
}
