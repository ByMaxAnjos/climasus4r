# -- NSE variable declarations ------------------------------------------------
utils::globalVariables(c("code_muni", "code_tract"))

#' Meta/WRI Canopy Height (CHMv2) for Municipalities or Census Tracts
#'
#' @description
#' `sus_grid_meta_tree()` streams the Meta & WRI global Canopy Height Map v2
#' (CHMv2; ~1.2 m Cloud-Optimized GeoTIFF tiles, canopy height in metres) for
#' the area of interest, aggregates it to the requested resolution and
#' summarises it per municipality or census tract. No API key is needed and
#' only the tiles that touch the area are read (HTTP range requests through
#' GDAL `/vsicurl/`; overviews are used when `res` is coarser than the native
#' resolution), so nothing large is downloaded.
#'
#' The product is static (one canopy-height surface), so the result has no
#' `date` column.
#'
#' @param municipalities Spatial units, or `NULL` (default). Accepted:
#'   \itemize{
#'     \item an `sf` polygon object (e.g. from [geobr::read_municipality()] or
#'       [geobr::read_census_tract()]); duplicated units are dropped;
#'     \item a `climasus_df` / data.frame **without geometry** containing
#'       `code_muni` (6 or 7 digits) or `code_tract` (`CD_SETOR`); polygons are
#'       fetched with `geobr` (2022 boundaries, cached under `cache_dir`).
#'   }
#'   If a tract column is present the result is per census tract (`code_tract`
#'   and `code_muni`), otherwise per municipality (`code_muni`). Requires
#'   `terra` and `exactextractr`. If `NULL`, see `raster_area`.
#' @param raster_area Only used when `municipalities = NULL`. An `sf` polygon
#'   object or a 2-letter Brazilian state code (e.g. `"RN"`): the clipped
#'   `terra::SpatRaster` (canopy height in metres) is returned.
#' @param res Numeric scalar. Output pixel size in metres (Web Mercator).
#'   Default `30`. `NULL` keeps the native ~1.2 m (very large: ~700 thousand
#'   pixels per km2).
#' @param agg_fun Character scalar: `"mean"` (default, area-weighted), `"median"`,
#'   `"max"`, `"min"` or `"sum"`. Names the output column
#'   (`canopy_height_<agg_fun>`).
#' @param canopy_threshold Numeric scalar or `NULL`. If given (e.g. `5`), adds
#'   `canopy_cover_pct`: percentage of the unit's area with canopy height
#'   greater than or equal to this value (metres).
#' @param use_cache Logical scalar. Reuse the clipped raster stored in
#'   `cache_dir`. Default `TRUE`.
#' @param cache_dir Character scalar. Default `"~/.climasus4r_cache/meta_tree"`.
#' @param geotiff_path Character scalar or `NULL`. In raster mode
#'   (`municipalities = NULL`), path of a GeoTIFF where the clipped raster is
#'   also written (`.tif` appended if missing).
#' @param lang Character scalar: `"pt"` (default), `"en"` or `"es"`.
#' @param verbose Logical scalar. Print progress messages. Default `TRUE`.
#'
#' @return
#' \itemize{
#'   \item With `municipalities`: a `climasus_df` with `code_muni` (and
#'     `code_tract`), `canopy_height_<agg_fun>` and, optionally,
#'     `canopy_cover_pct`. Metadata: `stage = "climate"`, `type = "meta_tree"`.
#'   \item With `raster_area`: a `terra::SpatRaster` (layer `canopy_height`,
#'     metres, EPSG:3857).
#' }
#'
#' @section Data source:
#' Meta & WRI. Canopy Height Map v2 (CHMv2),
#' <https://registry.opendata.aws/dataforgood-fb-forestsv2/> (CC BY 4.0).
#' Anonymous public S3 access.
#'
#' @examples
#' \dontrun{
#' tracts <- geobr::read_census_tract(code_tract = 2404200, year = 2022,
#'                                    simplified = FALSE)
#' tree <- sus_grid_meta_tree(tracts, res = 30, canopy_threshold = 5)
#'
#' # Table with only codes (geometry fetched automatically)
#' sus_grid_meta_tree(sf::st_drop_geometry(tracts)[, "code_tract"])
#'
#' # Clipped raster + GeoTIFF
#' r <- sus_grid_meta_tree(raster_area = tracts, geotiff_path = "chm.tif")
#' }
#'
#' @seealso [sus_grid_pollution_ghap()], [sus_grid_join()], [sus_grid_plot()]
#' @export
#' @importFrom cli cli_alert_info cli_alert_success cli_alert_warning cli_abort
sus_grid_meta_tree <- function(
    municipalities   = NULL,
    raster_area      = FALSE,
    res              = 30,
    agg_fun          = "mean",
    canopy_threshold = NULL,
    use_cache        = TRUE,
    cache_dir        = "~/.climasus4r_cache/meta_tree",
    geotiff_path     = NULL,
    lang             = "pt",
    verbose          = TRUE) {

  if (!is.character(lang) || length(lang) != 1 || !lang %in% c("pt", "en", "es")) {
    cli::cli_abort("{.arg lang} must be 'pt', 'en', or 'es'.")
  }
  msg <- .meta_tree_msgs[[lang]]

  valid_agg <- c("mean", "median", "max", "min", "sum")
  if (!is.character(agg_fun) || length(agg_fun) != 1 || !agg_fun %in% valid_agg) {
    cli::cli_abort(glue::glue(msg$invalid_agg, valid = paste(valid_agg, collapse = ", ")))
  }
  if (!is.null(res) && (!is.numeric(res) || length(res) != 1 || res <= 0)) {
    cli::cli_abort(msg$invalid_res)
  }
  if (!is.null(canopy_threshold) &&
      (!is.numeric(canopy_threshold) || length(canopy_threshold) != 1)) {
    cli::cli_abort(msg$invalid_threshold)
  }
  if (is.null(municipalities) && isFALSE(raster_area)) cli::cli_abort(msg$need_input)
  if (isTRUE(raster_area)) cli::cli_abort(msg$need_area)

  rlang::check_installed("terra", reason = "to stream the canopy height tiles")
  rlang::check_installed("sf")
  cache_dir <- normalizePath(cache_dir, mustWork = FALSE)
  dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

  # -- 1. Area of interest ----------------------------------------------------
  id_mode <- "muni"
  if (!is.null(municipalities)) {
    rlang::check_installed("exactextractr", reason = "to aggregate rasters to polygons")
    if (!inherits(municipalities, "sf") && !is.data.frame(municipalities)) {
      cli::cli_abort(msg$muni_not_sf)
    }
    prep <- .ghap_prepare_units(municipalities, cache_dir, use_cache, verbose,
                                .ghap_msgs[[lang]])
    units   <- prep$units
    id_mode <- prep$id_mode
    area_sf <- units
  } else {
    area_vect <- .sus_grid_resolve_area(raster_area, "EPSG:4326", cache_dir,
                                        use_cache, lang, verbose)
    area_sf <- sf::st_as_sf(area_vect)
  }
  area_sf <- sf::st_transform(sf::st_make_valid(area_sf), 4326)

  # -- 2. Clipped, resampled canopy raster (cached) --------------------------
  key <- .grid_cache_key(
    sf::st_as_text(sf::st_union(sf::st_geometry(area_sf)), digits = 7),
    res = if (is.null(res)) "native" else res, v = "chmv2")
  tif <- file.path(cache_dir, paste0("chm_", key, ".tif"))
  if (use_cache && file.exists(tif) && file.size(tif) > 0) {
    if (verbose) cli::cli_alert_success(glue::glue(msg$cache_hit, file = basename(tif)))
  } else {
    .meta_tree_build(area_sf, res, tif, verbose, msg)
  }
  r <- terra::rast(tif)
  names(r) <- "canopy_height"

  # -- 3a. Raster mode ----------------------------------------------------------
  if (is.null(municipalities)) {
    r <- terra::mask(r, terra::project(terra::vect(area_sf), terra::crs(r)))
    r <- terra::wrap(r) |> terra::unwrap()
    if (!is.null(geotiff_path)) {
      .ghap_write_geotiff(r, geotiff_path)
      if (verbose) cli::cli_alert_success(glue::glue(msg$geotiff_written, path = geotiff_path))
    }
    if (verbose) cli::cli_alert_success(msg$done_raster)
    return(r)
  }

  # -- 3b. Table mode -----------------------------------------------------------
  if (verbose) cli::cli_alert_info(glue::glue(msg$agg_start, n = nrow(units)))
  u3857 <- sf::st_transform(units, terra::crs(r))
  out_col <- paste0("canopy_height_", agg_fun)
  vals <- exactextractr::exact_extract(r, u3857, fun = agg_fun, progress = FALSE)
  result <- data.frame(code_muni = units$code_muni, stringsAsFactors = FALSE)
  result[[out_col]] <- as.numeric(vals)
  if (!is.null(canopy_threshold)) {
    cover <- exactextractr::exact_extract(r >= canopy_threshold, u3857,
                                          fun = "mean", progress = FALSE)
    result$canopy_cover_pct <- 100 * as.numeric(cover)
  }
  result <- .ghap_finalize_ids(tibble::as_tibble(result), id_mode)
  if (verbose) cli::cli_alert_success(glue::glue(msg$done_table, n = nrow(result)))

  meta <- list(
    system = NULL, stage = "climate", type = "meta_tree", spatial = FALSE,
    temporal = list(start = NA, end = NA, unit = "static", source = "meta_wri_chmv2"),
    created = Sys.time(), modified = Sys.time(),
    spatial_unit = if (id_mode == "tract") "census_tract" else "municipality",
    resolution_m = res, agg_fun = agg_fun, canopy_threshold = canopy_threshold,
    n_observations = nrow(result),
    history = sprintf("[%s] sus_grid_meta_tree(): %d unit(s), res=%s m, %s",
                      format(Sys.time(), "%Y-%m-%d %H:%M:%S"), nrow(result),
                      if (is.null(res)) "native" else res, agg_fun),
    user = list()
  )
  base_classes <- setdiff(class(result), "climasus_df")
  structure(result, sus_meta = meta, class = c("climasus_df", base_classes))
}


# -- Internals ----------------------------------------------------------------

#' CHMv2 tile base URL (zoom-10 Bing quadkey tiles, EPSG:3857, uint8 metres)
#' @keywords internal
#' @noRd
.meta_tree_url <- "https://dataforgood-fb-data.s3.amazonaws.com/forests/v2/global/dinov3_global_chm_v2_ml3/chm"

#' Bing quadkeys (zoom 10) of the tiles covering a lon/lat bbox
#' @keywords internal
#' @noRd
.meta_tree_quadkeys <- function(west, south, east, north, z = 10L) {
  n <- 2^z
  tile <- function(lon, lat) {
    lat <- max(min(lat, 85.0511), -85.0511)
    x <- floor((lon + 180) / 360 * n)
    y <- floor((1 - asinh(tan(lat * pi / 180)) / pi) / 2 * n)
    c(min(max(x, 0), n - 1), min(max(y, 0), n - 1))
  }
  a <- tile(west, north)
  b <- tile(east, south)
  keys <- character(0)
  for (x in a[1]:b[1]) for (y in a[2]:b[2]) {
    keys <- c(keys, paste(vapply(seq(z - 1L, 0L), function(i) {
      bitwAnd(bitwShiftR(as.integer(x), i), 1L) +
        2L * bitwAnd(bitwShiftR(as.integer(y), i), 1L)
    }, integer(1)), collapse = ""))
  }
  keys
}

#' Stream the intersecting CHMv2 tiles, resample to `res` and write a GeoTIFF
#' @keywords internal
#' @noRd
.meta_tree_build <- function(area_sf, res, out_tif, verbose, msg) {
  bb <- as.numeric(sf::st_bbox(area_sf))   # xmin, ymin, xmax, ymax (lon/lat)
  keys <- .meta_tree_quadkeys(bb[1], bb[2], bb[3], bb[4])
  if (verbose) cli::cli_alert_info(glue::glue(msg$streaming, n = length(keys)))

  # a stalled connection must fail instead of hanging (no cap on total time)
  gdal_env <- c(GDAL_HTTP_CONNECTTIMEOUT = "30", GDAL_HTTP_LOW_SPEED_TIME = "60",
                GDAL_HTTP_LOW_SPEED_LIMIT = "1000", GDAL_HTTP_MAX_RETRY = "3")
  gdal_env <- gdal_env[!nzchar(Sys.getenv(names(gdal_env)))]
  if (length(gdal_env)) {
    do.call(Sys.setenv, as.list(gdal_env))
    on.exit(Sys.unsetenv(names(gdal_env)), add = TRUE)
  }

  tiles <- lapply(keys, function(k) {
    url <- sprintf("%s/%s.tif", .meta_tree_url, k)
    tryCatch(suppressWarnings(terra::rast(paste0("/vsicurl/", url))),
             error = function(e) {
               # only a 404 means "no forest tile here" (sea); anything else is a failure
               status <- httr2::request(url) |>
                 httr2::req_method("HEAD") |>
                 httr2::req_timeout(30) |>
                 httr2::req_error(is_error = function(r) FALSE) |>
                 httr2::req_perform() |>
                 httr2::resp_status()
               if (status == 404) return(NULL)
               cli::cli_abort("CHMv2 tile could not be read: {url}", parent = e)
             })
  })
  tiles <- tiles[!vapply(tiles, is.null, logical(1))]
  if (length(tiles) == 0) cli::cli_abort(msg$no_tiles)

  mosaic <- if (length(tiles) == 1) tiles[[1]] else terra::vrt(vapply(
    tiles, function(t) terra::sources(t)[1], character(1)))
  crs_m <- terra::crs(mosaic)
  e <- terra::ext(terra::project(terra::vect(sf::st_as_sfc(sf::st_bbox(area_sf))),
                                 crs_m))
  e <- terra::ext(e$xmin - 100, e$xmax + 100, e$ymin - 100, e$ymax + 100)
  win <- terra::crop(mosaic, e, snap = "out")
  if (!is.null(res)) {
    tmpl <- terra::rast(terra::ext(win), resolution = res, crs = crs_m)
    win <- terra::project(win, tmpl, method = "average")
  }
  # heights are 0..~100 m; 255 = nodata
  win <- terra::ifel(win >= 250, NA, win)
  # write aside and rename, so an interrupted run never leaves a partial cache hit
  part <- sub("\\.tif$", "_part.tif", out_tif)
  on.exit(unlink(part), add = TRUE)
  terra::writeRaster(win, part, overwrite = TRUE,
                     gdal = c("COMPRESS=DEFLATE"), datatype = "FLT4S")
  file.rename(part, out_tif)
  invisible(out_tif)
}

#' Multilingual messages for sus_grid_meta_tree()
#' @keywords internal
#' @noRd
.meta_tree_msgs <- list(
  pt = list(
    invalid_agg = "{.arg agg_fun} inv\u00e1lido. Op\u00e7\u00f5es: {valid}.",
    invalid_res = "{.arg res} deve ser um n\u00famero positivo (metros) ou NULL.",
    invalid_threshold = "{.arg canopy_threshold} deve ser um n\u00famero (metros) ou NULL.",
    need_input = "Informe {.arg municipalities} ou {.arg raster_area}.",
    need_area = "{.arg raster_area = TRUE} n\u00e3o \u00e9 suportado: informe um {.cls sf} ou uma sigla de UF.",
    muni_not_sf = "{.arg municipalities} deve ser um {.cls sf} ou {.cls climasus_df}/data.frame com {.field code_muni} ou {.field code_tract}.",
    cache_hit = "Cache encontrado: {file}",
    streaming = "Lendo {n} tile(s) CHMv2 (Meta/WRI) por HTTP...",
    no_tiles = "Nenhum tile CHMv2 cobre a \u00e1rea informada.",
    agg_start = "Agregando para {n} unidade(s)...",
    done_table = "Conclu\u00eddo: {n} unidade(s).",
    done_raster = "Raster de altura de dossel constru\u00eddo.",
    geotiff_written = "GeoTIFF gravado em: {path}"
  ),
  en = list(
    invalid_agg = "Invalid {.arg agg_fun}. Options: {valid}.",
    invalid_res = "{.arg res} must be a positive number (metres) or NULL.",
    invalid_threshold = "{.arg canopy_threshold} must be a number (metres) or NULL.",
    need_input = "Provide {.arg municipalities} or {.arg raster_area}.",
    need_area = "{.arg raster_area = TRUE} is not supported: give an {.cls sf} or a state code.",
    muni_not_sf = "{.arg municipalities} must be an {.cls sf} or a {.cls climasus_df}/data.frame with {.field code_muni} or {.field code_tract}.",
    cache_hit = "Cache found: {file}",
    streaming = "Reading {n} CHMv2 tile(s) (Meta/WRI) over HTTP...",
    no_tiles = "No CHMv2 tile covers the study area.",
    agg_start = "Aggregating to {n} unit(s)...",
    done_table = "Complete: {n} unit(s).",
    done_raster = "Canopy height raster built.",
    geotiff_written = "GeoTIFF written to: {path}"
  ),
  es = list(
    invalid_agg = "{.arg agg_fun} inv\u00e1lido. Opciones: {valid}.",
    invalid_res = "{.arg res} debe ser un n\u00famero positivo (metros) o NULL.",
    invalid_threshold = "{.arg canopy_threshold} debe ser un n\u00famero (metros) o NULL.",
    need_input = "Indique {.arg municipalities} o {.arg raster_area}.",
    need_area = "{.arg raster_area = TRUE} no est\u00e1 soportado: indique un {.cls sf} o una sigla de UF.",
    muni_not_sf = "{.arg municipalities} debe ser un {.cls sf} o un {.cls climasus_df}/data.frame con {.field code_muni} o {.field code_tract}.",
    cache_hit = "Cach\u00e9 encontrado: {file}",
    streaming = "Leyendo {n} tile(s) CHMv2 (Meta/WRI) por HTTP...",
    no_tiles = "Ning\u00fan tile CHMv2 cubre el \u00e1rea indicada.",
    agg_start = "Agregando a {n} unidad(es)...",
    done_table = "Completo: {n} unidad(es).",
    done_raster = "Raster de altura de dosel construido.",
    geotiff_written = "GeoTIFF escrito en: {path}"
  )
)
