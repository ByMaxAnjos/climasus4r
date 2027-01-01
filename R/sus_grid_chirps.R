# \u2500\u2500 NSE variable declarations \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
utils::globalVariables(c(
  "code_muni", "date", "rainfall_chirps_mm", "layer_name",
  "bad", "valid", "err", "n_rows", "n_mun", "n_files", "filename",
  "n", "dates"
))

# \u2500\u2500 Exported function \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500

#' Import CHIRPS Rainfall Data for Brazilian Municipalities
#'
#' @description
#' `sus_grid_chirps()` downloads CHIRPS (v2.0 or v3.0) precipitation data, crops it to
#' Brazil, spatially aggregates to municipalities, and returns a `climasus_df`
#' compatible with [sus_mod_dlnm()] and [sus_climate_anomaly()].
#'
#' CHIRPS (Climate Hazards Group InfraRed Precipitation with Station data) is a
#' quasi-global, 0.05\eqn{^\circ} (~5 km) daily rainfall dataset from UCSB CHC
#' covering 1981 to present. It combines satellite imagery with station data and
#' is considered the best freely available high-resolution rainfall product for
#' Brazil -- particularly for leptospirosis, diarrheal disease, and dengue
#' analyses where precipitation is the key exposure.
#'
#' No authentication is required.
#'
#' @section Downloads:
#' With `municipalities` (or an area in `raster_area`), only the pixels of the
#' area's bounding box are tried first from the server (Cloud Optimized
#' GeoTIFFs and HTTP range requests), so nothing global is stored on disk.
#' If reading the COG fails (missing COG for a recent day/month, connection
#' error, or a server/proxy that blocks range requests), the global `.tif.gz`
#' file is downloaded instead, with retries only when the server answered, and
#' read locally.
#'
#' If the server stays unreachable, the function stops after a short timeout
#' instead of waiting through every date; completed months remain cached, so
#' running again resumes from there. Downloaded
#' `.tif.gz` files can also be placed manually in
#' `cache_dir/<resolution>/` (e.g.
#' `~/.climasus4r_cache/chirps/monthly/chirps-v2.0.2025.01.tif.gz`).
#'
#' Dates that could not be obtained are listed in a single warning and stored in
#' `sus_meta(x, "user")$missing_dates`. A month with missing days is not written to
#' the Parquet cache, so running again completes it.
#'
#' @param resolution Character scalar. Temporal resolution of source files:
#'   \itemize{
#'     \item `"monthly"` (default) -- one file per month (~5-20 MB each);
#'       returns mm/month.
#'     \item `"daily"` -- one file per day (~3 MB each); returns mm/day.
#'       Recommended only for short periods; a full year = 365 or 366 files.
#'     \item `"annual"` -- one file per year; returns mm/year.
#'   }
#'
#' @param years Numeric vector of years to download (character values error).
#'   Accepted forms: scalar (`2023`), range (`2020:2025`) or explicit vector
#'   (`c(2020, 2022, 2024)`). `c(2020, 2024)` means exactly those two years,
#'   NOT the range 2020-2024 -- use `2020:2024` for a range. Values are
#'   de-duplicated, sorted and coerced with `as.integer()`. Valid range:
#'   1981 to the current year for daily/monthly; 1981-2024 for annual (values
#'   outside error). `NULL` (default) uses the last two complete years
#'   (`current_year - 2` and `current_year - 1`).
#'
#' @param months Numeric vector of months (1-12), e.g. `1:12`, `7:9`,
#'   `c(1, 7)` (exactly January and July). Default `1:12`. Used for daily and
#'   monthly resolutions; ignored for `"annual"`. Values outside 1-12 or `NA`
#'   error.
#'
#' @param municipalities An `sf` POLYGON object (e.g., from
#'   [geobr::read_municipality()]), a lazy `duckspatial_df` with municipality
#'   codes and polygons, or the health data itself: a `climasus_df`,
#'   data.frame or lazy Arrow/DuckDB table with `code_muni` or a residence
#'   municipality column (6 or 7 digits), or the `sf` output of
#'   [sus_spatial_join()]. Without geometry, the municipality polygons of
#'   [sus_spatial_join()] are used (cached) and `code_muni` has 7 digits. When provided,
#'   rasters are aggregated and a `climasus_df` is returned. If `NULL`
#'   (default), cached file paths or a `SpatRaster` are returned instead (see
#'   `raster_area`). Aggregated results are cached per set of municipalities.
#'   Repeated municipality codes are reduced before extraction. Identical
#'   polygons share the same extraction, even under different codes. For
#'   mean and sum, cell coverage is reused across dates on the same grid.
#'
#' @param raster_area Controls what is returned when `municipalities = NULL`.
#'   One of:
#'   \itemize{
#'     \item `FALSE` (default) -- return the character vector of cached
#'       file paths (legacy behavior).
#'     \item `TRUE` -- return an in-memory `terra::SpatRaster` (one layer
#'       per date, named by date), full extent.
#'     \item an `sf` POLYGON object -- return the `SpatRaster` cropped and
#'       masked to that area (e.g. a municipality or state from
#'       [geobr::read_municipality()]/[geobr::read_state()]).
#'     \item a 2-letter Brazilian state code (e.g. `"MT"`) -- the state
#'       boundary is auto-downloaded via `geobr` (cached) and used to crop
#'       and mask the `SpatRaster`.
#'   }
#'   Ignored (with the file-path/tibble behavior taking precedence) if
#'   `municipalities` is provided.
#'
#' @param agg_fun Character scalar. Spatial aggregation function for
#'   `exactextractr::exact_extract()`; one of `"mean"` (default,
#'   area-weighted mean), `"sum"`, `"median"`, `"min"`, `"max"`. Other values
#'   error. Only used when `municipalities` is provided.
#'
#' @param crop_brazil Logical scalar. Crop global rasters to Brazil's bounding
#'   box when building the `SpatRaster` with `raster_area = TRUE`. Areas and
#'   municipalities are always read by their own bounding box. Default `TRUE`.
#'
#' @param use_cache Logical scalar. Reuse previously downloaded raster files and
#'   aggregated Parquet caches (`FALSE` forces re-download). Default `TRUE`.
#'
#' @param cache_dir Character. Root cache directory.
#'   Default `"~/.climasus4r_cache/chirps"`.
#'
#' @param lang Character scalar. Message language: `"pt"` (default), `"en"`
#'   or `"es"`; other values error.
#'
#' @param verbose Logical scalar. Print progress messages. Default `TRUE`.
#'
#' @param version Character scalar. CHIRPS version: `"2.0"` (default) or
#'   `"3.0"`. CHC announced that v2.0 is produced through 2026 only. Version 3.0
#'   daily data are the final `rnl` product (daily values disaggregated with
#'   ERA5); `resolution = "annual"` is not available for it yet. The two
#'   versions give different values, so do not mix them in one time series.
#'
#' @param parallel Logical scalar. Read/download the files in parallel R
#'   sessions (needs `furrr` and `future`). Defaults to `TRUE` for daily
#'   municipality queries and `FALSE` otherwise. Set `FALSE` for sequential reads.
#'
#' @param workers Integer. Number of sessions when `parallel = TRUE`. Default
#'   `2`; more may be refused or throttled by the CHC server.
#'
#' @inheritParams sus_grid_era5
#' @return
#' \itemize{
#'   \item If `municipalities` is provided: a `climasus_df` with columns
#'     `code_muni` (character), `date` (Date), and `rainfall_chirps_mm`
#'     (numeric). Metadata: `stage = "climate"`, `type = "chirps"`.
#'   \item If `municipalities = NULL`: a named character vector of paths to
#'     the cached GeoTIFF/gz files (only those obtained), or (per `raster_area`) an in-memory
#'     `terra::SpatRaster` with one layer per date, optionally cropped and
#'     masked to an area of interest.
#' }
#'
#' @section Units:
#' \itemize{
#'   \item Daily: mm/day
#'   \item Monthly: mm/month (cumulative)
#'   \item Annual: mm/year (cumulative)
#' }
#' CHIRPS missing/no-data value (-9999) is automatically converted to `NA`.
#'
#' @section Data source:
#' Funk, C. et al. (2015). The climate hazards infrared precipitation with
#' stations -- a new environmental record for monitoring extremes.
#' *Scientific Data*, 2, 150066. \doi{10.1038/sdata.2015.66}\cr
#' Data: \url{https://data.chc.ucsb.edu/products/CHIRPS/v2.0/} and
#' \url{https://data.chc.ucsb.edu/products/CHIRPS/v3.0/} (CHIRPS v3:
#' \doi{10.15780/G2JQ0P})
#'
#' @section Packages required:
#' Spatial aggregation requires `terra` and `exactextractr` (both in
#' `Suggests`). Install with `install.packages(c("terra", "exactextractr"))`.
#'
#' @examples
#' \dontrun{
#' library(geobr)
#' mt_mun <- read_municipality(code_muni = "MT", year = 2020)
#'
#' # Monthly rainfall for Mato Grosso, 2020
#' chirps <- sus_grid_chirps(
#'   resolution    = "monthly",
#'   years         = 2020,
#'   municipalities = mt_mun,
#'   lang          = "pt"
#' )
#' sus_meta(chirps, "stage")  # "climate"
#' sus_meta(chirps, "type")   # "chirps"
#'
#' # Daily rainfall, fire season
#' chirps_daily <- sus_grid_chirps(
#'   resolution    = "daily",
#'   years         = 2020,
#'   months        = 7:9,
#'   municipalities = mt_mun,
#'   agg_fun       = "mean",
#'   lang          = "en"
#' )
#'
#' # Annual totals for all Brazil (no spatial aggregation)
#' paths <- sus_grid_chirps(
#'   resolution = "annual",
#'   years      = 2018:2022
#' )
#' }
#'
#' @seealso [sus_grid_era5()], [sus_grid_join()], [sus_grid_plot()],
#'   [sus_climate_anomaly()], [sus_mod_dlnm()]
#'
#' @export
#' @importFrom rlang .data is_installed
#' @importFrom dplyr filter select rename mutate full_join join_by
#' @importFrom cli cli_h1 cli_alert_info cli_alert_success cli_alert_warning cli_abort
#' @importFrom lubridate year month days_in_month make_date
#' @importFrom tibble as_tibble
sus_grid_chirps <- function(
    resolution    = "monthly",
    years         = NULL,
    months        = 1:12,
    municipalities = NULL,
    raster_area   = FALSE,
    agg_fun       = "mean",
    crop_brazil   = TRUE,
    use_cache     = TRUE,
    cache_dir     = "~/.climasus4r_cache/chirps",
    lang          = "pt",
    verbose       = TRUE,
    version       = "2.0",
    parallel      = resolution == "daily" && !is.null(municipalities),
    workers       = 2,
    time_unit = NULL) {
  if (!is.null(time_unit)) {
    return(.with_time_unit(sys.function(), match.call(), parent.frame(),
                           time_unit, switch(resolution[1], daily = "day", annual = "year", "month"), lang))
  }

  # \u2500\u2500 1. Validation \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500

  if (!is.character(lang) || length(lang) != 1 || !lang %in% c("pt", "en", "es")) {
    cli::cli_abort("{.arg lang} must be 'pt', 'en', or 'es'.")
  }
  msg <- .chirps_msgs[[lang]]

  # Resolution
  valid_res <- c("monthly", "daily", "annual")
  if (length(resolution) != 1 || !resolution %in% valid_res) {
    bad   <- paste(setdiff(resolution, valid_res), collapse = ", ")
    valid <- paste(valid_res, collapse = ", ")
    cli::cli_abort(msg$invalid_resolution)
  }

  if (length(version) != 1 || !version %in% c("2.0", "3.0")) {
    cli::cli_abort(msg$invalid_version)
  }
  if (version == "3.0" && resolution == "annual") cli::cli_abort(msg$no_annual_v3)

  # Years
  current_year <- as.integer(format(Sys.Date(), "%Y"))
  max_year_annual <- 2024L   # CHIRPS annual stops at 2024 currently
  max_year <- if (resolution == "annual") max_year_annual else current_year

  if (is.null(years)) {
    years <- (current_year - 2L):(current_year - 1L)
    if (verbose) cli::cli_alert_info(
      glue::glue(msg$default_years, years = paste(range(years), collapse = "-")))
  } else {
    if (!is.numeric(years) || any(is.na(years))) cli::cli_abort(msg$invalid_years_type)
    years <- sort(as.integer(unique(years)))
    bad_y <- years[years < 1981L | years > max_year]
    if (length(bad_y) > 0) {
      bad <- paste(bad_y, collapse = ", ")
      cli::cli_abort(c(msg$invalid_years_range, "x" = msg$invalid_years_x))
    }
  }

  # Months
  if (!is.numeric(months) || any(is.na(months)) ||
      any(months < 1 | months > 12)) cli::cli_abort(msg$invalid_months)
  months <- sort(as.integer(unique(months)))

  auto_parallel <- missing(parallel)
  .sus_check_parallel(parallel, workers, lang)

  # Municipalities
  if (!is.null(municipalities)) {
    if (!requireNamespace("sf", quietly = TRUE)) cli::cli_abort(msg$need_sf)
    rlang::check_installed("terra",
      reason = "to read CHIRPS GeoTIFF rasters")
    rlang::check_installed("exactextractr",
      reason = "to aggregate rasters to municipality polygons")
  } else if (!isFALSE(raster_area)) {
    rlang::check_installed("terra",
      reason = "to build the in-memory SpatRaster")
  }

  valid_agg <- c("mean", "sum", "median", "min", "max")
  if (!is.character(agg_fun) || length(agg_fun) != 1 || !agg_fun %in% valid_agg) {
    valid <- paste(valid_agg, collapse = ", ")
    cli::cli_abort(msg$invalid_agg)
  }

  if (!is.logical(use_cache) || length(use_cache) != 1 || is.na(use_cache)) {
    cli::cli_abort(msg$invalid_use_cache)
  }
  if (!is.character(cache_dir) || nchar(trimws(cache_dir)) == 0) cli::cli_abort(msg$invalid_cache_dir)
  cache_dir <- normalizePath(cache_dir, mustWork = FALSE)

  if (!is.null(municipalities)) {
    municipalities <- .sus_grid_units(municipalities, verbose, lang)
  }

  # Cache Parquet fica no cache_dir/parquet, uma unidade (mes/ano) por
  # arquivo -- precisa de um sufixo por conjunto de municipios, senao a
  # 1a chamada (ex. municipio do AC) grava o cache e qualquer chamada
  # seguinte com OUTRO conjunto de municipios (ex. RO) bate no mesmo
  # arquivo e devolve os dados do AC de volta, sem erro nenhum.
  muni_hash <- ""
  if (!is.null(municipalities)) {
    muni_col_probe <- .chirps_detect_muni_col(municipalities)
    muni_order <- order(as.character(municipalities[[muni_col_probe]]))
    muni_hash <- paste0("_", substr(digest::digest(list(
      code_muni = sort(as.character(municipalities[[muni_col_probe]])),
      geometry  = sf::st_as_binary(sf::st_geometry(municipalities[muni_order, ])),
      agg_fun   = agg_fun
    )), 1, 10))
  }

  # Versions have different values: never share a Parquet cache
  if (version == "3.0") muni_hash <- paste0(muni_hash, "_v3")

  # \u2500\u2500 2. Build download manifest \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  manifest_rows <- list()

  for (yr in years) {
    if (resolution == "annual") {
      info <- .chirps_file_info("annual", yr, NA_integer_, NA_integer_, version)
      pq_path <- file.path(cache_dir, "parquet",
                           sprintf("chirps_annual_%04d%s.parquet", yr, muni_hash))
      manifest_rows[[length(manifest_rows) + 1]] <- list(
        resolution = "annual",
        year       = yr,
        month      = NA_integer_,
        day        = NA_integer_,
        filename   = info$filename,
        url        = info$url,
        url_window = info$url_window,
        cache_tif  = file.path(cache_dir, resolution, info$filename),
        cache_pq   = pq_path,
        date_val   = as.Date(sprintf("%04d-01-01", yr))
      )
    } else if (resolution == "monthly") {
      for (mo in months) {
        info    <- .chirps_file_info("monthly", yr, mo, NA_integer_, version)
        pq_path <- file.path(cache_dir, "parquet",
                             sprintf("chirps_monthly_%04d%02d%s.parquet", yr, mo, muni_hash))
        manifest_rows[[length(manifest_rows) + 1]] <- list(
          resolution = "monthly",
          year       = yr,
          month      = mo,
          day        = NA_integer_,
          filename   = info$filename,
          url        = info$url,
          url_window = info$url_window,
          cache_tif  = file.path(cache_dir, resolution, info$filename),
          cache_pq   = pq_path,
          date_val   = as.Date(sprintf("%04d-%02d-01", yr, mo))
        )
      }
    } else {
      # daily: one file per day
      for (mo in months) {
        n_days <- as.integer(lubridate::days_in_month(
          lubridate::make_date(yr, mo, 1L)))
        # One Parquet per month covers all days
        pq_path <- file.path(cache_dir, "parquet",
                             sprintf("chirps_daily_%04d%02d%s.parquet", yr, mo, muni_hash))
        for (dy in seq_len(n_days)) {
          info <- .chirps_file_info("daily", yr, mo, dy, version)
          manifest_rows[[length(manifest_rows) + 1]] <- list(
            resolution = "daily",
            year       = yr,
            month      = mo,
            day        = dy,
            filename   = info$filename,
            url        = info$url,
            url_window = info$url_window,
            cache_tif  = file.path(cache_dir, resolution, info$filename),
            cache_pq   = pq_path,   # shared per month
            date_val   = as.Date(sprintf("%04d-%02d-%02d", yr, mo, dy))
          )
        }
      }
    }
  }

  if (length(manifest_rows) == 0) cli::cli_abort(msg$no_data_params)

  manifest <- do.call(rbind, lapply(manifest_rows, as.data.frame,
                                     stringsAsFactors = FALSE))
  manifest$year  <- as.integer(manifest$year)
  manifest$month <- as.integer(manifest$month)
  manifest$day   <- as.integer(manifest$day)

  n_files <- nrow(manifest)
  if (verbose) {
    cli::cli_h1(msg$title)
    cli::cli_alert_info(glue::glue(msg$download_start, n_files = n_files))
  }

  # \u2500\u2500 3. GDAL options for remote window reads (restored on exit) \u2500\u2500\u2500\u2500\u2500
  windowed <- !is.null(municipalities) || !(isFALSE(raster_area) || isTRUE(raster_area))
  if (windowed) {
    old_gdal <- .chirps_gdal_setup()
    on.exit(terra::setGDALconfig(names(old_gdal), unname(old_gdal)), add = TRUE)
  }

  # \u2500\u2500 4-5. No municipalities: return file paths or SpatRaster \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  if (is.null(municipalities)) {
    .sus_plan(parallel, workers)
    if (windowed) {
      area_vect <- .sus_grid_resolve_area(
        raster_area, "EPSG:4326", cache_dir, use_cache, lang, verbose
      )
      ext <- as.vector(terra::ext(area_vect))   # plain numbers cross sessions
      layers <- .sus_map(seq_len(n_files), function(i) {
        if (parallel) .chirps_gdal_setup()
        r <- .chirps_read_window(manifest[i, ], terra::ext(ext), use_cache, verbose, msg)
        if (parallel && !is.null(r)) terra::wrap(r) else r
      }, parallel)
      ok <- !vapply(layers, is.null, logical(1))
      if (parallel) layers[ok] <- lapply(layers[ok], terra::unwrap)
    } else {
      paths <- unlist(.sus_map(seq_len(n_files), function(i) {
        .chirps_download_file(manifest$url[i], manifest$cache_tif[i],
                              use_cache, verbose, msg)
      }, parallel))
      ok <- !is.na(paths)
    }
    if (!any(ok)) cli::cli_abort(msg$no_data)
    .chirps_warn_missing(manifest$date_val[!ok], msg)

    if (!isFALSE(raster_area)) {
      r_stack <- if (windowed) {
        .sus_grid_crop_mask(terra::rast(layers[ok]), area_vect)
      } else {
        .chirps_paths_to_raster(paths[ok], crop_brazil)
      }
      names(r_stack) <- format(manifest$date_val[ok], "%Y-%m-%d")
      if (verbose) cli::cli_alert_success(
        glue::glue(msg$done_raster, n = terra::nlyr(r_stack)))
      return(r_stack)
    }
    paths <- stats::setNames(paths[ok], manifest$filename[ok])
    if (verbose) cli::cli_alert_success(
      glue::glue(msg$done_paths, n = length(paths)))
    return(paths)
  }

  # \u2500\u2500 6. Prepare municipalities \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  muni_id_col <- .chirps_detect_muni_col(municipalities)
  if (muni_id_col != "code_muni") {
    municipalities$code_muni <- as.character(municipalities[[muni_id_col]])
  } else {
    municipalities$code_muni <- as.character(municipalities$code_muni)
  }
  municipalities$code_muni <- substr(municipalities$code_muni, 1L, 7L)
  municipalities <- municipalities[!duplicated(municipalities$code_muni), "code_muni"]
  municipalities <- sf::st_transform(municipalities, crs = 4326)

  bb          <- sf::st_bbox(municipalities)
  window      <- c(bb[["xmin"]], bb[["xmax"]], bb[["ymin"]], bb[["ymax"]])   # plain numbers cross sessions
  n_mun       <- nrow(municipalities)

  if (verbose) cli::cli_alert_info(
    glue::glue(msg$agg_start, n_mun = n_mun))

  # \u2500\u2500 7. Aggregate: group by Parquet unit (month for daily, 1 file per month/annual) \u2500\u2500

  # For daily: process all days in a month together to avoid repeated muni-join overhead
  pq_groups <- split(seq_len(nrow(manifest)), manifest$cache_pq)

  read_one <- function(i) {
    if (parallel) .chirps_gdal_setup()
    r <- .chirps_read_window(manifest[i, ], terra::ext(window), use_cache, verbose, msg)
    if (parallel && !is.null(r)) terra::wrap(r) else r
  }

  # A cached Parquet month/year needs no reading
  cached_list <- lapply(stats::setNames(nm = names(pq_groups)), function(pq_path) {
    idx_rows <- pq_groups[[pq_path]]
    dates    <- manifest$date_val[idx_rows]

    # A cache is only valid if it has every municipality-date pair expected
    if (use_cache && file.exists(pq_path)) {
      cached <- tryCatch(.read_parquet_smart(pq_path), error = function(e) NULL)
      cache_ok <- !is.null(cached) &&
        all(c("code_muni", "date", "rainfall_chirps_mm") %in% names(cached)) &&
        nrow(cached) == length(dates) * n_mun &&
        setequal(as.Date(cached$date), dates) &&
        setequal(as.character(cached$code_muni), municipalities$code_muni) &&
        !anyDuplicated(cached[c("code_muni", "date")])
      if (cache_ok) {
        if (verbose) cli::cli_alert_success(
          glue::glue(msg$parquet_hit, filename = basename(pq_path)))
        return(cached)
      }
    }

    NULL
  })

  # Read and save block by block, so a server failure keeps what was finished.
  # Parallel monthly/annual blocks hold several one-file groups to fill workers.
  pending <- names(pq_groups)[vapply(cached_list, is.null, logical(1))]
  if (length(pending)) {
    pending_rows <- unlist(pq_groups[pending], use.names = FALSE)
    if (auto_parallel && use_cache && all(file.exists(manifest$cache_tif[pending_rows]))) {
      parallel <- FALSE
    }
    parallel <- parallel && workers > 1L && length(pending_rows) > 1L
    if (parallel && auto_parallel) {
      caller <- environment()
      parallel <- tryCatch({
        .sus_plan(TRUE, workers, envir = caller)
        TRUE
      }, error = function(e) {
        cli::cli_warn(conditionMessage(e))
        FALSE
      })
    } else {
      .sus_plan(parallel, workers)
    }
    extract <- .chirps_extractor(municipalities, agg_fun)
  }
  per_block <- if (parallel && resolution != "daily") 2L * as.integer(workers) else 1L
  done_list <- list()

  for (blk in split(pending, ceiling(seq_along(pending) / per_block))) {
    idx_blk <- unlist(pq_groups[blk], use.names = FALSE)
    if (verbose) {
      for (pq_path in blk) cli::cli_alert_info(glue::glue(msg$read_group,
        n = length(pq_groups[[pq_path]]), filename = basename(pq_path)))
    }
    # Keep only one batch of raster windows in memory, and stop scheduling
    # more requests after a server failure.
    read_list <- vector("list", length(idx_blk))
    failed_row <- NULL
    batch_size <- if (parallel) as.integer(workers) else 1L
    for (batch in split(seq_along(idx_blk), ceiling(seq_along(idx_blk) / batch_size))) {
      block_results <- .sus_map(idx_blk[batch], function(i) {
        tryCatch(list(value = read_one(i)), error = function(e) {
          list(error = e$chirps_reason %||% conditionMessage(e),
               filename = e$chirps_filename %||% manifest$filename[i])
        })
      }, parallel)
      for (j in seq_along(batch)) {
        item <- block_results[[j]]
        if (!is.null(item$error)) {
          if (is.null(failed_row)) failed_row <- item
          next
        }
        if (is.null(item$value)) next
        i <- idx_blk[batch[j]]
        read_list[[batch[j]]] <- tryCatch({
          r <- if (parallel) terra::unwrap(item$value) else item$value
          data.frame(code_muni = municipalities$code_muni, date = manifest$date_val[i],
                     rainfall_chirps_mm = extract(r))
        }, error = function(e) {
          cli::cli_warn(c(glue::glue(msg$extract_warn, filename = manifest$filename[i]),
                          "i" = conditionMessage(e)))
          NULL
        })
      }
      if (!is.null(failed_row)) break
    }

    done_list[blk] <- lapply(blk, function(pq_path) {
      day_dfs <- read_list[match(pq_groups[[pq_path]], idx_blk)]

      complete <- !any(vapply(day_dfs, is.null, logical(1)))
      group_df <- do.call(rbind, day_dfs)   # NULLs are dropped
      if (is.null(group_df) || !complete || !use_cache) return(group_df)

      dir.create(dirname(pq_path), recursive = TRUE, showWarnings = FALSE)
      tryCatch(
        .write_parquet_smart(group_df, pq_path),
        error = function(e) cli::cli_alert_warning(
          glue::glue(msg$parquet_write_warn, filename = basename(pq_path)))
      )
      group_df
    })

    # Persist successful monthly groups from this parallel batch before
    # reporting a failed COG. A daily month still requires all of its days.
    if (!is.null(failed_row)) {
      .chirps_abort_down(msg, failed_row$filename, failed_row$error)
    }
  }

  result_list <- c(cached_list, done_list)
  result_list <- result_list[!vapply(result_list, is.null, logical(1))]
  if (length(result_list) == 0) cli::cli_abort(msg$no_data)

  result <- do.call(rbind, result_list)
  result <- result[order(result$code_muni, result$date), ]
  rownames(result) <- NULL
  result <- tibble::as_tibble(result)

  n_rows  <- nrow(result)
  missing <- manifest$date_val[!manifest$date_val %in% result$date]
  .chirps_warn_missing(missing, msg)
  if (verbose) cli::cli_alert_success(
    glue::glue(msg$agg_done, n_rows = n_rows, n_mun = n_mun))

  # \u2500\u2500 8. Build climasus_df \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  meta <- list(
    system   = NULL,
    stage    = "climate",
    type     = "chirps",
    spatial  = FALSE,
    temporal = list(
      start  = min(result$date, na.rm = TRUE),
      end    = max(result$date, na.rm = TRUE),
      unit   = switch(resolution, daily = "day", monthly = "month", "year"),
      source = paste0("ucsb_chirps_v", substr(version, 1L, 1L))
    ),
    created          = Sys.time(),
    modified         = Sys.time(),
    resolution       = resolution,
    years            = years,
    months           = if (resolution != "annual") months else NULL,
    agg_fun          = agg_fun,
    n_municipalities = n_mun,
    n_observations   = n_rows,
    history          = sprintf(
      "[%s] sus_grid_chirps(): res=%s, %d obs",
      format(Sys.time(), "%Y-%m-%d %H:%M:%S"), resolution, n_rows
    ),
    user = list(missing_dates = missing)
  )

  base_classes <- setdiff(class(result), "climasus_df")
  structure(result, sus_meta = meta, class = c("climasus_df", base_classes))
}


# \u2500\u2500 Internal constants and helpers \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500

#' Build CHIRPS filename and CHC URL
#' @keywords internal
#' @noRd
.chirps_file_info <- function(resolution, year, month, day, version = "2.0") {
  base <- paste0("https://data.chc.ucsb.edu/products/CHIRPS/v", version)

  if (version == "3.0") {
    # plain GeoTIFFs, read by window with range requests; no annual product here
    if (resolution == "monthly") {
      filename <- sprintf("chirps-v3.0.%04d.%02d.tif", year, month)
      url      <- sprintf("%s/monthly/global/tifs/%s", base, filename)
    } else {
      filename <- sprintf("chirps-v3.0.rnl.%04d.%02d.%02d.tif", year, month, day)
      url      <- sprintf("%s/daily/final/rnl/%04d/%s", base, year, filename)
    }
    return(list(filename = filename, url = url, url_window = url))
  }

  if (resolution == "annual") {
    filename   <- sprintf("chirps-v2.0.%04d.tif", year)
    url        <- sprintf("%s/global_annual/tifs/%s", base, filename)
    url_window <- url   # no annual COG; the plain tif accepts range requests
  } else if (resolution == "monthly") {
    stem       <- sprintf("chirps-v2.0.%04d.%02d", year, month)
    filename   <- paste0(stem, ".tif.gz")
    url        <- sprintf("%s/global_monthly/tifs/%s", base, filename)
    url_window <- sprintf("%s/global_monthly/cogs/%s.cog", base, stem)
  } else {
    stem       <- sprintf("chirps-v2.0.%04d.%02d.%02d", year, month, day)
    filename   <- paste0(stem, ".tif.gz")
    url        <- sprintf("%s/global_daily/tifs/p05/%04d/%s", base, year, filename)
    url_window <- sprintf("%s/global_daily/cogs/p05/%04d/%s.cog", base, year, stem)
  }
  list(filename = filename, url = url, url_window = url_window)
}

# Cache the polygon/cell intersections for this call. A changed extent or
# resolution invalidates cell indices, even if the number of cells is equal.
.chirps_extractor <- function(municipalities, agg_fun) {
  wkb <- sf::st_as_binary(sf::st_geometry(municipalities))
  index <- match(wkb, unique(wkb))
  polygons <- municipalities[!duplicated(index), ]
  grid <- NULL
  coverage <- NULL
  function(r) {
    if (!agg_fun %in% c("mean", "sum")) {
      values <- exactextractr::exact_extract(r, polygons, fun = agg_fun, progress = FALSE)
      return(as.numeric(values)[index])
    }
    current <- list(terra::nrow(r), terra::ncol(r), as.vector(terra::ext(r)), terra::crs(r))
    if (!identical(grid, current)) {
      cells <- exactextractr::exact_extract(r, polygons, include_cell = TRUE, progress = FALSE)
      coverage <<- list(
        id = rep(seq_along(cells), vapply(cells, nrow, integer(1))),
        cell = unlist(lapply(cells, `[[`, "cell"), use.names = FALSE),
        weight = unlist(lapply(cells, `[[`, "coverage_fraction"), use.names = FALSE)
      )
      grid <<- current
    }
    v <- terra::values(r, mat = FALSE)[coverage$cell]
    valid <- !is.na(v)
    totals <- rep(if (agg_fun == "mean") NaN else 0, nrow(polygons))
    if (any(valid)) {
      weights <- coverage$weight[valid]
      sums <- rowsum(cbind(v[valid] * weights, weights), coverage$id[valid])
      totals[as.integer(rownames(sums))] <- if (agg_fun == "mean") {
        sums[, 1L] / sums[, 2L]
      } else sums[, 1L]
    }
    totals[index]
  }
}

#' GDAL settings for /vsicurl/ reads; returns the previous values
#' @keywords internal
#' @noRd
.chirps_gdal_setup <- function() {
  new <- c(
    GDAL_DISABLE_READDIR_ON_OPEN = "EMPTY_DIR",
    CPL_VSIL_CURL_USE_HEAD       = "NO",
    GDAL_HTTP_MAX_RETRY          = "1",
    GDAL_HTTP_RETRY_DELAY        = "2",
    GDAL_HTTP_CONNECTTIMEOUT     = "8",
    GDAL_HTTP_TIMEOUT            = "45"
  )
  old <- vapply(names(new), terra::getGDALconfig, character(1))
  terra::setGDALconfig(names(new), unname(new))
  old
}

#' Read the `window` extent of one CHIRPS file
#'
#' Tries the local cached file, then a remote window. The full file is only
#' downloaded when the server answers 404 for the window (recent days have no
#' COG yet); any other remote failure aborts, so an unreachable or rate-limiting
#' server is not hit again with large downloads. A warning counts as failure, so
#' a partial read is never used.
#' @return A `SpatRaster`, or `NULL` if the file is not published.
#' @keywords internal
#' @noRd
.chirps_try_read_window <- function(path, window) {
  if (endsWith(path, ".gz")) path <- paste0("/vsigzip/", path)
  problems <- character()
  keep <- function(cnd) problems <<- c(problems, conditionMessage(cnd))
  r <- tryCatch(withCallingHandlers({
    r <- terra::crop(terra::rast(path), window, snap = "out")
    r[r < -999] <- NA   # CHIRPS no-data (-9999); after crop, to read less
    if (is.na(terra::crs(r, describe = TRUE)$authority)) terra::crs(r) <- "EPSG:4326"
    r
  }, warning = function(w) { keep(w); invokeRestart("muffleWarning") }),
  error = function(e) { keep(e); NULL })
  list(raster = if (length(problems) == 0) r else NULL, problems = problems)
}

.chirps_is_transient_error <- function(x) {
  grepl(paste(c(
    "timeout", "timed out", "failed to connect", "couldn'?t connect",
    "could not connect", "couldn'?t resolve", "could not resolve",
    "name or service not known", "temporary failure in name resolution",
    "no route to host", "network is unreachable", "host is unreachable",
    "connection.*(reset|refused|closed|aborted)", "transfer failed",
    "empty reply", "recv failure", "send failure", "unexpected eof",
    "broken pipe", "curl error", "ssl.*(connect|handshake|error|certificate)",
    "http error code:?\\s*0\\b", "operation (was )?(canceled|aborted)",
    "response code: (408|425|429|500|502|503|504)"
  ), collapse = "|"), paste(x, collapse = " "), ignore.case = TRUE)
}

# Stop a full timeout from being repeated on every retry: a small daily file
# needs seconds, not the 300 s reserved for a large monthly archive.
.chirps_download_timeout <- function(filename, tries) {
  if (tries == 1L) return(45L)
  if (grepl("\\.[0-9]{4}\\.[0-9]{2}\\.[0-9]{2}\\.tif", filename)) return(45L)
  if (grepl("\\.[0-9]{4}\\.[0-9]{2}\\.tif", filename)) {
    return(max(300L, getOption("timeout")))
  }
  if (grepl("\\.[0-9]{4}\\.tif", filename)) {
    return(max(600L, getOption("timeout")))
  }
  max(300L, getOption("timeout"))
}

# GDAL reports a missing /vsicurl/ file differently across versions:
# "HTTP response code: 404", or "does not exist in the file system, and is
# not recognized as a supported dataset name". The latter is also returned by
# GDAL on retries after a failed connection, so it is only trusted as "not
# published" when no transient error happened in the same read (see
# .chirps_read_window).
.chirps_is_not_found <- function(x) {
  grepl("response code:?\\s*404|HTTP 404|404 Not Found|does not exist in the file system",
        paste(x, collapse = " "), ignore.case = TRUE)
}

# Single error raised by the helpers; keeps the reason clean when it crosses
# a parallel worker boundary (avoids nesting the formatted cli message twice).
.chirps_abort_down <- function(msg, filename, reason) {
  cli::cli_abort(
    c(msg$server_down, "x" = "{filename}: {reason}"),
    class = "chirps_server_down",
    chirps_filename = filename,
    chirps_reason = reason
  )
}

.chirps_read_window <- function(row, window, use_cache, verbose, msg) {
  problems <- character()
  read <- function(path, remote = FALSE) {
    attempts <- if (remote) 3L else 1L
    seen <- character()
    for (attempt in seq_len(attempts)) {
      result <- .chirps_try_read_window(path, window)
      problems <<- result$problems
      seen <- c(seen, result$problems)
      if (!is.null(result$raster)) return(result$raster)
      if (!remote || attempt == attempts ||
          !.chirps_is_transient_error(problems)) break
      Sys.sleep(2 * attempt)
    }
    # GDAL's /vsicurl/ reports "does not exist" on later attempts after a
    # connection failure; keep only the original transient error so the
    # message shows the real cause.
    if (remote) {
      transient <- vapply(seen, function(p) .chirps_is_transient_error(p), logical(1))
      if (any(transient)) problems <<- unique(seen[transient])
    }
    NULL
  }

  r <- if (use_cache && file.exists(row$cache_tif)) read(row$cache_tif)
  if (!is.null(r)) return(r)

  r <- read(paste0("/vsicurl/", row$url_window), remote = TRUE)
  if (!is.null(r)) return(r)

  # The COG is missing or unusable (404, connection error, server/proxy
  # blocking range requests): fall back to the global .tif.gz file.
  # Retries are only worth it when the server answered 404 (COG not published
  # yet): any other failure gets one short attempt, so an unreachable server is
  # not hit again for every date with a long full-file timeout.
  transient <- if (length(problems)) {
    any(vapply(problems, function(p) .chirps_is_transient_error(p), logical(1)))
  } else FALSE
  not_found <- if (length(problems)) {
    any(vapply(problems, function(p) .chirps_is_not_found(p), logical(1)))
  } else FALSE
  tries <- if (!transient && not_found) 3L else 1L
  path <- .chirps_download_file(row$url, row$cache_tif, FALSE, verbose, msg,
                                tries = tries)
  if (is.na(path)) return(NULL)
  r <- read(path)
  if (is.null(r)) {
    reason <- paste(unique(problems), collapse = " ")
    if (!nzchar(reason)) reason <- "could not read the downloaded file"
    .chirps_abort_down(msg, row$filename, reason)
  }
  r
}

#' One warning listing every date that could not be obtained
#' @keywords internal
#' @noRd
.chirps_warn_missing <- function(missing, msg) {
  if (length(missing) == 0) return(invisible())
  n     <- length(missing)
  dates <- paste(utils::head(format(sort(missing)), 10), collapse = ", ")
  if (n > 10) dates <- paste0(dates, ", ...")
  cli::cli_warn(as.character(glue::glue(msg$missing_dates)))
}

#' Download one CHIRPS GeoTIFF file with cache
#'
#' Retries with increasing waits on rate limits and truncated files, except on
#' 404. A timeout aborts immediately so a stalled server is not waited on twice.
#' Aborts when every try fails for another reason.
#' Writes to a temporary file so a failed download never enters the cache.
#' @return `cache_path`, or `NA` if the file does not exist on the server.
#' @keywords internal
#' @noRd
.chirps_download_file <- function(url, cache_path, use_cache, verbose, msg,
                                  tries = 3L) {
  filename <- basename(cache_path)

  if (use_cache && file.exists(cache_path) && file.size(cache_path) > 0) {
    if (verbose) cli::cli_alert_success(
      glue::glue(msg$cache_hit, filename = filename))
    return(cache_path)
  }

  dir.create(dirname(cache_path), recursive = TRUE, showWarnings = FALSE)
  if (verbose) cli::cli_alert_info(
    glue::glue(msg$download_file, filename = filename))

  old_opts <- options(timeout = .chirps_download_timeout(filename, tries))
  tmp <- tempfile(pattern = paste0(filename, "."), tmpdir = dirname(cache_path))
  on.exit({ options(old_opts); unlink(tmp) }, add = TRUE)

  for (k in seq_len(tries)) {
    # download.file() reports the HTTP status and truncation as warnings
    fail <- function(cnd) conditionMessage(cnd)
    err <- tryCatch({
      utils::download.file(url = url, destfile = tmp,
                           mode = "wb", quiet = !verbose)
      NULL
    }, warning = fail, error = fail)

    if (is.null(err) && file.rename(tmp, cache_path)) {
      if (verbose) cli::cli_alert_success(
        glue::glue(msg$download_done, filename = filename))
      return(cache_path)
    }
    if (.chirps_is_not_found(err)) {   # not published: not worth retrying
      if (verbose) cli::cli_alert_warning(
        glue::glue(msg$download_error, filename = filename, err = "404"))
      return(NA_character_)
    }
    # A full timeout means the server stopped responding; retrying it would
    # add another full timeout per attempt. Only transient HTTP/truncation
    # errors without a timeout are retried.
    timed_out <- grepl("timeout|timed out", paste(err, collapse = " "),
                       ignore.case = TRUE)
    if (timed_out) break
    if (k < tries) Sys.sleep(15 * k)
  }
  # server down or rate limiting: stop, instead of waiting through every date
  reason <- paste(err, collapse = " ")
  .chirps_abort_down(msg, filename, reason)
}

#' Read downloaded CHIRPS files into one multi-layer SpatRaster
#' @keywords internal
#' @noRd
.chirps_paths_to_raster <- function(paths, crop_brazil) {
  layers <- lapply(paths, function(path) {
    if (endsWith(path, ".gz")) path <- paste0("/vsigzip/", path)
    r <- terra::rast(path)
    r[r < -999] <- NA   # CHIRPS no-data (-9999)
    if (isTRUE(crop_brazil)) r <- terra::crop(r, terra::ext(-75, -28, -35, 6))
    if (is.na(terra::crs(r, describe = TRUE)$authority)) terra::crs(r) <- "EPSG:4326"
    r
  })
  terra::rast(layers)
}

#' Auto-detect municipality identifier column in sf object
#' @keywords internal
#' @noRd
.chirps_detect_muni_col <- function(municipalities) {
  candidates <- c("code_muni", "CD_MUN", "CD_GEOCMU", "code_municipality")
  found <- intersect(candidates, names(municipalities))
  if (length(found) > 0) return(found[1])
  for (col in names(municipalities)) {
    vals <- as.character(municipalities[[col]])[!is.na(municipalities[[col]])]
    if (length(vals) > 0 &&
        all(grepl("^\\d{6,7}$", vals[seq_len(min(5L, length(vals)))])))
      return(col)
  }
  cli::cli_abort(c(
    "Could not detect a municipality identifier column.",
    "i" = "Expected one of: {.val {paste(candidates, collapse = ', ')}}."
  ))
}

#' Multilingual messages for sus_grid_chirps()
#' @keywords internal
#' @noRd
.chirps_msgs <- list(
  pt = list(
    title               = "Dados CHIRPS de Precipita\u00e7\u00e3o",
    invalid_resolution  = "{.arg resolution} inv\u00e1lido: {bad}. Use: {valid}.",
    invalid_years_type  = "{.arg years} deve ser num\u00e9rico sem NA.",
    invalid_years_range = "{.arg years} deve estar entre 1981 e {max_year}.",
    invalid_years_x     = "Ano(s) inv\u00e1lido(s): {bad}.",
    default_years       = "Usando anos {years} (padr\u00e3o: \u00faltimos 2 anos completos).",
    invalid_version     = "{.arg version} deve ser \"2.0\" ou \"3.0\".",
    no_annual_v3        = "CHIRPS 3.0 ainda n\u00e3o tem dados anuais aqui. Use resolution = \"monthly\".",
    invalid_months      = "{.arg months} deve ser inteiro entre 1 e 12.",
    need_sf             = "O pacote {.pkg sf} \u00e9 necess\u00e1rio para agregar por munic\u00edpios.",
    muni_not_sf         = "{.arg municipalities} deve ser um objeto {.cls sf}.",
    invalid_agg         = "{.arg agg_fun} inv\u00e1lido. Op\u00e7\u00f5es: {valid}.",
    invalid_use_cache   = "{.arg use_cache} deve ser TRUE ou FALSE.",
    invalid_cache_dir   = "{.arg cache_dir} deve ser uma string n\u00e3o vazia.",
    no_data_params      = "Nenhum dado dispon\u00edvel para os par\u00e2metros fornecidos.",
    download_start      = "Processando {n_files} arquivo(s) CHIRPS do CHC/UCSB...",
    read_group          = "Lendo {n} arquivo(s) para {filename}",
    missing_dates       = "{n} data(s) sem dados CHIRPS: {dates}. Rode novamente para completar.",
    cache_hit           = "Cache encontrado: {filename}",
    download_file       = "Baixando: {filename}",
    download_done       = "Conclu\u00eddo: {filename}",
    server_down         = "Servidor CHIRPS indispon\u00edvel (data.chc.ucsb.edu). Verifique sua conex\u00e3o e rode novamente mais tarde; os meses conclu\u00eddos ficam no cache.",
    download_error      = "Falha ao baixar {filename}: {err}",
    parquet_hit         = "Cache Parquet: {filename}",
    parquet_write_warn  = "N\u00e3o foi poss\u00edvel salvar cache Parquet: {filename}",
    extract_warn        = "N\u00e3o foi poss\u00edvel processar {filename}.",
    no_data             = "Nenhum dado foi extra\u00eddo com sucesso.",
    agg_start           = "Agregando para {n_mun} munic\u00edpio(s)...",
    agg_done            = "Conclu\u00eddo: {n_rows} observa\u00e7\u00f5es ({n_mun} munic\u00edpios).",
    done_paths          = "{n} arquivo(s) GeoTIFF dispon\u00edvel(is) no cache.",
    done_raster         = "{n} camada(s) de raster carregada(s) na mem\u00f3ria."
  ),
  en = list(
    title               = "CHIRPS Precipitation Data",
    invalid_resolution  = "Invalid {.arg resolution}: {bad}. Use: {valid}.",
    invalid_years_type  = "{.arg years} must be numeric without NA.",
    invalid_years_range = "{.arg years} must be between 1981 and {max_year}.",
    invalid_years_x     = "Invalid year(s): {bad}.",
    default_years       = "Using years {years} (default: last 2 complete years).",
    invalid_version     = "{.arg version} must be \"2.0\" or \"3.0\".",
    no_annual_v3        = "CHIRPS 3.0 annual data is not available here yet. Use resolution = \"monthly\".",
    invalid_months      = "{.arg months} must be integer between 1 and 12.",
    need_sf             = "Package {.pkg sf} is required to aggregate by municipality.",
    muni_not_sf         = "{.arg municipalities} must be an {.cls sf} object.",
    invalid_agg         = "Invalid {.arg agg_fun}. Options: {valid}.",
    invalid_use_cache   = "{.arg use_cache} must be TRUE or FALSE.",
    invalid_cache_dir   = "{.arg cache_dir} must be a non-empty string.",
    no_data_params      = "No data available for the provided parameters.",
    download_start      = "Processing {n_files} CHIRPS file(s) from CHC/UCSB...",
    read_group          = "Reading {n} file(s) for {filename}",
    missing_dates       = "{n} date(s) without CHIRPS data: {dates}. Run again to complete them.",
    cache_hit           = "Cache found: {filename}",
    download_file       = "Downloading: {filename}",
    download_done       = "Done: {filename}",
    server_down         = "CHIRPS server unavailable (data.chc.ucsb.edu). Check your connection and run again later; completed months stay cached.",
    download_error      = "Failed to download {filename}: {err}",
    parquet_hit         = "Parquet cache: {filename}",
    parquet_write_warn  = "Could not write Parquet cache: {filename}",
    extract_warn        = "Could not process {filename}.",
    no_data             = "No data was successfully extracted.",
    agg_start           = "Aggregating to {n_mun} municipality/ies...",
    agg_done            = "Complete: {n_rows} observations ({n_mun} municipalities).",
    done_paths          = "{n} GeoTIFF file(s) available in cache.",
    done_raster         = "{n} raster layer(s) loaded into memory."
  ),
  es = list(
    title               = "Datos CHIRPS de Precipitaci\u00f3n",
    invalid_resolution  = "{.arg resolution} inv\u00e1lido: {bad}. Use: {valid}.",
    invalid_years_type  = "{.arg years} debe ser num\u00e9rico sin NA.",
    invalid_years_range = "{.arg years} debe estar entre 1981 y {max_year}.",
    invalid_years_x     = "A\u00f1o(s) inv\u00e1lido(s): {bad}.",
    default_years       = "Usando a\u00f1os {years} (por defecto: \u00faltimos 2 a\u00f1os completos).",
    invalid_version     = "{.arg version} debe ser \"2.0\" o \"3.0\".",
    no_annual_v3        = "CHIRPS 3.0 a\u00fan no tiene datos anuales aqu\u00ed. Use resolution = \"monthly\".",
    invalid_months      = "{.arg months} debe ser entero entre 1 y 12.",
    need_sf             = "El paquete {.pkg sf} es necesario para agregar por municipios.",
    muni_not_sf         = "{.arg municipalities} debe ser un objeto {.cls sf}.",
    invalid_agg         = "{.arg agg_fun} inv\u00e1lido. Opciones: {valid}.",
    invalid_use_cache   = "{.arg use_cache} debe ser TRUE o FALSE.",
    invalid_cache_dir   = "{.arg cache_dir} debe ser una cadena no vac\u00eda.",
    no_data_params      = "No hay datos disponibles para los par\u00e1metros indicados.",
    download_start      = "Procesando {n_files} archivo(s) CHIRPS de CHC/UCSB...",
    read_group          = "Leyendo {n} archivo(s) para {filename}",
    missing_dates       = "{n} fecha(s) sin datos CHIRPS: {dates}. Ejecute de nuevo para completarlas.",
    cache_hit           = "Cach\u00e9 encontrado: {filename}",
    download_file       = "Descargando: {filename}",
    download_done       = "Completado: {filename}",
    server_down         = "Servidor CHIRPS no disponible (data.chc.ucsb.edu). Verifique su conexi\u00f3n y ejecute de nuevo m\u00e1s tarde; los meses completos quedan en cach\u00e9.",
    download_error      = "Error al descargar {filename}: {err}",
    parquet_hit         = "Cach\u00e9 Parquet: {filename}",
    parquet_write_warn  = "No se pudo guardar cach\u00e9 Parquet: {filename}",
    extract_warn        = "No se pudo procesar {filename}.",
    no_data             = "No se extrajo ning\u00fan dato correctamente.",
    agg_start           = "Agregando a {n_mun} municipio(s)...",
    agg_done            = "Completo: {n_rows} observaciones ({n_mun} municipios).",
    done_paths          = "{n} archivo(s) GeoTIFF disponible(s) en cach\u00e9.",
    done_raster         = "{n} capa(s) r\u00e1ster cargada(s) en memoria."
  )
)
