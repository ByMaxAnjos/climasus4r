# \u2500\u2500 NSE variable declarations \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
utils::globalVariables(c(
  "code_muni", "date", "value", "n_files", "n_rows",
  "filename", "bad", "valid", "err", "year_val"
))

# \u2500\u2500 Exported function \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500

#' Import GHAP High-Resolution Pollution Data for Brazilian Municipalities
#'
#' @description
#' `sus_grid_pollution_ghap()` downloads, crops, spatially aggregates, and
#' caches GHAP (GlobalHighAirPollutants) raster data to Brazilian
#' municipalities. No API key is required.
#'
#' GHAP provides AI-generated, seamless ground-level air pollutant fields at
#' 1 km (PM2.5, CO) and 10 km (O3) resolution. Files are downloaded as NetCDF
#' from Zenodo, cropped to Brazil, aggregated with area-weighted extraction,
#' and the result is stored as a Parquet cache for fast subsequent access.
#'
#' Available pollutants and temporal coverage:
#' \itemize{
#'   \item **PM2.5** (`"pm25"`) -- daily, monthly and annual (V2), 2000-2022, 1 km, \eqn{\mu g/m^3}
#'   \item **O3** (`"o3"`) -- annual only, 2000-2020, 10 km, ppb
#'   \item **CO** (`"co"`) -- annual only, 2019-2022, 1 km, mg/m\eqn{^3}
#'   \item **NO2** (`"no2"`) -- daily, monthly (2018-07 to 2022) and annual (2019-2022), 1 km, \eqn{\mu g/m^3}
#' }
#'
#' When `municipalities` is provided the function returns a `climasus_df` at
#' `stage = "climate"`, `type = "pollution_ghap"`, compatible with
#' [sus_climate_anomaly()], [sus_climate_aggregate()], and [sus_mod_dlnm()].
#'
#' @param pollutants Character vector, or the single string `"all"` (= all four below).
#'   Accepted: `"pm25"` (default), `"no2"`, `"o3"`, `"co"`; e.g.
#'   `c("pm25", "no2")`. Other values error.
#'
#' @param resolution Character scalar: `"daily"`, `"monthly"` (default) or `"annual"`
#'   (other values error). PM2.5 supports all three (daily/monthly V2: 2000-2022) and NO2 (daily/monthly
#'   2018-2022, V1; 2018 starts in July); O3 and CO are published annually
#'   only and always fall back to `"annual"` with a warning (the code is ready
#'   to enable their daily/monthly series once published: see `.ghap_records`).
#'   PM2.5 daily files are monthly ZIPs of ~3 GB (one NetCDF per day), so the
#'   first download is slow; they are cached. The first requested file of each
#'   year is probed: if it is unreachable, that year falls back to the annual
#'   product with a warning (annual value dated January 1st).
#'   The resolution actually used is recorded in `sus_meta(x, "resolution")`.
#'
#' @param years Numeric vector or `NULL`. Accepted forms: scalar (`2020`), range
#'   (`2018:2022`) or explicit vector (`c(2019, 2022)` = exactly those two
#'   years, NOT the range -- use `2019:2022`). Per pollutant (annual): PM2.5
#'   2000-2022, NO2 2019-2022, O3 2000-2020, CO 2019-2022 (daily/monthly: PM2.5
#'   2000-2022, NO2 2018-2022). Years unavailable for a pollutant are
#'   NOT an error: a warning is issued and they are dropped (a pollutant with no
#'   valid year is skipped). `NULL` (default) = all available years of each
#'   pollutant.
#'
#' @param months Numeric vector of months (1-12), e.g. `1:3`, `c(1, 7)`. Default
#'   `1:12`. Used for `"monthly"` and `"daily"` PM2.5/NO2 (ignored for annual
#'   products). Values outside 1-12 or `NA` error.
#'
#' @param municipalities Spatial units, or `NULL` (default). Accepted:
#'   \itemize{
#'     \item an `sf` polygon object (e.g. from [geobr::read_municipality()] or
#'       [geobr::read_census_tract()]); duplicated units are dropped;
#'     \item a `climasus_df` / data.frame **without geometry** containing
#'       `code_muni` (6 or 7 digits) or `code_tract` (`CD_SETOR`); polygons are
#'       fetched with `geobr` (2022 boundaries, cached under `cache_dir`).
#'   }
#'   If a tract column is present, aggregation is per census tract and the
#'   result has `code_tract` and `code_muni`; otherwise per municipality
#'   (`code_muni`). When provided, requires `terra` and `exactextractr`; a
#'   `climasus_df` is returned. If `NULL`, file paths or a `SpatRaster` are
#'   returned (see `raster_area`).
#'
#' @param raster_area Only used when `municipalities = NULL`. One of:
#'   \itemize{
#'     \item `FALSE` (default) -- return the character vector of cached
#'       file paths.
#'     \item `TRUE` -- return an in-memory `terra::SpatRaster`, full extent.
#'     \item an `sf` POLYGON object -- return the `SpatRaster` cropped and
#'       masked to that area.
#'     \item a 2-letter Brazilian state code (e.g. `"MT"`) -- auto-download
#'       the state boundary via `geobr` (cached) and crop/mask to it.
#'   }
#'   Ignored (file-path behavior takes precedence) if `municipalities` is
#'   provided.
#'
#'   The returned `SpatRaster` is the full time series: one layer per day
#'   (daily), month (monthly) or year (annual) and pollutant, named
#'   `<pollutant>_<YYYYMMDD>` with `terra::time()` set. Daily series are large
#'   (each monthly ZIP is ~3 GB and holds one NetCDF per day): give a small
#'   area (`sf` or state code) so layers are cropped as they are read.
#'
#' @param agg_fun Character scalar. Spatial aggregation for
#'   `exactextractr::exact_extract()`: `"mean"` (default, area-weighted), `"sum"`,
#'   `"median"`, `"min"` or `"max"`; other values error. Also names the output
#'   column (`<pollutant>_<agg_fun>`, e.g. `pm25_mean`).
#'
#' @param crop_brazil Logical scalar. Crop global rasters to Brazil's bounding box
#'   before extraction (lower memory). Default `TRUE`.
#'
#' @param use_cache Logical scalar. If `TRUE` (default), reuse downloaded NetCDF files
#'   and municipality-level Parquet caches; `FALSE` recomputes.
#'
#' @param cache_dir Character scalar. Root cache directory, with one sub-directory per
#'   pollutant. Default `"~/.climasus4r_cache/ghap"`.
#'
#' @param remote_subset Logical scalar. Default `TRUE`. For **daily** products
#'   (monthly ZIPs of ~3 GB), do not download the ZIP: read only the bounding
#'   box of the requested units, per day, straight from Zenodo with HTTP range
#'   requests (GDAL `/vsizip//vsicurl/`; the NetCDF files are chunked), about
#'   seconds per day instead of hours. Used only when `municipalities` or
#'   `raster_area` is given (the `raster_area = FALSE` file-path mode always
#'   downloads). A ZIP already in the cache is used locally. Set `FALSE` to
#'   force the full download. Monthly/annual files (60-90 MB) are always
#'   downloaded and cached.
#'
#' @param geotiff_path Character scalar or `NULL` (default). Only used in raster
#'   mode (`municipalities = NULL` and `raster_area` not `FALSE`): path of a
#'   multi-band GeoTIFF (`.tif` appended if missing) where the full time-series
#'   stack is written. Bands are named `<pollutant>_<YYYYMMDD>` (one per day,
#'   month or year, per `resolution`). The `SpatRaster` is also returned.
#'
#' @param lang Character scalar. Message language: `"pt"` (default), `"en"` or
#'   `"es"`; other values error.
#'
#' @param verbose Logical scalar. Print progress messages. Default `TRUE`.
#'
#' @inheritParams sus_grid_era5
#' @return
#' \itemize{
#'   \item If `municipalities` is provided: a `climasus_df` tibble with
#'     columns `code_muni`, `date`, and one column per pollutant (e.g.,
#'     `pm25_mean`, `o3_mean`). Metadata: `stage = "climate"`,
#'     `type = "pollution_ghap"`.
#'   \item If `municipalities = NULL`: a named character vector of paths to
#'     the cached NetCDF files, or, per `raster_area`, an in-memory
#'     `terra::SpatRaster` time series (one layer per day/month/year and
#'     pollutant, see `raster_area`), optionally cropped and masked to an
#'     area of interest and written to `geotiff_path`.
#' }
#'
#' @section Data source:
#' Wei, J. et al. (2023). Estimating 1-km-resolution PM2.5 concentrations
#' across China using the space-time random forest approach.
#' *Remote Sensing of Environment*, 231, 111221.
#' DOI: \doi{10.5281/zenodo.10800980}\cr
#' Wei, J. et al. GlobalHighAirPollutants (GHAP) v2. Zenodo. CC-BY 4.0.\cr
#' PM2.5: \doi{10.5281/zenodo.10800980} |
#' O3: \doi{10.5281/zenodo.10208188} |
#' CO: \doi{10.5281/zenodo.14207363}
#'
#' @section Packages required:
#' Spatial aggregation requires `terra` and `exactextractr` (both in
#' `Suggests`). The Parquet cache requires `arrow` (in `Imports`).
#' Install with `install.packages(c("terra", "exactextractr"))`.
#'
#' @examples
#' \dontrun{
#' library(geobr)
#' mt_mun <- read_municipality(code_muni = "MT", year = 2020)
#'
#' # PM2.5 for Mato Grosso, 2020 (monthly V2 NetCDF files)
#' ghap <- sus_grid_pollution_ghap(
#'   pollutants    = "pm25",
#'   resolution    = "monthly",
#'   years         = 2020,
#'   months        = 1:3,
#'   municipalities = mt_mun,
#'   lang          = "pt"
#' )
#'
#' sus_meta(ghap, "stage")  # "climate"
#' sus_meta(ghap, "type")   # "pollution_ghap"
#'
#' # O3 annual, all available years
#' ghap_o3 <- sus_grid_pollution_ghap(
#'   pollutants    = "o3",
#'   resolution    = "annual",
#'   municipalities = mt_mun,
#'   lang          = "en"
#' )
#' }
#'
#' @seealso [sus_grid_pollution_cams()], [sus_grid_pollution_merra2()],
#'   [sus_grid_era5()], [sus_grid_join()], [sus_grid_plot()],
#'   [sus_climate_anomaly()], [sus_climate_aggregate()], [sus_mod_dlnm()]
#'
#' @export
#' @importFrom rlang .data is_installed
#' @importFrom dplyr filter select rename mutate bind_rows full_join join_by
#' @importFrom cli cli_h1 cli_alert_info cli_alert_success cli_alert_warning cli_abort
#' @importFrom lubridate year
#' @importFrom tibble as_tibble
sus_grid_pollution_ghap <- function(
    pollutants    = "pm25",
    resolution    = "monthly",
    years         = NULL,
    months        = 1:12,
    municipalities = NULL,
    raster_area   = FALSE,
    agg_fun       = "mean",
    crop_brazil   = TRUE,
    use_cache     = TRUE,
    cache_dir     = "~/.climasus4r_cache/ghap",
    remote_subset = TRUE,
    geotiff_path  = NULL,
    lang          = "pt",
    verbose       = TRUE,
    time_unit = NULL) {
  if (!is.null(time_unit)) {
    return(.with_time_unit(sys.function(), match.call(), parent.frame(),
                           time_unit, switch(resolution[1], daily = "day", annual = "year", "month"), lang))
  }

  # \u2500\u2500 1. Validation \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500

  if (!is.character(lang) || length(lang) != 1 || !lang %in% c("pt", "en", "es")) {
    cli::cli_abort("{.arg lang} must be 'pt', 'en', or 'es'.")
  }
  msg <- .ghap_msgs[[lang]]

  # Pollutants
  valid_pollutants <- c("pm25", "no2", "o3", "co")
  if (identical(pollutants, "all")) {
    pollutants <- valid_pollutants
  } else {
    if (!is.character(pollutants) || length(pollutants) == 0) {
      cli::cli_abort(msg$invalid_pollutants_type)
    }
    pollutants <- unique(tolower(pollutants))
    bad <- paste(setdiff(pollutants, valid_pollutants), collapse = ", ")
    if (nchar(bad) > 0) {
      valid <- paste(valid_pollutants, collapse = ", ")
      cli::cli_abort(msg$invalid_pollutants)
    }
    if (length(pollutants) == 0) {
      cli::cli_abort(msg$no_pollutants)
    }
  }

  # Resolution
  valid_res <- c("daily", "monthly", "annual")
  if (length(resolution) != 1 || !resolution %in% valid_res) {
    bad   <- paste(setdiff(resolution, valid_res), collapse = ", ")
    valid <- paste(valid_res, collapse = ", ")
    cli::cli_abort(msg$invalid_resolution)
  }

  # Months
  if (!is.numeric(months) || any(is.na(months)) ||
      any(months < 1 | months > 12)) {
    cli::cli_abort(msg$invalid_months)
  }
  months <- sort(as.integer(unique(months)))

  # Municipalities
  if (!is.null(municipalities)) {
    if (!requireNamespace("sf", quietly = TRUE)) cli::cli_abort(msg$need_sf)
    if (!inherits(municipalities, "sf") && !is.data.frame(municipalities)) {
      cli::cli_abort(msg$muni_not_sf)
    }
    rlang::check_installed("terra",
      reason = "to read GHAP NetCDF raster files")
    rlang::check_installed("exactextractr",
      reason = "to aggregate rasters to municipality polygons")
  } else if (!isFALSE(raster_area)) {
    rlang::check_installed("terra",
      reason = "to build the in-memory SpatRaster")
  }

  valid_agg <- c("mean", "sum", "median", "min", "max")
  if (!is.character(agg_fun) || length(agg_fun) != 1 ||
      !agg_fun %in% valid_agg) {
    valid <- paste(valid_agg, collapse = ", ")
    cli::cli_abort(msg$invalid_agg)
  }

  if (!is.logical(use_cache) || length(use_cache) != 1) {
    cli::cli_abort(msg$invalid_use_cache)
  }
  if (!is.character(cache_dir) || nchar(trimws(cache_dir)) == 0) {
    cli::cli_abort(msg$invalid_cache_dir)
  }
  cache_dir <- normalizePath(cache_dir, mustWork = FALSE)

  # \u2500\u2500 2. Build download manifest \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  # Auto-adjust resolution for pollutants that only have annual data
  # PM2.5 V2 has daily (ZIP), monthly and annual files; O3/CO are annual only
  manifest_rows <- list()
  # Normalise `municipalities` (sf, or climasus_df/data.frame with code_muni /
  # code_tract) into an sf of unique units; id_mode is "muni" or "tract".
  id_mode <- "muni"
  if (!is.null(municipalities)) {
    prep <- .ghap_prepare_units(municipalities, cache_dir, use_cache, verbose, msg)
    municipalities <- prep$units
    id_mode        <- prep$id_mode
  }
  # Parquet cache key: unit ids + agg + crop (see .grid_cache_key)
  ckey <- .grid_cache_key(
    if (!is.null(municipalities)) municipalities$code_muni,
    agg_fun = agg_fun, crop_brazil = crop_brazil, grid = "nominal001")

  remote_use <- isTRUE(remote_subset) &&
    (!is.null(municipalities) || !isFALSE(raster_area))

  for (p in pollutants) {
    p_res <- resolution
    # O3 and CO only exist as annual products; PM2.5 also has daily/monthly
    # (attempted below, with a per-year fallback to annual if unreachable).
    if (is.null(.ghap_avail_years[[p]][[p_res]])) {
      cli::cli_alert_warning(
        glue::glue(msg$fallback_annual, pollutant = toupper(p)))
      p_res <- "annual"
    }

    # Determine available years for this pollutant x resolution
    avail_years <- .ghap_avail_years[[p]][[p_res]]
    if (is.null(years)) {
      req_years <- avail_years
    } else {
      req_years <- as.integer(years)
      bad_y <- req_years[!req_years %in% avail_years]
      if (length(bad_y) > 0) {
        cli::cli_alert_warning(
          glue::glue(msg$years_unavail,
                     pollutant = toupper(p),
                     bad_years = paste(bad_y, collapse = ", "),
                     avail     = paste(range(avail_years), collapse = "-")))
        req_years <- intersect(req_years, avail_years)
        if (length(req_years) == 0) next
      }
    }

    for (yr in req_years) {
      yr_res <- p_res
      yr_months <- months[months >= .ghap_first_month(p, yr)]
      if (yr_res != "annual" && length(yr_months) == 0) {
        cli::cli_alert_warning(glue::glue(
          msg$no_months, pollutant = toupper(p), year = yr,
          first = .ghap_first_month(p, yr)))
        next
      }
      if (yr_res != "annual") {
        # Probe the first requested file; if unreachable, use the annual product.
        mo1  <- yr_months[1]
        info <- .ghap_file_info(p, yr_res, yr, mo1)
        cp   <- if (yr_res == "daily") file.path(cache_dir, p, "daily", info$filename)
                else file.path(cache_dir, p, info$filename)
        remote_ok <- FALSE
        if (file.exists(cp) && !.ghap_is_data_file(cp)) {
          cli::cli_alert_warning(glue::glue(msg$cache_corrupt, filename = basename(cp)))
          unlink(cp)
        }
        if (yr_res == "daily" && remote_use && !file.exists(cp)) {
          remote_ok <- .ghap_remote_ok(info)
        } else {
          .ghap_download_file(info$url, cp, use_cache, verbose, msg, warn = FALSE)
        }
        if (!remote_ok && (!file.exists(cp) || file.size(cp) == 0)) {
          cli::cli_alert_warning(glue::glue(
            msg$src_unavail, pollutant = toupper(p), year = yr, resolution = yr_res))
          yr_res <- "annual"
          if (!yr %in% .ghap_avail_years[[p]][["annual"]]) {
            cli::cli_alert_warning(glue::glue(
              msg$no_annual, pollutant = toupper(p), year = yr))
            next
          }
        }
      }
      if (yr_res == "daily") {
        for (mo in yr_months) {
          info    <- .ghap_file_info(p, "daily", yr, mo)
          out_col <- paste0(p, "_", agg_fun)
          manifest_rows[[length(manifest_rows) + 1]] <- c(
            pollutant  = p,
            resolution = "daily",
            year       = as.character(yr),
            month      = sprintf("%02d", mo),
            filename   = info$filename,
            record_id  = info$record_id,
            url        = info$url,
            out_col    = out_col,
            # cache_nc holds the ZIP; Parquet cache is per-month (all days in month)
            cache_nc   = file.path(cache_dir, p, "daily", info$filename),
            cache_pq   = file.path(cache_dir, p, "parquet",
                                   paste0(p, "_daily_", yr,
                                          sprintf("%02d", mo), "_", ckey, ".parquet"))
          )
        }
      } else if (yr_res == "monthly") {
        for (mo in yr_months) {
          info   <- .ghap_file_info(p, "monthly", yr, mo)
          out_col <- paste0(p, "_", agg_fun)
          manifest_rows[[length(manifest_rows) + 1]] <- c(
            pollutant  = p,
            resolution = "monthly",
            year       = as.character(yr),
            month      = sprintf("%02d", mo),
            filename   = info$filename,
            record_id  = info$record_id,
            url        = info$url,
            out_col    = out_col,
            cache_nc   = file.path(cache_dir, p, info$filename),
            cache_pq   = file.path(cache_dir, p, "parquet",
                                   paste0(p, "_", yr, sprintf("%02d", mo), "_", ckey, ".parquet"))
          )
        }
      } else {
        info    <- .ghap_file_info(p, "annual", yr, NA_integer_)
        out_col <- paste0(p, "_", agg_fun)
        manifest_rows[[length(manifest_rows) + 1]] <- c(
          pollutant  = p,
          resolution = "annual",
          year       = as.character(yr),
          month      = NA_character_,
          filename   = info$filename,
          record_id  = info$record_id,
          url        = info$url,
          out_col    = out_col,
          cache_nc   = file.path(cache_dir, p, info$filename),
          cache_pq   = file.path(cache_dir, p, "parquet",
                                 paste0(p, "_", yr, "_annual_", ckey, ".parquet"))
        )
      }
    }
  }

  if (length(manifest_rows) == 0) {
    cli::cli_abort(msg$no_data_to_download)
  }

  manifest <- do.call(rbind, lapply(manifest_rows, function(r) as.data.frame(as.list(r),
                                     stringsAsFactors = FALSE)))

  n_files <- nrow(manifest)
  # Drop incomplete/corrupt cached files (e.g. interrupted ZIP downloads) so
  # they are re-downloaded or read remotely instead of failing at unzip().
  # A *.part file marks a download still in progress and is never touched.
  for (cp_i in unique(manifest$cache_nc)) {
    if (file.exists(cp_i) && !.ghap_is_data_file(cp_i)) {
      cli::cli_alert_warning(glue::glue(msg$cache_corrupt, filename = basename(cp_i)))
      unlink(cp_i)
    }
  }
  if (verbose) {
    cli::cli_h1(msg$title)
    cli::cli_alert_info(glue::glue(msg$download_start, n_files = n_files))
  }

  # \u2500\u2500 3. If municipalities provided: check Parquet cache first \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  # Returns early from Parquet if all requested files are already cached
  if (!is.null(municipalities) && use_cache) {
    all_cached <- all(file.exists(manifest$cache_pq))
    if (all_cached) {
      if (verbose) {
        cli::cli_alert_success(msg$parquet_cache_hit)
      }
      return(.ghap_build_result_from_parquet(manifest, id_mode, pollutants,
                                             resolution, agg_fun, verbose, msg))
    }
  }

  # \u2500\u2500 4. Download NetCDF files (with cache) \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  for (i in seq_len(n_files)) {
    if (remote_use && manifest$resolution[i] == "daily" &&
        !file.exists(manifest$cache_nc[i])) next   # read remotely, no download
    .ghap_download_file(
      url        = manifest$url[i],
      cache_path = manifest$cache_nc[i],
      use_cache  = use_cache,
      verbose    = verbose,
      msg        = msg
    )
  }

  # \u2500\u2500 5. If no municipalities: return file paths (or raster) \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  if (is.null(municipalities)) {
    if (!isFALSE(raster_area)) {
      area_vect <- .sus_grid_resolve_area(
        raster_area, "EPSG:4326", cache_dir, use_cache, lang, verbose
      )
      r_stack <- .ghap_paths_to_raster(manifest, crop_brazil, area_vect, verbose, msg,
                                       remote_use = remote_use)
      if (!is.null(geotiff_path)) {
        .ghap_write_geotiff(r_stack, geotiff_path)
        if (verbose) cli::cli_alert_success(
          glue::glue(msg$geotiff_written, path = geotiff_path))
      }
      if (verbose) {
        cli::cli_alert_success(glue::glue(msg$done_raster, n = terra::nlyr(r_stack)))
      }
      return(r_stack)
    }
    paths <- stats::setNames(
      manifest$cache_nc,
      paste(manifest$pollutant, manifest$year,
            ifelse(is.na(manifest$month), "annual", manifest$month), sep = "_")
    )
    if (verbose) {
      cli::cli_alert_success(glue::glue(msg$done_paths, n = n_files))
    }
    return(paths)
  }

  # \u2500\u2500 6. Prepare municipalities \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  # `municipalities` was already normalised by .ghap_prepare_units():
  # unique units, EPSG:4326, primary id in `code_muni` (tract code if id_mode = "tract").

  # Brazil bounding box used to crop before aggregation (pixel -> WGS84 via .ghap_read_and_fix)
  brazil_bbox <- if (crop_brazil) terra::ext(-75, -28, -35, 6) else NULL

  n_mun <- nrow(municipalities)
  if (verbose) {
    cli::cli_alert_info(glue::glue(msg$agg_start, n_mun = n_mun))
  }

  # \u2500\u2500 7. Extract raster -> polygons for each file \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  result_list <- vector("list", n_files)

  for (i in seq_len(n_files)) {
    nc_path    <- manifest$cache_nc[i]
    pq_path    <- manifest$cache_pq[i]
    out_col    <- manifest$out_col[i]
    pollutant  <- manifest$pollutant[i]
    yr         <- as.integer(manifest$year[i])
    mo_str     <- manifest$month[i]

    is_remote <- remote_use && manifest$resolution[i] == "daily" &&
      !is.na(nc_path) && !file.exists(nc_path)
    if (!is_remote && (is.na(nc_path) || !file.exists(nc_path))) {
      cli::cli_alert_warning(
        glue::glue(msg$skip_missing, filename = manifest$filename[i]))
      next
    }

    # Check Parquet cache for this specific file
    if (use_cache && file.exists(pq_path) && file.size(pq_path) > 0) {
      if (verbose) {
        cli::cli_alert_success(
          glue::glue(msg$parquet_hit, filename = basename(pq_path)))
      }
      result_list[[i]] <- .read_parquet_smart(pq_path)
      next
    }

    df_i <- tryCatch({
      bb <- if (!is.null(brazil_bbox)) as.vector(brazil_bbox) else
              c(-180, 180, -90, 90)

      # \u2500\u2500 Daily ZIP branch \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
      if (is_remote) {
        df_i <- .ghap_extract_daily_remote(
          info_row = manifest[i, ], units = municipalities,
          agg_fun = agg_fun, out_col = out_col, verbose = verbose, msg = msg)
        df_i
      } else if (endsWith(nc_path, ".zip")) {
        df_i <- .ghap_extract_daily_zip(
          zip_path   = nc_path,
          municipalities = municipalities,
          bb         = bb,
          agg_fun    = agg_fun,
          out_col    = out_col,
          yr         = yr,
          mo_str     = mo_str,
          verbose    = verbose,
          msg        = msg
        )
        df_i
      } else {
      # \u2500\u2500 Monthly / annual NetCDF branch \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
      r  <- .ghap_read_and_fix(nc_path,
                                xmin = bb[1], xmax = bb[2],
                                ymin = bb[3], ymax = bb[4])

      # Detect variable layer (first non-auxiliary layer)
      nlyr_r <- terra::nlyr(r)
      if (nlyr_r > 1) {
        # Use all layers (one per day for monthly files)
        layer_dates <- tryCatch(as.Date(terra::time(r)), error = function(e) NULL)
      } else {
        layer_dates <- NULL
      }

      # Area-weighted extraction
      agg_result <- exactextractr::exact_extract(
        x        = r,
        y        = municipalities,
        fun      = agg_fun,
        progress = FALSE
      )

      # agg_result: nrow(municipalities) rows x nlyr(r) columns
      # named "{agg_fun}" (single layer) or "{agg_fun}.{layer_name}" (multi)
      agg_df <- as.data.frame(agg_result)
      agg_df$code_muni <- municipalities$code_muni

      # Build output -- handle single vs multi-layer
      if (nlyr_r == 1) {
        val_col <- names(agg_df)[1]
        out_df  <- data.frame(
          code_muni = agg_df$code_muni,
          date      = if (!is.null(layer_dates)) layer_dates[1]
                      else as.Date(paste0(yr, "-",
                                          if (!is.na(mo_str)) mo_str else "01",
                                          "-01")),
          stringsAsFactors = FALSE
        )
        out_df[[out_col]] <- agg_df[[val_col]]
        out_df
      } else {
        # Multi-layer (daily within a monthly file or multiple bands)
        date_cols <- names(agg_df)[names(agg_df) != "code_muni"]
        out_long  <- tidyr::pivot_longer(
          agg_df,
          cols      = dplyr::all_of(date_cols),
          names_to  = "layer_name",
          values_to = out_col
        )
        if (!is.null(layer_dates) && length(layer_dates) == nlyr_r) {
          # Map layer index to date
          layer_idx     <- match(out_long$layer_name,
                                 paste0(agg_fun, ".", names(r)))
          out_long$date <- layer_dates[layer_idx]
          out_long$date[is.na(out_long$date)] <- as.Date(
            paste0(yr, "-", if (!is.na(mo_str)) mo_str else "01", "-01"))
        } else {
          out_long$date <- as.Date(
            paste0(yr, "-", if (!is.na(mo_str)) mo_str else "01", "-01"))
        }
        out_long$layer_name <- NULL
        as.data.frame(out_long[, c("code_muni", "date", out_col)])
      }
      }  # end else (monthly/annual branch)
    }, error = function(e) {
      cli::cli_warn(c(
        glue::glue(msg$extract_warn, filename = manifest$filename[i]),
        "i" = .ghap_esc(conditionMessage(e))
      ))
      NULL
    })

    if (!is.null(df_i)) {
      # Save to Parquet cache
      pq_dir <- dirname(pq_path)
      if (!dir.exists(pq_dir)) {
        dir.create(pq_dir, recursive = TRUE, showWarnings = FALSE)
      }
      tryCatch(
        .write_parquet_smart(df_i, pq_path),
        error = function(e) {
          cli::cli_alert_warning(
            glue::glue(msg$parquet_write_warn, filename = basename(pq_path)))
        }
      )
      result_list[[i]] <- df_i
    }
  }

  # \u2500\u2500 8. Merge all results \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  result_list <- result_list[!vapply(result_list, is.null, logical(1))]
  if (length(result_list) == 0) {
    cli::cli_abort(msg$no_data)
  }

  result <- .ghap_bind_results(result_list)
  result <- result[order(result$code_muni, result$date), ]
  rownames(result) <- NULL
  result <- .ghap_finalize_ids(tibble::as_tibble(result), id_mode)
  res_used <- unique(manifest$resolution)

  n_rows <- nrow(result)
  if (verbose) {
    cli::cli_alert_success(
      glue::glue(msg$agg_done, n_rows = n_rows, n_mun = n_mun))
  }

  # \u2500\u2500 9. Build climasus_df \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  meta <- list(
    system  = NULL,
    stage   = "climate",
    type    = "pollution_ghap",
    spatial = FALSE,
    temporal = list(
      start  = min(result$date, na.rm = TRUE),
      end    = max(result$date, na.rm = TRUE),
      unit   = if ("daily" %in% res_used) "day"
               else if ("monthly" %in% res_used) "month" else "year",
      source = "zenodo_ghap"
    ),
    created          = Sys.time(),
    modified         = Sys.time(),
    pollutants       = pollutants,
    resolution       = if (length(res_used) == 1) res_used else resolution,
    spatial_unit     = if (id_mode == "tract") "census_tract" else "municipality",
    n_municipalities = n_mun,
    n_observations   = n_rows,
    agg_fun          = agg_fun,
    history          = sprintf(
      "[%s] sus_grid_pollution_ghap(): %d pollutant(s), res=%s, %d obs",
      format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
      length(pollutants), resolution, n_rows
    ),
    user = list()
  )

  base_classes <- setdiff(class(result), "climasus_df")
  structure(result, sus_meta = meta, class = c("climasus_df", base_classes))
}


# \u2500\u2500 Internal constants \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500

#' Retry a remote read a few times (HTTP range reads fail intermittently)
#' @keywords internal
#' @noRd
.ghap_retry <- function(expr_fn, tries = 4) {
  for (k in seq_len(tries)) {
    out <- tryCatch(expr_fn(), error = function(e) e)
    if (!inherits(out, "error")) return(out)
    if (k < tries) Sys.sleep(2 * k)
  }
  stop(out)
}

#' Escape braces so cli does not glue-parse paths/messages
#' @keywords internal
#' @noRd
.ghap_esc <- function(x) gsub("([{}])", "\\1\\1", x)

#' Nominal GHAP grid: global, 0.01 deg (1 km) / 0.1 deg (10 km), cell CENTRES at
#' -180 + k*res (lon) and 90 - k*res (lat). The `lon`/`lat` variables inside the
#' files are float32 accumulations that drift (lon ends near 179.79 instead of
#' 179.99; ~8 km off over Brazil), so the georeference stored by GDAL is NOT
#' trusted: the extent is always rebuilt from the raster dimensions.
#' @keywords internal
#' @noRd
.ghap_nominal_ext <- function(r) {
  rx <- 360 / terra::ncol(r)
  ry <- 180 / terra::nrow(r)
  terra::ext(-180 - rx / 2, 180 - rx / 2, -90 + ry / 2, 90 + ry / 2)
}

#' Read a GHAP NetCDF (local path or `/vsi*` remote path), assign the nominal
#' grid, crop to bbox (lazy window read) and return a WGS84 SpatRaster.
#' Remote files are read with the HDF5 driver: raw integers, so the
#' `scale_factor` is applied here (`scale`, default read from the file).
#' @keywords internal
#' @noRd
.ghap_read_and_fix <- function(nc_path, xmin = -75, xmax = -28,
                                ymin = -35, ymax = 6, scale = NULL) {
  remote <- grepl("^/vsi", nc_path)
  r <- suppressWarnings(terra::rast(nc_path))
  terra::ext(r) <- .ghap_nominal_ext(r)
  terra::crs(r) <- "EPSG:4326"
  r <- terra::crop(r, terra::ext(xmin, xmax, ymin, ymax), snap = "out")
  if (remote) {
    if (is.null(scale)) scale <- .ghap_remote_scale(nc_path)
    r <- r * scale
  }
  r
}

#' scale_factor of a remote NetCDF (HDF5 driver); 0.1 if it cannot be read
#' @keywords internal
#' @noRd
.ghap_remote_scale <- function(path) {
  old <- Sys.getenv("GDAL_SKIP", unset = NA)
  Sys.setenv(GDAL_SKIP = "netCDF")
  on.exit(if (is.na(old)) Sys.unsetenv("GDAL_SKIP") else Sys.setenv(GDAL_SKIP = old),
          add = TRUE)
  d <- tryCatch(terra::describe(path), error = function(e) character(0))
  m <- grep("scale_factor=", d, value = TRUE)
  v <- suppressWarnings(as.numeric(sub(".*scale_factor=", "", m[1])))
  if (length(v) == 0 || is.na(v)) 0.1 else v
}

#' /vsizip//vsicurl path of the daily NetCDF for `date` inside a monthly ZIP
#' @keywords internal
#' @noRd
.ghap_remote_day_path <- function(url, zip_filename, date) {
  parts <- strsplit(sub("\\.zip$", "", zip_filename), "_")[[1]]
  parts[4] <- format(date, "%Y%m%d")
  sprintf("/vsizip/{/vsicurl/%s}/%s.nc", url, paste(parts, collapse = "_"))
}

#' Can the first day of a daily ZIP be opened remotely?
#' @keywords internal
#' @noRd
.ghap_remote_ok <- function(info) {
  ym <- regmatches(info$filename, regexpr("[0-9]{6}", info$filename))
  d1 <- as.Date(paste0(ym, "01"), "%Y%m%d")
  pth <- .ghap_remote_day_path(info$url, info$filename, d1)
  r <- tryCatch(suppressWarnings(terra::rast(pth)), error = function(e) NULL)
  !is.null(r) && terra::nrow(r) >= 1800
}

#' Month days from a manifest row
#' @keywords internal
#' @noRd
.ghap_row_days <- function(row) {
  d1 <- as.Date(sprintf("%s-%s-01", row$year, row$month))
  seq(d1, by = "day", length.out = as.integer(format(seq(d1, by = "month", length.out = 2)[2] - 1, "%d")))
}

#' Daily extraction straight from Zenodo (no ZIP download): per day, only the
#' bounding box of `units` is read via HTTP range requests.
#' @keywords internal
#' @noRd
.ghap_extract_daily_remote <- function(info_row, units, agg_fun, out_col, verbose, msg) {
  bbx <- as.numeric(sf::st_bbox(units))   # xmin, ymin, xmax, ymax
  pad <- 0.02
  bb  <- c(bbx[1] - pad, bbx[3] + pad, bbx[2] - pad, bbx[4] + pad)
  days <- .ghap_row_days(info_row)
  if (verbose) cli::cli_alert_info(glue::glue(
    msg$remote_daily, n_days = length(days),
    month = paste0(info_row$year, "-", info_row$month)))
  scale <- NULL
  dfs <- lapply(days, function(d) {
    tryCatch({
      pth <- .ghap_remote_day_path(info_row$url, info_row$filename, d)
      if (is.null(scale)) scale <<- .ghap_retry(function() .ghap_remote_scale(pth), 1)
      r <- .ghap_retry(function() {
        x <- .ghap_read_and_fix(pth, bb[1], bb[2], bb[3], bb[4], scale = scale)
        terra::values(x) <- terra::values(x)   # force the read inside the retry
        x
      })
      a <- as.data.frame(exactextractr::exact_extract(
        r, units, fun = agg_fun, progress = FALSE))
      out <- data.frame(code_muni = units$code_muni, date = d, stringsAsFactors = FALSE)
      out[[out_col]] <- a[[1]]
      out
    }, error = function(e) {
      cli::cli_warn(c(glue::glue(msg$extract_warn, filename = format(d)),
                      "i" = .ghap_esc(conditionMessage(e))))
      NULL
    })
  })
  dfs <- dfs[!vapply(dfs, is.null, logical(1))]
  if (length(dfs) == 0) return(NULL)
  do.call(rbind, dfs)
}

#' Daily raster time series straight from Zenodo (area window only)
#' @keywords internal
#' @noRd
.ghap_remote_to_raster <- function(row, bb, area_vect, pollutant) {
  if (!is.null(area_vect)) {
    e <- as.vector(terra::ext(area_vect))   # xmin, xmax, ymin, ymax
    bb <- c(e[1] - 0.02, e[2] + 0.02, e[3] - 0.02, e[4] + 0.02)
  }
  days <- .ghap_row_days(row)
  scale <- NULL
  cli::cli_alert_info(sprintf("%s %s-%s: reading %d daily layers (area window, HTTP range reads)...",
                              pollutant, row$year, row$month, length(days)))
  lyr <- lapply(days, function(d) {
    tryCatch({
      pth <- .ghap_remote_day_path(row$url, row$filename, d)
      if (is.null(scale)) scale <<- .ghap_retry(function() .ghap_remote_scale(pth), 1)
      r <- .ghap_retry(function() {
        x <- .ghap_read_and_fix(pth, bb[1], bb[2], bb[3], bb[4], scale = scale)
        terra::values(x) <- terra::values(x)
        x
      })
      r <- .sus_grid_crop_mask(r, area_vect)
      names(r) <- paste0(pollutant, "_", format(d, "%Y%m%d"))
      terra::time(r) <- d
      r
    }, error = function(e) NULL)
  })
  lyr <- lyr[!vapply(lyr, is.null, logical(1))]
  if (length(lyr) == 0) return(NULL)
  do.call(c, lyr)
}

#' Extract and aggregate all daily NC files from a monthly GHAP ZIP
#'
#' Downloads are ~3 GB per ZIP. After aggregation the daily NC files are
#' deleted from the temp directory to free disk space; the ZIP is kept in
#' cache for future calls so the full extraction is only done once.
#' @keywords internal
#' @noRd
.ghap_extract_daily_zip <- function(zip_path, municipalities, bb,
                                     agg_fun, out_col, yr, mo_str,
                                     verbose, msg) {
  tmp_dir <- file.path(tempdir(), paste0("ghap_", basename(zip_path)))
  dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  if (verbose) {
    cli::cli_alert_info(
      glue::glue(msg$zip_extract, filename = basename(zip_path)))
  }

  # Extract ZIP
  tryCatch(
    utils::unzip(zip_path, exdir = tmp_dir, overwrite = TRUE),
    error = function(e) cli::cli_abort(
      c(glue::glue(msg$zip_error, filename = basename(zip_path)),
        "i" = .ghap_esc(conditionMessage(e))))
  )

  # Find daily NC files inside the extracted dir
  nc_files <- list.files(tmp_dir, pattern = "\\.nc$",
                          full.names = TRUE, recursive = TRUE)
  # Sort by filename (date embedded in name: YYYYMMDD)
  nc_files <- sort(nc_files)

  if (length(nc_files) == 0) {
    cli::cli_warn(glue::glue(msg$zip_no_nc, filename = basename(zip_path)))
    return(NULL)
  }

  if (verbose) {
    cli::cli_alert_info(
      glue::glue(msg$daily_processing,
                 n_days = length(nc_files),
                 month  = paste0(yr, "-", mo_str)))
  }

  # Process each daily NC: fix CRS, extract, collect
  day_dfs <- lapply(nc_files, function(nc_path) {
    tryCatch({
      r <- .ghap_read_and_fix(nc_path,
                               xmin = bb[1], xmax = bb[2],
                               ymin = bb[3], ymax = bb[4])

      # Parse date from filename: GHAP_PM2.5_D1K_YYYYMMDD_V2.nc
      bn    <- tools::file_path_sans_ext(basename(nc_path))
      parts <- strsplit(bn, "_")[[1]]
      # Date part is 8-digit YYYYMMDD in position 4 (0-indexed: parts[4])
      date_str <- parts[grepl("^\\d{8}$", parts)]
      day_date <- if (length(date_str) == 1) {
        as.Date(date_str, format = "%Y%m%d")
      } else {
        as.Date(paste0(yr, "-", mo_str, "-01"))  # fallback
      }

      agg_result <- exactextractr::exact_extract(
        x = r, y = municipalities, fun = agg_fun, progress = FALSE)

      agg_df           <- as.data.frame(agg_result)
      agg_df$code_muni <- municipalities$code_muni

      val_col          <- names(agg_df)[names(agg_df) != "code_muni"][1]
      out_df           <- data.frame(
        code_muni = agg_df$code_muni,
        date      = day_date,
        stringsAsFactors = FALSE
      )
      out_df[[out_col]] <- agg_df[[val_col]]
      out_df
    }, error = function(e) {
      cli::cli_warn(c(
        glue::glue(msg$extract_warn, filename = basename(nc_path)),
        "i" = .ghap_esc(conditionMessage(e))))
      NULL
    })
  })

  day_dfs <- day_dfs[!vapply(day_dfs, is.null, logical(1))]
  if (length(day_dfs) == 0) return(NULL)
  do.call(rbind, day_dfs)
}

#' Read ALL daily NetCDF files of a monthly GHAP ZIP as a SpatRaster
#'
#' One layer per day (`pm25_YYYYMMDD`, with `terra::time()` set); each layer is
#' cropped/masked to `area_vect` as soon as it is read to limit memory.
#' @keywords internal
#' @noRd
.ghap_zip_to_raster <- function(zip_path, bb, area_vect, pollutant) {
  tmp_dir <- file.path(tempdir(), paste0("ghap_rs_", basename(zip_path)))
  dir.create(tmp_dir, showWarnings = FALSE, recursive = TRUE)
  on.exit(unlink(tmp_dir, recursive = TRUE), add = TRUE)

  utils::unzip(zip_path, exdir = tmp_dir, overwrite = TRUE)
  nc_files <- sort(list.files(tmp_dir, pattern = "\\.nc$",
                              full.names = TRUE, recursive = TRUE))
  if (length(nc_files) == 0) return(NULL)

  lyr <- lapply(nc_files, function(f) {
    r <- .ghap_read_and_fix(f, xmin = bb[1], xmax = bb[2], ymin = bb[3], ymax = bb[4])
    r <- .sus_grid_crop_mask(r[[1]], area_vect)
    terra::values(r) <- terra::values(r)  # load into memory
    r
  })
  dts <- vapply(nc_files, function(f) {
    d <- regmatches(basename(f), regexpr("[0-9]{8}", basename(f)))
    if (length(d) == 1) format(as.Date(d, "%Y%m%d")) else NA_character_
  }, character(1))
  out <- terra::rast(lyr)
  names(out) <- paste0(pollutant, "_", gsub("-", "", dts))
  if (!anyNA(dts)) terra::time(out) <- as.Date(dts)
  out
}

#' Build an in-memory SpatRaster time series from cached GHAP files
#'
#' Daily ZIPs yield one layer per day, monthly files one layer per month,
#' annual files one layer per year (layer names `<pollutant>_<date>`;
#' `terra::time()` set). Layers are cropped/masked to `area_vect` when given.
#' Layers on a different grid (e.g. O3 at 10 km) are resampled to the first one.
#' @keywords internal
#' @noRd
.ghap_paths_to_raster <- function(manifest, crop_brazil, area_vect, verbose, msg,
                                  remote_use = FALSE) {
  bb <- if (isTRUE(crop_brazil)) as.vector(terra::ext(-75, -28, -35, 6)) else c(-180, 180, -90, 90)

  stacks <- vector("list", nrow(manifest))
  for (i in seq_len(nrow(manifest))) {
    nc_path <- manifest$cache_nc[i]
    is_remote <- remote_use && manifest$resolution[i] == "daily" && !file.exists(nc_path)
    if (!is_remote && (is.na(nc_path) || !file.exists(nc_path))) next
    pol    <- manifest$pollutant[i]
    yr     <- manifest$year[i]
    mo_str <- manifest$month[i]
    stacks[[i]] <- tryCatch({
      if (is_remote) {
        .ghap_remote_to_raster(manifest[i, ], bb, area_vect, pol)
      } else if (endsWith(nc_path, ".zip")) {
        .ghap_zip_to_raster(nc_path, bb, area_vect, pol)
      } else {
        r <- .ghap_read_and_fix(nc_path, xmin = bb[1], xmax = bb[2], ymin = bb[3], ymax = bb[4])
        r <- .sus_grid_crop_mask(r, area_vect)
        d <- as.Date(paste0(yr, "-", if (is.na(mo_str)) "01" else mo_str, "-01"))
        if (terra::nlyr(r) > 1) r <- r[[1]]
        names(r) <- paste0(pol, "_", format(d, "%Y%m%d"))
        terra::time(r) <- d
        r
      }
    }, error = function(e) {
      cli::cli_warn(c(
        glue::glue(msg$extract_warn, filename = basename(nc_path)),
        "i" = .ghap_esc(conditionMessage(e))))
      NULL
    })
  }
  stacks <- stacks[!vapply(stacks, is.null, logical(1))]
  if (length(stacks) == 0) cli::cli_abort(msg$no_data)

  ref <- stacks[[1]]
  stacks <- lapply(stacks, function(r) {
    if (terra::compareGeom(ref, r, stopOnError = FALSE)) r
    else terra::resample(r, ref, method = "near")
  })
  r_stack <- do.call(c, stacks)
  r_stack
}

#' Zenodo record IDs for GHAP, by pollutant and resolution
#' @keywords internal
#' @noRd
.ghap_records <- local({
  pm25_year <- c(
    "2000" = "21851441", "2001" = "21921036", "2002" = "21921038",
    "2003" = "21921041", "2004" = "21921043", "2005" = "21921045",
    "2006" = "21921047", "2007" = "21921049", "2008" = "21921051",
    "2009" = "21921053", "2010" = "21921055", "2011" = "21919864",
    "2012" = "21961613", "2013" = "21895946", "2014" = "21887945",
    "2015" = "21862154", "2016" = "21862242", "2017" = "21882427",
    "2018" = "21881606", "2019" = "21874560", "2020" = "21873781",
    "2021" = "21851962", "2022" = "18444913"
  )
  no2_year <- c(
    "2018" = "21831472", "2019" = "21807846", "2020" = "21789453",
    "2021" = "21783772", "2022" = "21777031"
  )
  # Each entry is a single Zenodo record id, or a named vector year -> id
  # (one record per year holding 12 daily ZIPs + 12 monthly NetCDF).
  # To enable daily/monthly for O3 or CO once published, add `daily`/`monthly`
  # entries here and the matching years in `.ghap_avail_years`.
  list(
    pm25 = list(annual = "21975240", monthly = pm25_year, daily = pm25_year),
    no2  = list(annual = no2_year,   monthly = no2_year,  daily = no2_year),
    o3   = list(annual = "10208188"),
    co   = list(annual = "14207363")
  )
})

#' Available years per pollutant per resolution
#' @keywords internal
#' @noRd
.ghap_avail_years <- list(
  pm25 = list(daily = 2000:2022, monthly = 2000:2022, annual = 2000:2022),
  no2  = list(daily = 2018:2022, monthly = 2018:2022, annual = 2019:2022),
  o3   = list(annual = 2000:2020),
  co   = list(annual = 2019:2022)
)

#' First published month per pollutant/year (NO2 2018 starts in July)
#' @keywords internal
#' @noRd
.ghap_first_month <- function(pollutant, year) {
  if (pollutant == "no2" && as.integer(year) == 2018L) 7L else 1L
}

#' Product version string per pollutant
#' @keywords internal
#' @noRd
.ghap_version <- c(pm25 = "V2", no2 = "V1", o3 = "V1", co = "V1")

#' Zenodo record id for a pollutant/resolution/year
#' @keywords internal
#' @noRd
.ghap_record_id <- function(pollutant, resolution, year) {
  x <- .ghap_records[[pollutant]][[resolution]]
  if (is.null(x)) return(NA_character_)
  if (is.null(names(x))) return(x[[1]])
  r <- x[as.character(year)]
  if (is.na(r)) NA_character_ else unname(r)
}

#' Resolution code in filenames per pollutant
#' @keywords internal
#' @noRd
.ghap_res_code <- c(pm25 = "1K", no2 = "1K", o3 = "1K", co = "1K")  # O3 actually 10km but named 1K in file

#' Build filename and download URL for one GHAP file
#' @keywords internal
#' @noRd
.ghap_file_info <- function(pollutant, resolution, year, month = NA_integer_) {
  p_fname  <- switch(pollutant,
    pm25 = "PM2.5", no2 = "NO2", o3 = "O3", co = "CO", toupper(pollutant))
  res_code <- .ghap_res_code[[pollutant]]
  ver      <- .ghap_version[[pollutant]]
  ym <- if (!is.na(month)) sprintf("%04d%02d", as.integer(year), as.integer(month))

  if (resolution == "daily" && !is.na(month)) {
    filename <- sprintf("GHAP_%s_D%s_%s_%s.zip", p_fname, res_code, ym, ver)  # one ZIP/month
  } else if (resolution == "monthly" && !is.na(month)) {
    filename <- sprintf("GHAP_%s_M%s_%s_%s.nc", p_fname, res_code, ym, ver)
    resolution <- "monthly"
  } else {
    filename   <- sprintf("GHAP_%s_Y%s_%04d_%s.nc", p_fname, res_code,
                          as.integer(year), ver)
    resolution <- "annual"
  }
  record_id <- .ghap_record_id(pollutant, resolution, year)
  if (is.na(record_id)) {
    cli::cli_abort("No Zenodo record for {pollutant} ({resolution}) year {year}.")
  }
  url <- sprintf("https://zenodo.org/records/%s/files/%s?download=1",
                 record_id, filename)
  list(filename = filename, record_id = record_id, url = url)
}

#' Read all cached Parquet files and assemble climasus_df
#' @keywords internal
#' @noRd
.ghap_build_result_from_parquet <- function(manifest, id_mode, pollutants, resolution,
                                            agg_fun, verbose, msg) {
  parts <- lapply(manifest$cache_pq, function(pq) {
    tryCatch(.read_parquet_smart(pq), error = function(e) NULL)
  })
  parts <- parts[!vapply(parts, is.null, logical(1))]
  if (length(parts) == 0) cli::cli_abort(msg$no_data)

  result <- .ghap_bind_results(parts)
  result <- result[order(result$code_muni, result$date), ]
  rownames(result) <- NULL
  result <- .ghap_finalize_ids(tibble::as_tibble(result), id_mode)
  res_used <- unique(manifest$resolution)

  n_rows <- nrow(result)
  if (verbose) cli::cli_alert_success(
    glue::glue(msg$agg_done, n_rows = n_rows,
               n_mun = dplyr::n_distinct(result$code_muni)))

  meta <- list(
    system = NULL, stage = "climate", type = "pollution_ghap",
    spatial = FALSE,
    temporal = list(start = min(result$date, na.rm = TRUE),
                    end   = max(result$date, na.rm = TRUE),
                    unit  = if ("daily" %in% res_used) "day"
                            else if ("monthly" %in% res_used) "month" else "year",
                    source = "zenodo_ghap_cache"),
    pollutants = pollutants,
    resolution = if (length(res_used) == 1) res_used else resolution,
    spatial_unit = if (id_mode == "tract") "census_tract" else "municipality",
    agg_fun = agg_fun,
    n_municipalities = dplyr::n_distinct(result[[if (id_mode == "tract") "code_tract" else "code_muni"]]),
    n_observations = n_rows,
    created = Sys.time(), modified = Sys.time(), history =
      sprintf("[%s] sus_grid_pollution_ghap(): from Parquet cache, %d obs",
              format(Sys.time(), "%Y-%m-%d %H:%M:%S"), n_rows),
    user = list()
  )
  base_classes <- setdiff(class(result), "climasus_df")
  structure(result, sus_meta = meta, class = c("climasus_df", base_classes))
}

#' TRUE if the file starts with a NetCDF3 ("CDF"), HDF5/NetCDF4 or ZIP signature
#' @keywords internal
#' @noRd
.ghap_is_data_file <- function(path) {
  magic <- tryCatch(readBin(path, "raw", 4), error = function(e) raw(0))
  if (length(magic) < 4) return(FALSE)
  if (identical(magic[1:2], charToRaw("PK"))) {
    # a ZIP is only valid if its central directory (at the END) is readable:
    # truncated downloads start with "PK" but cannot be listed
    ok <- tryCatch({
      utils::unzip(path, list = TRUE)
      TRUE
    }, error = function(e) FALSE, warning = function(w) FALSE)
    return(ok)
  }
  identical(magic[1:3], charToRaw("CDF")) ||
    identical(magic[1:4], as.raw(c(0x89, 0x48, 0x44, 0x46)))
}

#' Write a SpatRaster time series to a multi-band GeoTIFF (band names kept)
#' @keywords internal
#' @noRd
.ghap_write_geotiff <- function(r, path) {
  path <- path.expand(path)
  if (!grepl("\\.tiff?$", path, ignore.case = TRUE)) path <- paste0(path, ".tif")
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  terra::writeRaster(r, path, overwrite = TRUE, gdal = c("COMPRESS=DEFLATE"))
  invisible(path)
}

#' Download one GHAP file with cache
#' @keywords internal
#' @noRd
.ghap_download_file <- function(url, cache_path, use_cache, verbose, msg, warn = TRUE) {
  filename <- basename(cache_path)
  # A cached file that is not a real data file (e.g. an HTML error page saved
  # by an earlier failed download) is discarded.
  if (file.exists(cache_path) && !.ghap_is_data_file(cache_path)) unlink(cache_path)
  if (use_cache && file.exists(cache_path) && file.size(cache_path) > 0) {
    if (verbose) cli::cli_alert_success(
      glue::glue(msg$cache_hit, filename = filename))
    return(invisible(cache_path))
  }
  dir_path <- dirname(cache_path)
  if (!dir.exists(dir_path)) {
    dir.create(dir_path, recursive = TRUE, showWarnings = FALSE)
  }
  if (verbose) cli::cli_alert_info(
    glue::glue(msg$download_file, filename = filename))
  old_opts <- options(timeout = max(4 * 3600, getOption("timeout")))  # monthly NetCDF 60-90 MB; daily ZIP ~3 GB
  on.exit(options(old_opts), add = TRUE)
  tryCatch({
    part <- paste0(cache_path, ".part")
    on.exit(if (file.exists(part)) unlink(part), add = TRUE)
    utils::download.file(url = url, destfile = part,
                         mode = "wb", quiet = !verbose, method = "auto")
    if (!file.rename(part, cache_path)) {
      file.copy(part, cache_path, overwrite = TRUE); unlink(part)
    }
    # Zenodo answers with an HTML page (HTTP 200) when a file is missing
    if (!.ghap_is_data_file(cache_path)) {
      stop("server did not return a data file (HTML page); URL: ", url)
    }
    if (verbose) cli::cli_alert_success(
      glue::glue(msg$download_done, filename = filename))
    invisible(cache_path)
  }, error = function(e) {
    if (file.exists(cache_path)) unlink(cache_path)
    if (warn) cli::cli_warn(glue::glue(msg$download_error, filename = filename,
                                       err = conditionMessage(e)))
    invisible(NA_character_)
  })
}

#' Auto-detect municipality identifier column in an sf object
#' @keywords internal
#' @noRd
.ghap_detect_muni_col <- function(municipalities) {
  candidates <- c("code_muni", "codigo_municipio_residencia",
                  "residence_municipality_code", "CODMUNRES", "ID_MN_RESI",
                  "MUNIC_RES", "CD_MUN", "CD_GEOCMU", "code_municipality")
  found <- intersect(candidates, names(municipalities))
  if (length(found) > 0) return(found[1])
  for (col in names(municipalities)) {
    vals <- as.character(municipalities[[col]])[!is.na(municipalities[[col]])]
    if (length(vals) > 0 &&
        all(grepl("^\\d{6,7}$", vals[seq_len(min(5, length(vals)))]))) {
      return(col)
    }
  }
  cli::cli_abort(c(
    "Could not detect a municipality identifier column.",
    "i" = "Expected one of: {.val {paste(candidates, collapse = ', ')}}."
  ))
}

#' Normalise the `municipalities` argument into an sf of unique units
#'
#' Accepts (a) an `sf` (plain or `climasus_df` with geometry) or (b) a
#' `climasus_df` / data.frame WITHOUT geometry that carries `code_muni` or
#' `code_tract`; in case (b) the polygons are fetched with `geobr` (cached).
#' Tract identifiers (`code_tract` / `CD_SETOR`) take precedence over
#' municipality ids. Returns `list(units, id_mode)`; `units$code_muni` holds
#' the primary id (the tract code when `id_mode = "tract"`), duplicates removed,
#' CRS EPSG:4326.
#' @keywords internal
#' @noRd
.ghap_prepare_units <- function(x, cache_dir, use_cache, verbose, msg) {
  nm <- names(x)
  tract_col <- intersect(c("code_tract", "CD_SETOR"), nm)[1]
  id_mode   <- if (!is.na(tract_col)) "tract" else "muni"

  if (id_mode == "tract") {
    id_col <- tract_col
  } else {
    id_col <- .ghap_detect_muni_col(x)
  }
  ids <- as.character(x[[id_col]])
  ids <- ids[!is.na(ids)]
  if (id_mode == "muni") ids <- substr(ids, 1L, 7L)
  ids <- unique(ids)

  if (inherits(x, "sf")) {
    units <- x
    units$code_muni <- as.character(units[[id_col]])
    if (id_mode == "muni") units$code_muni <- substr(units$code_muni, 1L, 7L)
    units <- units[!is.na(units$code_muni) & !duplicated(units$code_muni), "code_muni"]
  } else {
    rlang::check_installed("geobr", reason = "to fetch polygons for a table without geometry")
    if (verbose) cli::cli_alert_info(msg$fetch_geom)
    gdir <- file.path(cache_dir, "geometries")
    dir.create(gdir, recursive = TRUE, showWarnings = FALSE)
    if (id_mode == "tract") {
      munis <- unique(substr(ids, 1L, 7L))
      parts <- lapply(munis, function(m) {
        f <- file.path(gdir, paste0("tract2022_", m, ".rds"))
        if (use_cache && file.exists(f)) return(readRDS(f))
        g <- geobr::read_census_tract(code_tract = as.numeric(m), year = 2022,
                                      simplified = FALSE, showProgress = FALSE)
        g <- g[, "code_tract"]
        saveRDS(g, f)
        g
      })
      g <- do.call(rbind, parts)
      g$code_muni <- as.character(g$code_tract)
    } else {
      f <- file.path(gdir, "muni2022_all.rds")
      if (use_cache && file.exists(f)) {
        g <- readRDS(f)
      } else {
        g <- geobr::read_municipality(code_muni = "all", year = 2022,
                                      simplified = TRUE, showProgress = FALSE)
        g <- g[, "code_muni"]
        saveRDS(g, f)
      }
      g$code_muni <- as.character(g$code_muni)
      # accept 6-digit (DATASUS) or 7-digit ids
      g <- g[substr(g$code_muni, 1L, 6L) %in% substr(ids, 1L, 6L), ]
    }
    units <- g[as.character(g$code_muni) %in% (if (id_mode == "tract") ids else g$code_muni),
               "code_muni"]
    if (nrow(units) == 0) cli::cli_abort(msg$no_geom)
    missing_ids <- setdiff(if (id_mode == "tract") ids else substr(ids, 1L, 6L),
                           if (id_mode == "tract") units$code_muni else substr(units$code_muni, 1L, 6L))
    if (length(missing_ids) > 0) {
      cli::cli_alert_warning(glue::glue(msg$geom_missing, n = length(missing_ids)))
    }
  }
  units <- sf::st_transform(sf::st_make_valid(units), crs = 4326)
  list(units = units, id_mode = id_mode)
}

#' Row-bind per-file results; different pollutants (different value columns)
#' sharing the same (id, date) are placed side by side in one row.
#' @keywords internal
#' @noRd
.ghap_bind_results <- function(parts) {
  parts <- lapply(parts, as.data.frame)
  all_cols <- unique(unlist(lapply(parts, names)))
  parts <- lapply(parts, function(d) {
    for (cc in setdiff(all_cols, names(d))) d[[cc]] <- NA_real_
    d[all_cols]
  })
  res <- do.call(rbind, parts)
  value_cols <- setdiff(names(res), c("code_muni", "date"))
  if (length(value_cols) > 1 && anyDuplicated(res[c("code_muni", "date")])) {
    first_ok <- function(v) if (all(is.na(v))) NA_real_ else v[!is.na(v)][1]
    res <- stats::aggregate(res[value_cols],
                            by = list(code_muni = res$code_muni, date = res$date),
                            FUN = first_ok)
  }
  res
}

#' Final id columns: tract mode -> code_tract + code_muni (7 digits)
#' @keywords internal
#' @noRd
.ghap_finalize_ids <- function(df, id_mode) {
  if (id_mode != "tract") return(df)
  df$code_tract <- df$code_muni
  df$code_muni  <- substr(df$code_tract, 1L, 7L)
  dplyr::relocate(df, "code_tract", "code_muni")
}

#' Multilingual messages for sus_grid_pollution_ghap()
#' @keywords internal
#' @noRd
.ghap_msgs <- list(
  pt = list(
    remote_daily           = "Lendo {n_days} dia(s) de {month} direto do Zenodo (apenas a \u00e1rea de interesse)...",
    cache_corrupt          = "Arquivo em cache incompleto ou corrompido, removido: {filename}",
    no_months              = "{pollutant} {year}: nenhum dos meses pedidos est\u00e1 dispon\u00edvel (s\u00e9rie come\u00e7a no m\u00eas {first}). Ignorando.",
    no_annual              = "{pollutant} {year}: sem produto anual de reserva. Ignorando.",
    src_unavail            = "{pollutant} {year}: arquivos '{resolution}' indispon\u00edveis no Zenodo. Usando o produto anual.",
    fetch_geom             = "Entrada sem geometria: obtendo pol\u00edgonos via geobr...",
    no_geom                = "Nenhuma geometria encontrada para os c\u00f3digos fornecidos.",
    geom_missing           = "{n} c\u00f3digo(s) sem geometria correspondente (ignorados).",
    title                  = "Dados GHAP de Polui\u00e7\u00e3o Atmosf\u00e9rica",
    invalid_pollutants_type = "{.arg pollutants} deve ser um vetor de caracteres.",
    invalid_pollutants     = "{.arg pollutants} inv\u00e1lido(s): {bad}. Use: {valid}.",
    no2_unavailable        = "NO2 ainda n\u00e3o est\u00e1 dispon\u00edvel no GHAP. Ser\u00e1 ignorado.",
    no_pollutants          = "Nenhum poluente v\u00e1lido selecionado.",
    invalid_resolution     = "{.arg resolution} inv\u00e1lido: {bad}. Use: {valid}.",
    invalid_months         = "{.arg months} deve ser um vetor inteiro entre 1 e 12.",
    invalid_agg            = "{.arg agg_fun} inv\u00e1lido. Op\u00e7\u00f5es: {valid}.",
    invalid_use_cache      = "{.arg use_cache} deve ser TRUE ou FALSE.",
    invalid_cache_dir      = "{.arg cache_dir} deve ser uma string n\u00e3o vazia.",
    need_sf                = "O pacote {.pkg sf} \u00e9 necess\u00e1rio para agregar por munic\u00edpios.",
    muni_not_sf            = "{.arg municipalities} deve ser um {.cls sf} ou {.cls climasus_df}/data.frame com {.field code_muni} ou {.field code_tract}.",
    fallback_annual        = "{pollutant}: apenas dados anuais dispon\u00edveis no GHAP. Usando resolution='annual'.",
    years_unavail          = "{pollutant}: anos {bad_years} fora do intervalo dispon\u00edvel ({avail}). Ignorando.",
    no_data_to_download    = "Nenhum dado dispon\u00edvel para os par\u00e2metros fornecidos.",
    download_start         = "Baixando {n_files} arquivo(s) GHAP do Zenodo...",
    cache_hit              = "Cache encontrado: {filename}",
    download_file          = "Baixando: {filename}",
    download_done          = "Conclu\u00eddo: {filename}",
    download_error         = "Falha ao baixar {filename}: {err}",
    parquet_cache_hit      = "Todos os arquivos encontrados no cache Parquet. Carregando...",
    parquet_hit            = "Cache Parquet: {filename}",
    parquet_write_warn     = "N\u00e3o foi poss\u00edvel salvar cache Parquet: {filename}",
    skip_missing           = "Arquivo n\u00e3o dispon\u00edvel no cache: {filename}",
    extract_warn           = "N\u00e3o foi poss\u00edvel processar {filename}.",
    no_data                = "Nenhum dado foi extra\u00eddo com sucesso.",
    agg_start              = "Agregando para {n_mun} munic\u00edpio(s)...",
    agg_done               = "Conclu\u00eddo: {n_rows} observa\u00e7\u00f5es ({n_mun} munic\u00edpios).",
    zip_extract            = "Extraindo ZIP: {filename} (pode levar alguns minutos)...",
    zip_error              = "Falha ao extrair ZIP: {filename}.",
    zip_no_nc              = "Nenhum arquivo .nc encontrado dentro de {filename}.",
    daily_processing       = "Processando {n_days} dia(s) de {month}...",
    done_paths             = "{n} arquivo(s) dispon\u00edvel(is) no cache.",
    done_raster            = "{n} camada(s) de raster constru\u00edda(s) (s\u00e9rie temporal).",
    geotiff_written        = "GeoTIFF gravado em: {path}"
  ),
  en = list(
    remote_daily           = "Reading {n_days} day(s) of {month} directly from Zenodo (area of interest only)...",
    cache_corrupt          = "Cached file incomplete or corrupt, removed: {filename}",
    no_months              = "{pollutant} {year}: none of the requested months is available (series starts in month {first}). Skipping.",
    no_annual              = "{pollutant} {year}: no annual fallback product. Skipping.",
    src_unavail            = "{pollutant} {year}: '{resolution}' files are unavailable on Zenodo. Using the annual product.",
    fetch_geom             = "Input has no geometry: fetching polygons via geobr...",
    no_geom                = "No geometry found for the supplied codes.",
    geom_missing           = "{n} code(s) without matching geometry (dropped).",
    title                  = "GHAP Atmospheric Pollution Data",
    invalid_pollutants_type = "{.arg pollutants} must be a character vector.",
    invalid_pollutants     = "Invalid {.arg pollutants}: {bad}. Use: {valid}.",
    no2_unavailable        = "NO2 is not yet publicly available in GHAP and will be skipped.",
    no_pollutants          = "No valid pollutants selected.",
    invalid_resolution     = "Invalid {.arg resolution}: {bad}. Use: {valid}.",
    invalid_months         = "{.arg months} must be an integer vector between 1 and 12.",
    invalid_agg            = "Invalid {.arg agg_fun}. Options: {valid}.",
    invalid_use_cache      = "{.arg use_cache} must be TRUE or FALSE.",
    invalid_cache_dir      = "{.arg cache_dir} must be a non-empty string.",
    need_sf                = "Package {.pkg sf} is required to aggregate by municipality.",
    muni_not_sf            = "{.arg municipalities} must be an {.cls sf} or a {.cls climasus_df}/data.frame with {.field code_muni} or {.field code_tract}.",
    fallback_annual        = "{pollutant}: only annual data available in GHAP. Using resolution='annual'.",
    years_unavail          = "{pollutant}: years {bad_years} outside available range ({avail}). Skipping.",
    no_data_to_download    = "No data available for the provided parameters.",
    download_start         = "Downloading {n_files} GHAP file(s) from Zenodo...",
    cache_hit              = "Cache found: {filename}",
    download_file          = "Downloading: {filename}",
    download_done          = "Done: {filename}",
    download_error         = "Failed to download {filename}: {err}",
    parquet_cache_hit      = "All files found in Parquet cache. Loading...",
    parquet_hit            = "Parquet cache: {filename}",
    parquet_write_warn     = "Could not write Parquet cache: {filename}",
    skip_missing           = "File not available in cache: {filename}",
    extract_warn           = "Could not process {filename}.",
    no_data                = "No data was successfully extracted.",
    agg_start              = "Aggregating to {n_mun} municipality/ies...",
    agg_done               = "Complete: {n_rows} observations ({n_mun} municipalities).",
    zip_extract            = "Extracting ZIP: {filename} (may take a few minutes)...",
    zip_error              = "Failed to extract ZIP: {filename}.",
    zip_no_nc              = "No .nc files found inside {filename}.",
    daily_processing       = "Processing {n_days} day(s) for {month}...",
    done_paths             = "{n} file(s) available in cache.",
    done_raster            = "{n} raster layer(s) built (time series).",
    geotiff_written        = "GeoTIFF written to: {path}"
  ),
  es = list(
    remote_daily           = "Leyendo {n_days} d\u00eda(s) de {month} directo de Zenodo (solo el \u00e1rea de inter\u00e9s)...",
    cache_corrupt          = "Archivo en cach\u00e9 incompleto o corrupto, eliminado: {filename}",
    no_months              = "{pollutant} {year}: ninguno de los meses pedidos est\u00e1 disponible (la serie empieza en el mes {first}). Omitiendo.",
    no_annual              = "{pollutant} {year}: sin producto anual de respaldo. Omitiendo.",
    src_unavail            = "{pollutant} {year}: archivos '{resolution}' no disponibles en Zenodo. Usando el producto anual.",
    fetch_geom             = "Entrada sin geometr\u00eda: obteniendo pol\u00edgonos con geobr...",
    no_geom                = "No se encontr\u00f3 geometr\u00eda para los c\u00f3digos indicados.",
    geom_missing           = "{n} c\u00f3digo(s) sin geometr\u00eda correspondiente (omitidos).",
    title                  = "Datos GHAP de Contaminaci\u00f3n Atmosf\u00e9rica",
    invalid_pollutants_type = "{.arg pollutants} debe ser un vector de caracteres.",
    invalid_pollutants     = "{.arg pollutants} inv\u00e1lido(s): {bad}. Use: {valid}.",
    no2_unavailable        = "NO2 a\u00fan no est\u00e1 disponible en GHAP y ser\u00e1 omitido.",
    no_pollutants          = "Ning\u00fan contaminante v\u00e1lido seleccionado.",
    invalid_resolution     = "{.arg resolution} inv\u00e1lido: {bad}. Use: {valid}.",
    invalid_months         = "{.arg months} debe ser un vector entero entre 1 y 12.",
    invalid_agg            = "{.arg agg_fun} inv\u00e1lido. Opciones: {valid}.",
    invalid_use_cache      = "{.arg use_cache} debe ser TRUE o FALSE.",
    invalid_cache_dir      = "{.arg cache_dir} debe ser una cadena no vac\u00eda.",
    need_sf                = "El paquete {.pkg sf} es necesario para agregar por municipios.",
    muni_not_sf            = "{.arg municipalities} debe ser un {.cls sf} o un {.cls climasus_df}/data.frame con {.field code_muni} o {.field code_tract}.",
    fallback_annual        = "{pollutant}: solo datos anuales disponibles en GHAP. Usando resolution='annual'.",
    years_unavail          = "{pollutant}: a\u00f1os {bad_years} fuera del rango disponible ({avail}). Omitiendo.",
    no_data_to_download    = "No hay datos disponibles para los par\u00e1metros indicados.",
    download_start         = "Descargando {n_files} archivo(s) GHAP de Zenodo...",
    cache_hit              = "Cach\u00e9 encontrado: {filename}",
    download_file          = "Descargando: {filename}",
    download_done          = "Completado: {filename}",
    download_error         = "Error al descargar {filename}: {err}",
    parquet_cache_hit      = "Todos los archivos encontrados en cach\u00e9 Parquet. Cargando...",
    parquet_hit            = "Cach\u00e9 Parquet: {filename}",
    parquet_write_warn     = "No se pudo guardar cach\u00e9 Parquet: {filename}",
    skip_missing           = "Archivo no disponible en cach\u00e9: {filename}",
    extract_warn           = "No se pudo procesar {filename}.",
    no_data                = "No se extrajo ning\u00fan dato correctamente.",
    agg_start              = "Agregando a {n_mun} municipio(s)...",
    agg_done               = "Completo: {n_rows} observaciones ({n_mun} municipios).",
    zip_extract            = "Extrayendo ZIP: {filename} (puede tardar varios minutos)...",
    zip_error              = "Error al extraer ZIP: {filename}.",
    zip_no_nc              = "No se encontraron archivos .nc en {filename}.",
    daily_processing       = "Procesando {n_days} d\u00eda(s) de {month}...",
    done_paths             = "{n} archivo(s) disponible(s) en cach\u00e9.",
    done_raster            = "{n} capa(s) de raster construida(s) (serie temporal).",
    geotiff_written        = "GeoTIFF escrito en: {path}"
  )
)
