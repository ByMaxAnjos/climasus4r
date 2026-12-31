#' Daily or aggregated municipal climate from BR-DWGD
#'
#' Daily series (or weekly, monthly, seasonal... summaries, see `time_unit`) per Brazilian municipality from the Brazilian Daily Weather
#' Gridded Data (BR-DWGD), covering 1961 to 2025. Two sources are used:
#' \itemize{
#'   \item Up to 2023 (and 2024 only through 20 March): the zonal statistics
#'     already computed by R. Saldanha for v3.2.3 on Zenodo. Only the parts of
#'     the remote Parquet files that hold the requested states and years are
#'     read (with DuckDB), so nothing is downloaded.
#'   \item 2024 (full year) and 2025: BR-DWGD v3.2.4 annual NetCDF files,
#'     cropped and aggregated to the requested municipalities with
#'     `exactextractr`. This needs `terra`, `exactextractr` and `sf`.
#' }
#'
#' `source = "auto"` (default) uses the v3.2.4 grid whenever any requested year
#' is 2024 or later, so one call never mixes versions; older years use Zenodo.
#' The v3.2.4 grid files are read from the public annual NetCDF releases of
#' `fcoliveira-utfpr/dados_met` (exported from the official BR-DWGD Google Earth
#' Engine asset); they are cached in `cache_dir/v3.2.4/`.
#'
#' The value of each municipality is the mean of the grid cells inside it.
#' BR-DWGD interpolates weather stations, while ERA5-Land is a reanalysis: do
#' not mix both sources in one series.
#'
#' @param years Integer vector, from 1961 to 2025.
#' @param months Integer vector of months (1-12).
#' @param vars Character vector, or `"all"`:
#' \itemize{
#'   \item `"tmax"` -> `tair_max_c` (degrees C)
#'   \item `"tmin"` -> `tair_min_c` (degrees C)
#'   \item `"tmean"` -> `tair_dry_bulb_c`, **derived** as `(tmax + tmin) / 2`
#'   \item `"pr"` -> `rainfall_mm` (mm)
#'   \item `"rh"` -> `rh_mean_porc` (%)
#'   \item `"u2"` -> `ws_2_m_s` (m/s)
#'   \item `"rs"` -> `sr_mj_m2` (MJ/m2 per day)
#'   \item `"eto"` -> `eto_mm` (mm)
#' }
#' @param municipalities Optional. IBGE codes (6 or 7 digits), or an `sf` /
#'   data frame with a `code_muni` column.
#' @param uf Optional character vector of state abbreviations, e.g. `"MG"`.
#'   With neither `uf` nor `municipalities`, the whole country is read.
#' @param source One of `"auto"` (default), `"zenodo"` or `"grid"`:
#'   \itemize{
#'     \item `"auto"` -- Zenodo v3.2.3 for years <= 2023, v3.2.4 grid if any
#'       year is 2024 or 2025.
#'     \item `"zenodo"` -- zonal Parquet statistics v3.2.3 (1961 to 2024-03-20).
#'     \item `"grid"` -- annual NetCDF v3.2.4 processed locally (1961-2025).
#'   }
#' @param use_cache Logical. Reuse states and years already saved in `cache_dir`.
#' @param cache_dir Directory for the cache (Parquet per variable/state/year for
#'   Zenodo; annual NetCDF per variable/year for the grid).
#' @param lang Language of messages: `"pt"` (default), `"en"` or `"es"`.
#' @param verbose Logical. Print progress.
#'
#' @param parallel Logical scalar. If `TRUE`, files are processed in parallel with
#'   `future::multisession` (requires `furrr`): one task per variable and year for
#'   the grid source, one per variable for Zenodo. Each worker uses its own
#'   memory. Default `FALSE`.
#' @param workers Number of parallel workers when `parallel = TRUE`. Default `2`.
#' @inheritParams sus_grid_era5
#' @return A `climasus_df` at stage `"climate"`, type `"brdwgd"`, with `code_muni`
#'   (6 digits), `date` and one column per variable, ready for [sus_grid_join()].
#'
#' @details Reading the Zenodo files needs the DuckDB `httpfs` extension, which
#'   DuckDB installs once (under `~/.duckdb`) on first use. The grid source
#'   needs municipality polygons (the same cached `geobr` layer used by
#'   [sus_spatial_join()]) and the Suggested packages `terra`, `exactextractr`
#'   and `sf`.
#'
#' @references
#' Xavier, A. C., Scanlon, B. R., King, C. W., & Alves, A. I. (2022). New improved
#' Brazilian daily weather gridded data (1961-2020). *International Journal of
#' Climatology*, 42(16), 8390-8404. \doi{10.1002/joc.7731}
#'
#' Xavier, A. C. Brazilian Daily Weather Gridded Data (BR-DWGD), v3.2.4
#' (1961-2025). \url{https://sites.google.com/site/alexandrecandidoxavierufes/brazilian-daily-weather-gridded-data}
#'
#' Saldanha, R. F. (2024). Zonal statistics of weather indicators for Brazilian
#' municipalities from the BR-DWGD project (CC BY 4.0). \doi{10.5281/zenodo.13906834}
#'
#' @examples
#' \dontrun{
#' mg <- sus_grid_brdwgd(years = 2014:2023, uf = "MG", vars = c("tmax", "tmin", "pr"))
#' combined <- sus_grid_join(health_data, mg, lag_days = 7)
#'
#' # 2024-2025 from the v3.2.4 grid
#' ro_2025 <- sus_grid_brdwgd(years = 2025, uf = "RO", vars = c("pr", "tmax"))
#'
#' # monthly totals and means
#' ro_month <- sus_grid_brdwgd(years = 2025, uf = "RO", time_unit = "month")
#' }
#'
#' @export
sus_grid_brdwgd <- function(
    years,
    months         = 1:12,
    vars           = c("tmax", "tmin", "pr"),
    municipalities = NULL,
    uf             = NULL,
    source         = c("auto", "zenodo", "grid"),
    use_cache      = TRUE,
    cache_dir      = "~/.climasus4r_cache/brdwgd",
    lang           = "pt",
    verbose        = TRUE,
    time_unit      = "day",
    parallel       = FALSE,
    workers        = 2) {
  if (!is.null(time_unit) && !identical(time_unit, "day")) {
    return(.with_time_unit(sys.function(), match.call(), parent.frame(),
                           time_unit, "day", lang))
  }

  if (!is.character(lang) || length(lang) != 1 || !lang %in% c("pt", "en", "es")) {
    cli::cli_abort("{.arg lang} must be one of 'pt', 'en', or 'es'.")
  }
  msg <- .brdwgd_msgs[[lang]]

  if (missing(years) || !is.numeric(years) || length(years) == 0 || anyNA(years) ||
      any(years < 1961 | years > 2025)) {
    cli::cli_abort(msg$years)
  }
  years <- sort(as.integer(unique(years)))
  if (!is.numeric(months) || anyNA(months) || !all(months %in% 1:12)) {
    cli::cli_abort(msg$months)
  }
  if (identical(vars, "all")) vars <- names(.brdwgd_vars)
  bad <- setdiff(vars, names(.brdwgd_vars))
  if (length(vars) == 0 || length(bad) > 0) {
    valid <- paste(names(.brdwgd_vars), collapse = ", ")
    cli::cli_abort(msg$vars)
  }
  if (!isTRUE(parallel) && !isFALSE(parallel)) cli::cli_abort(msg$parallel)
  if (!is.numeric(workers) || length(workers) != 1 || is.na(workers) || workers < 1) {
    cli::cli_abort(msg$workers)
  }
  source <- match.arg(source)
  if (source == "auto") source <- if (any(years >= 2024L)) "grid" else "zenodo"
  if (source == "zenodo" && any(years > 2024L)) {
    cli::cli_abort(msg$zenodo_2025)
  }
  if (source == "zenodo") {
    rlang::check_installed("DBI")
    if (2024L %in% years) cli::cli_warn(msg$partial_2024)
  }

  codes <- .brdwgd_codes(municipalities, msg)
  ufs <- .brdwgd_ufs(uf, codes, msg)

  # tmean is built from tmax and tmin
  needed <- unique(unlist(lapply(vars, function(v) if (v == "tmean") c("tmax", "tmin") else v)))
  cache_dir <- path.expand(cache_dir)

  map <- lapply
  if (parallel) {
    rlang::check_installed("furrr", reason = "for parallel BR-DWGD processing")
    oplan <- future::plan(future::multisession, workers = as.integer(workers))
    on.exit(future::plan(oplan), add = TRUE)
    map <- function(x, f) furrr::future_map(x, f, .options = furrr::furrr_options(seed = TRUE, scheduling = Inf))
  }

  if (source == "grid") {
    rlang::check_installed(c("sf", "terra", "exactextractr"),
                           reason = "for the BR-DWGD v3.2.4 grid source")
    units <- .brdwgd_grid_units(uf, codes, ufs, lang, verbose)
    # one task per variable and year (one NetCDF file each)
    tasks <- expand.grid(year = years, v = needed, stringsAsFactors = FALSE)
    parts <- map(seq_len(nrow(tasks)), function(i) {
      .brdwgd_grid_series(tasks$v[i], units, tasks$year[i], months, cache_dir,
                          use_cache, msg, verbose)
    })
    series <- lapply(needed, function(v) do.call(rbind, parts[tasks$v == v]))
  } else {
    # one remote query per variable
    series <- map(needed, function(v) {
      .brdwgd_read(v, ufs, years, cache_dir, use_cache, msg, verbose)
    })
  }
  names(series) <- needed

  keys <- c("code_muni", "date")
  wide <- Reduce(
    function(a, b) merge(a, b, by = keys, all = TRUE),
    Map(function(d, v) stats::setNames(d, c(keys, v)), series, needed)
  )
  wide$code_muni <- substr(as.character(wide$code_muni), 1L, 6L)
  wide <- wide[as.integer(format(wide$date, "%m")) %in% months, ]
  if (!is.null(codes)) {
    missing_codes <- setdiff(codes, wide$code_muni)
    wide <- wide[wide$code_muni %in% codes, ]
    if (length(missing_codes) > 0 && nrow(wide) > 0) cli::cli_warn(msg$missing_codes)
  }
  if (nrow(wide) == 0) cli::cli_abort(msg$no_data)

  if ("tmean" %in% vars) wide$tmean <- (wide$tmax + wide$tmin) / 2
  wide <- wide[order(wide$code_muni, wide$date), c(keys, vars)]
  names(wide) <- c(keys, unname(.brdwgd_vars[vars]))
  result <- tibble::as_tibble(wide)
  n_mun <- length(unique(result$code_muni))
  meta <- list(
    system   = NULL,
    stage    = "climate",
    type     = "brdwgd",
    spatial  = FALSE,
    temporal = list(start = min(result$date), end = max(result$date), unit = "day",
                    source = if (source == "grid") {
                      "BR-DWGD 3.2.4, zonal mean (annual NetCDF)"
                    } else {
                      "BR-DWGD 3.2.3, zonal mean (doi:10.5281/zenodo.13906834)"
                    }),
    created  = Sys.time(),
    modified = Sys.time(),
    history  = sprintf("[%s] sus_grid_brdwgd(): %d var(s), %d municipalities, %d obs",
                       format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                       length(vars), n_mun, nrow(result)),
    user     = list()
  )
  if (verbose) cli::cli_alert_success(glue::glue(msg$done, n = nrow(result), m = n_mun))
  structure(result, sus_meta = meta, class = c("climasus_df", class(result)))
}

# alias -> output column
.brdwgd_vars <- c(
  tmax = "tair_max_c", tmin = "tair_min_c", tmean = "tair_dry_bulb_c",
  pr = "rainfall_mm", rh = "rh_mean_porc", u2 = "ws_2_m_s",
  rs = "sr_mj_m2", eto = "eto_mm"
)

# alias -> variable name used in the Zenodo files
.brdwgd_files <- c(tmax = "Tmax", tmin = "Tmin", pr = "pr", rh = "RH",
                   u2 = "u2", rs = "Rs", eto = "ETo")

.brdwgd_uf_codes <- c(
  RO = 11L, AC = 12L, AM = 13L, RR = 14L, PA = 15L, AP = 16L, TO = 17L,
  MA = 21L, PI = 22L, CE = 23L, RN = 24L, PB = 25L, PE = 26L, AL = 27L,
  SE = 28L, BA = 29L, MG = 31L, ES = 32L, RJ = 33L, SP = 35L, PR = 41L,
  SC = 42L, RS = 43L, MS = 50L, MT = 51L, GO = 52L, DF = 53L
)

#' @noRd
.brdwgd_url <- function(file_var) {
  sprintf("https://zenodo.org/records/13906834/files/%s_3.2.3.parquet", file_var)
}

# alias -> variable name in the v3.2.4 annual NetCDF releases
.brdwgd_grid_files <- c(tmax = "Tmax", tmin = "Tmin", pr = "pr", rh = "RH",
                        u2 = "u2", rs = "Rs", eto = "ET")

#' @noRd
.brdwgd_grid_url <- function(file_var, year) {
  sprintf(paste0("https://github.com/fcoliveira-utfpr/dados_met/releases/",
                 "download/%s-anual-v1/%s_%d.nc"), file_var, file_var, year)
}

#' Download one BR-DWGD v3.2.4 annual NetCDF, atomically
#' @noRd
.brdwgd_grid_download <- function(url, path, verbose, msg, tries = 3L) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".part")
  on.exit(unlink(tmp), add = TRUE)
  old_opts <- options(timeout = max(600, getOption("timeout")))
  on.exit(options(old_opts), add = TRUE)

  err <- NULL
  for (k in seq_len(tries)) {
    if (verbose) cli::cli_alert_info(glue::glue(msg$grid_download, filename = basename(path)))
    err <- tryCatch({
      utils::download.file(url, tmp, mode = "wb", quiet = !verbose)
      if (!file.exists(tmp) || file.size(tmp) == 0) stop("empty file") else NULL
    }, warning = function(w) conditionMessage(w), error = function(e) conditionMessage(e))
    if (is.null(err) && file.rename(tmp, path)) return(path)
    if (k < tries) Sys.sleep(5 * k)
  }
  cli::cli_abort(c(msg$grid_error, "x" = "{basename(path)}: {err}"))
}

#' BR-DWGD v3.2.4 grid aggregated to the requested municipalities
#'
#' Downloads the annual NetCDF (cached), crops it to the polygons' bounding box
#' and computes the area-weighted mean of each day with exactextractr.
#' @noRd
.brdwgd_grid_series <- function(v, units, years, months, cache_dir,
                                use_cache, msg, verbose) {
  file_var <- .brdwgd_grid_files[[v]]
  if (is.null(file_var)) cli::cli_abort(msg$vars)

  out <- lapply(years, function(yr) {
    path <- file.path(cache_dir, "v3.2.4", sprintf("%s_%d.nc", file_var, yr))
    if (!use_cache || !file.exists(path) || file.size(path) == 0) {
      url <- .brdwgd_grid_url(file_var, yr)
      .brdwgd_grid_download(url, path, verbose, msg)
    }
    r <- terra::rast(path)
    if (is.na(terra::crs(r, describe = TRUE)$authority)) terra::crs(r) <- "EPSG:4326"
    else terra::crs(r) <- "EPSG:4326"
    dts <- as.Date(terra::time(r))
    keep <- which(as.integer(format(dts, "%m")) %in% months)
    if (length(keep) == 0) return(NULL)
    r <- r[[keep]]
    dts <- dts[keep]

    bb <- sf::st_bbox(units)
    ext <- terra::ext(bb[["xmin"]] - 0.2, bb[["xmax"]] + 0.2,
                      bb[["ymin"]] - 0.2, bb[["ymax"]] + 0.2)
    units_r <- sf::st_transform(units, 4326)
    chunks <- split(seq_along(dts), ceiling(seq_along(dts) / 40L))

    parts <- lapply(chunks, function(ix) {
      rr <- terra::crop(r[[ix]], ext, snap = "out")
      vals <- suppressWarnings(
        exactextractr::exact_extract(rr, units_r, fun = "mean", progress = FALSE)
      )
      vals <- as.matrix(vals)
      data.frame(
        code_muni = rep(units$code_muni, each = length(ix)),
        date      = rep(dts[ix], times = nrow(units_r)),
        value     = as.numeric(t(vals)),
        stringsAsFactors = FALSE
      )
    })
    do.call(rbind, parts)
  })
  res <- do.call(rbind, out)
  if (is.null(res) || nrow(res) == 0) cli::cli_abort(msg$no_data)
  res$date <- as.Date(res$date)
  res
}

#' Municipality polygons for the grid source (cached geobr layer)
#' @noRd
.brdwgd_grid_units <- function(uf, codes, ufs, lang, verbose) {
  g <- get_spatial_munic_cache(
    level = "munic",
    cache_dir = path.expand("~/.climasus4r_cache/spatial"),
    use_cache = TRUE, lang = lang, verbose = verbose
  )
  if (is.null(g)) cli::cli_abort(.brdwgd_msgs[[lang]]$grid_geom)
  if (!inherits(g, "sf")) g <- sf::st_as_sf(g)
  g$code_muni <- substr(as.character(g$code_muni), 1L, 6L)
  if (!is.null(codes)) {
    g <- g[g$code_muni %in% codes, , drop = FALSE]
  } else if (!is.null(uf)) {
    g <- g[as.integer(substr(g$code_muni, 1L, 2L)) %in% ufs, , drop = FALSE]
  }
  if (nrow(g) == 0) cli::cli_abort(.brdwgd_msgs[[lang]]$no_data)
  g <- g[, "code_muni", drop = FALSE]
  g <- sf::st_transform(g, 4326)
  sf::st_make_valid(g)
}

# Municipality codes as 6 digits, or NULL
#' @noRd
.brdwgd_codes <- function(municipalities, msg) {
  if (is.null(municipalities)) return(NULL)
  if (is.data.frame(municipalities)) {
    col <- intersect(c("code_muni", "CD_MUN"), names(municipalities))
    if (length(col) == 0) cli::cli_abort(msg$codes)
    municipalities <- municipalities[[col[1]]]
  }
  codes <- unique(substr(as.character(municipalities), 1L, 6L))
  if (length(codes) == 0 || !all(grepl("^[0-9]{6}$", codes))) cli::cli_abort(msg$codes)
  codes
}

# IBGE state codes to read
#' @noRd
.brdwgd_ufs <- function(uf, codes, msg) {
  if (!is.null(uf)) {
    uf <- toupper(uf)
    if (!all(uf %in% names(.brdwgd_uf_codes))) cli::cli_abort(msg$uf)
    return(sort(unname(.brdwgd_uf_codes[uf])))
  }
  if (!is.null(codes)) return(sort(unique(as.integer(substr(codes, 1L, 2L)))))
  unname(.brdwgd_uf_codes)
}

# Long series (code_muni, date, value) of one variable, filling the cache for the
# state-years not saved yet with a single remote query
#' @noRd
.brdwgd_read <- function(v, ufs, years, cache_dir, use_cache, msg, verbose) {
  file_var <- .brdwgd_files[[v]]
  grid <- expand.grid(uf = ufs, year = years)
  grid$path <- file.path(cache_dir, file_var, sprintf("%d_%d.parquet", grid$uf, grid$year))

  con <- DBI::dbConnect(suppressMessages(duckdb::duckdb()))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)

  todo <- if (use_cache) grid[!file.exists(grid$path), ] else grid
  if (nrow(todo) > 0) {
    url <- .brdwgd_url(file_var)
    if (verbose) cli::cli_alert_info(glue::glue(msg$reading, v = v, n = length(unique(todo$year))))
    fetched <- tryCatch({
      if (startsWith(url, "http")) {
        DBI::dbExecute(con, "INSTALL httpfs")
        DBI::dbExecute(con, "LOAD httpfs")
        DBI::dbExecute(con, "SET http_timeout = 120000")
      }
      DBI::dbGetQuery(con, sprintf(
        "SELECT code_muni, date, value FROM read_parquet('%s')
         WHERE name = '%s_3.2.3_mean'
           AND code_muni BETWEEN %d AND %d
           AND date BETWEEN DATE '%d-01-01' AND DATE '%d-12-31'",
        url, file_var,
        min(todo$uf) * 100000L, max(todo$uf) * 100000L + 99999L,
        min(todo$year), max(todo$year)
      ))
    }, error = function(e) {
      err <- conditionMessage(e)
      cli::cli_abort(c(msg$read_error, "x" = "{err}"))
    })

    fetched_uf <- fetched$code_muni %/% 100000
    fetched_year <- as.integer(format(fetched$date, "%Y"))
    for (i in seq_len(nrow(todo))) {
      part <- fetched[fetched_uf == todo$uf[i] & fetched_year == todo$year[i], ]
      if (nrow(part) == 0) next
      .brdwgd_write(con, part, todo$path[i])
    }
  }

  paths <- grid$path[file.exists(grid$path)]
  if (length(paths) == 0) cli::cli_abort(msg$no_data)
  DBI::dbGetQuery(con, sprintf(
    "SELECT code_muni, date, value FROM read_parquet([%s])",
    paste(DBI::dbQuoteString(con, paths), collapse = ", ")
  ))
}

# Written to a temporary file first, so an interrupted run leaves no partial cache
#' @noRd
.brdwgd_write <- function(con, data, path) {
  dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
  tmp <- paste0(path, ".part")
  on.exit(unlink(tmp), add = TRUE)
  duckdb::duckdb_register(con, "brdwgd_part", data)
  DBI::dbExecute(con, sprintf("COPY brdwgd_part TO %s (FORMAT PARQUET)",
                              DBI::dbQuoteString(con, tmp)))
  duckdb::duckdb_unregister(con, "brdwgd_part")
  file.rename(tmp, path)
}

.brdwgd_msgs <- list(
  pt = list(
    parallel = "{.arg parallel} deve ser TRUE ou FALSE.",
    workers = "{.arg workers} deve ser um n\u00famero positivo.",
    years = "{.arg years} deve conter anos entre 1961 e 2025.",
    months = "{.arg months} deve conter inteiros entre 1 e 12.",
    vars = "Vari\u00e1vel inv\u00e1lida em {.arg vars}. Use: {valid}.",
    uf = "{.arg uf} deve conter siglas de estados, ex.: \"MG\".",
    codes = "{.arg municipalities} deve ter c\u00f3digos IBGE de 6 ou 7 d\u00edgitos (coluna {.field code_muni}).",
    partial_2024 = "BR-DWGD 3.2.3 (Zenodo): os dados de 2024 v\u00e3o somente at\u00e9 20/03/2024. Use source = \"grid\" para 2024 completo.",
    zenodo_2025 = "A base Zenodo (v3.2.3) vai somente at\u00e9 20/03/2024. Use source = \"grid\" para 2024/2025 (v3.2.4).",
    reading = "BR-DWGD: lendo {v} ({n} ano(s)) do Zenodo...",
    read_error = "N\u00e3o foi poss\u00edvel ler o BR-DWGD no Zenodo. Tente novamente; os anos j\u00e1 salvos no cache s\u00e3o reaproveitados.",
    grid_download = "BR-DWGD 3.2.4: baixando {filename}...",
    grid_error = "N\u00e3o foi poss\u00edvel baixar o arquivo BR-DWGD 3.2.4. Verifique a conex\u00e3o e tente novamente.",
    grid_geom = "N\u00e3o foi poss\u00edvel obter os pol\u00edgonos municipais para agregar a grade BR-DWGD.",
    missing_codes = "Munic\u00edpios sem dados no BR-DWGD: {missing_codes}.",
    no_data = "Nenhum dado encontrado para os par\u00e2metros informados.",
    done = "BR-DWGD: {n} observa\u00e7\u00f5es, {m} munic\u00edpio(s)."
  ),
  en = list(
    parallel = "{.arg parallel} must be TRUE or FALSE.",
    workers = "{.arg workers} must be a positive number.",
    years = "{.arg years} must contain years from 1961 to 2025.",
    time_unit = "Invalid {.arg time_unit}. Use: day, week, epiweek, month, bimonth, quarter, season, halfyear, year or multiples such as \"5 days\".",
    months = "{.arg months} must contain integers from 1 to 12.",
    vars = "Invalid variable in {.arg vars}. Use: {valid}.",
    uf = "{.arg uf} must contain state abbreviations, e.g. \"MG\".",
    codes = "{.arg municipalities} must hold 6- or 7-digit IBGE codes (column {.field code_muni}).",
    partial_2024 = "BR-DWGD 3.2.3 (Zenodo): 2024 data only go up to 20/03/2024. Use source = \"grid\" for full 2024.",
    zenodo_2025 = "The Zenodo source (v3.2.3) ends on 20/03/2024. Use source = \"grid\" for 2024/2025 (v3.2.4).",
    reading = "BR-DWGD: reading {v} ({n} year(s)) from Zenodo...",
    read_error = "Could not read BR-DWGD from Zenodo. Try again; years already cached are reused.",
    grid_download = "BR-DWGD 3.2.4: downloading {filename}...",
    grid_error = "Could not download the BR-DWGD 3.2.4 file. Check your connection and try again.",
    grid_geom = "Could not obtain the municipality polygons to aggregate the BR-DWGD grid.",
    missing_codes = "Municipalities without BR-DWGD data: {missing_codes}.",
    no_data = "No data found for these parameters.",
    done = "BR-DWGD: {n} observations, {m} municipality/ies."
  ),
  es = list(
    parallel = "{.arg parallel} debe ser TRUE o FALSE.",
    workers = "{.arg workers} debe ser un n\u00famero positivo.",
    years = "{.arg years} debe contener a\u00f1os entre 1961 y 2025.",
    months = "{.arg months} debe contener enteros entre 1 y 12.",
    vars = "Variable inv\u00e1lida en {.arg vars}. Use: {valid}.",
    uf = "{.arg uf} debe contener siglas de estados, ej.: \"MG\".",
    codes = "{.arg municipalities} debe tener c\u00f3digos IBGE de 6 o 7 d\u00edgitos (columna {.field code_muni}).",
    partial_2024 = "BR-DWGD 3.2.3 (Zenodo): los datos de 2024 solo llegan hasta el 20/03/2024. Use source = \"grid\" para 2024 completo.",
    zenodo_2025 = "La base Zenodo (v3.2.3) termina el 20/03/2024. Use source = \"grid\" para 2024/2025 (v3.2.4).",
    reading = "BR-DWGD: leyendo {v} ({n} a\u00f1o(s)) de Zenodo...",
    read_error = "No fue posible leer el BR-DWGD en Zenodo. Intente de nuevo; los a\u00f1os ya guardados se reutilizan.",
    grid_download = "BR-DWGD 3.2.4: descargando {filename}...",
    grid_error = "No fue posible descargar el archivo BR-DWGD 3.2.4. Verifique la conexi\u00f3n e intente de nuevo.",
    grid_geom = "No fue posible obtener los pol\u00edgonos municipales para agregar la grilla BR-DWGD.",
    missing_codes = "Municipios sin datos en BR-DWGD: {missing_codes}.",
    no_data = "No se encontraron datos para estos par\u00e1metros.",
    done = "BR-DWGD: {n} observaciones, {m} municipio(s)."
  )
)
