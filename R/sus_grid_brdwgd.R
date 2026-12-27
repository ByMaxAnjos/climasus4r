#' Daily municipal climate from BR-DWGD
#'
#' Daily series per Brazilian municipality from the Brazilian Daily Weather
#' Gridded Data (BR-DWGD 3.2.3), using the zonal statistics already computed by
#' R. Saldanha and published on Zenodo. No raster is downloaded: only the parts
#' of the remote Parquet files that hold the requested states and years are read
#' (with DuckDB), so it is much faster than processing gridded files.
#'
#' The value of each municipality is the mean of the grid cells inside it.
#' BR-DWGD interpolates weather stations, while ERA5-Land is a reanalysis: do
#' not mix both sources in one series.
#'
#' @param years Integer vector, from 1961 to 2024 (2024 ends on 20 March).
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
#' @param use_cache Logical. Reuse states and years already saved in `cache_dir`.
#' @param cache_dir Directory for the cache (one Parquet per variable, state and year).
#' @param lang Language of messages: `"pt"` (default), `"en"` or `"es"`.
#' @param verbose Logical. Print progress.
#'
#' @return A `climasus_df` at stage `"climate"`, type `"brdwgd"`, with `code_muni`
#'   (6 digits), `date` and one column per variable, ready for [sus_grid_join()].
#'
#' @details Reading the remote files needs the DuckDB `httpfs` extension, which
#'   DuckDB installs once (under `~/.duckdb`) on first use.
#'
#' @references
#' Xavier, A. C., Scanlon, B. R., King, C. W., & Alves, A. I. (2022). New improved
#' Brazilian daily weather gridded data (1961-2020). *International Journal of
#' Climatology*, 42(16), 8390-8404. \doi{10.1002/joc.7731}
#'
#' Saldanha, R. F. (2024). Zonal statistics of weather indicators for Brazilian
#' municipalities from the BR-DWGD project (CC BY 4.0). \doi{10.5281/zenodo.13906834}
#'
#' @examples
#' \dontrun{
#' mg <- sus_grid_brdwgd(years = 2014:2023, uf = "MG", vars = c("tmax", "tmin", "pr"))
#' combined <- sus_grid_join(health_data, mg, lag_days = 7)
#' }
#'
#' @export
sus_grid_brdwgd <- function(
    years,
    months         = 1:12,
    vars           = c("tmax", "tmin", "pr"),
    municipalities = NULL,
    uf             = NULL,
    use_cache      = TRUE,
    cache_dir      = "~/.climasus4r_cache/brdwgd",
    lang           = "pt",
    verbose        = TRUE) {

  if (!is.character(lang) || length(lang) != 1 || !lang %in% c("pt", "en", "es")) {
    cli::cli_abort("{.arg lang} must be one of 'pt', 'en', or 'es'.")
  }
  msg <- .brdwgd_msgs[[lang]]

  if (missing(years) || !is.numeric(years) || length(years) == 0 || anyNA(years) ||
      any(years < 1961 | years > 2024)) {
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
  rlang::check_installed("DBI")

  codes <- .brdwgd_codes(municipalities, msg)
  ufs <- .brdwgd_ufs(uf, codes, msg)
  if (2024L %in% years) cli::cli_warn(msg$partial_2024)

  # tmean is built from tmax and tmin
  needed <- unique(unlist(lapply(vars, function(v) if (v == "tmean") c("tmax", "tmin") else v)))
  cache_dir <- path.expand(cache_dir)

  series <- lapply(needed, function(v) {
    .brdwgd_read(v, ufs, years, cache_dir, use_cache, msg, verbose)
  })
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
                    source = "BR-DWGD 3.2.3, zonal mean (doi:10.5281/zenodo.13906834)"),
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
    years = "{.arg years} deve conter anos entre 1961 e 2024 (o BR-DWGD por munic\u00edpio termina em 2024).",
    months = "{.arg months} deve conter inteiros entre 1 e 12.",
    vars = "Vari\u00e1vel inv\u00e1lida em {.arg vars}. Use: {valid}.",
    uf = "{.arg uf} deve conter siglas de estados, ex.: \"MG\".",
    codes = "{.arg municipalities} deve ter c\u00f3digos IBGE de 6 ou 7 d\u00edgitos (coluna {.field code_muni}).",
    partial_2024 = "BR-DWGD: os dados de 2024 v\u00e3o somente at\u00e9 20/03/2024.",
    reading = "BR-DWGD: lendo {v} ({n} ano(s)) do Zenodo...",
    read_error = "N\u00e3o foi poss\u00edvel ler o BR-DWGD no Zenodo. Tente novamente; os anos j\u00e1 salvos no cache s\u00e3o reaproveitados.",
    missing_codes = "Munic\u00edpios sem dados no BR-DWGD: {missing_codes}.",
    no_data = "Nenhum dado encontrado para os par\u00e2metros informados.",
    done = "BR-DWGD: {n} observa\u00e7\u00f5es, {m} munic\u00edpio(s)."
  ),
  en = list(
    years = "{.arg years} must contain years from 1961 to 2024 (municipal BR-DWGD ends in 2024).",
    months = "{.arg months} must contain integers from 1 to 12.",
    vars = "Invalid variable in {.arg vars}. Use: {valid}.",
    uf = "{.arg uf} must contain state abbreviations, e.g. \"MG\".",
    codes = "{.arg municipalities} must hold 6- or 7-digit IBGE codes (column {.field code_muni}).",
    partial_2024 = "BR-DWGD: 2024 data only go up to 20/03/2024.",
    reading = "BR-DWGD: reading {v} ({n} year(s)) from Zenodo...",
    read_error = "Could not read BR-DWGD from Zenodo. Try again; years already cached are reused.",
    missing_codes = "Municipalities without BR-DWGD data: {missing_codes}.",
    no_data = "No data found for these parameters.",
    done = "BR-DWGD: {n} observations, {m} municipality/ies."
  ),
  es = list(
    years = "{.arg years} debe contener a\u00f1os entre 1961 y 2024 (el BR-DWGD municipal termina en 2024).",
    months = "{.arg months} debe contener enteros entre 1 y 12.",
    vars = "Variable inv\u00e1lida en {.arg vars}. Use: {valid}.",
    uf = "{.arg uf} debe contener siglas de estados, ej.: \"MG\".",
    codes = "{.arg municipalities} debe tener c\u00f3digos IBGE de 6 o 7 d\u00edgitos (columna {.field code_muni}).",
    partial_2024 = "BR-DWGD: los datos de 2024 solo llegan hasta el 20/03/2024.",
    reading = "BR-DWGD: leyendo {v} ({n} a\u00f1o(s)) de Zenodo...",
    read_error = "No fue posible leer el BR-DWGD en Zenodo. Intente de nuevo; los a\u00f1os ya guardados se reutilizan.",
    missing_codes = "Municipios sin datos en BR-DWGD: {missing_codes}.",
    no_data = "No se encontraron datos para estos par\u00e1metros.",
    done = "BR-DWGD: {n} observaciones, {m} municipio(s)."
  )
)
