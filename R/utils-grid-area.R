# Shared internal helpers for the `raster_area` argument used across all
# sus_grid_*() functions (sus_grid_chirps, sus_grid_era5, sus_grid_pdsi,
# sus_grid_pollution_ghap, sus_grid_pollution_merra2).
#
# `raster_area` accepts:
#   FALSE            -- return cached file paths (unchanged legacy behavior)
#   TRUE             -- return an in-memory SpatRaster, full extent
#   sf object        -- return an in-memory SpatRaster cropped + masked to it
#   character (2-letter UF, e.g. "MT") -- auto-download the state boundary
#                        via geobr (cached) and crop + mask to it

#' Resolve `raster_area` into a `terra::SpatVector` (or `NULL`)
#'
#' @param raster_area FALSE, TRUE, an `sf` object, or a 2-letter UF code.
#' @param raster_crs Target CRS (from the raster being cropped) to
#'   reproject the resolved area into.
#' @param cache_dir,use_cache,lang,verbose Passed to the state-boundary
#'   download/cache helper when `raster_area` is a UF code.
#' @return `NULL` when no area-specific crop should be applied (i.e.
#'   `raster_area = TRUE`), otherwise a `terra::SpatVector` ready to pass
#'   to [terra::crop()] / [terra::mask()].
#' @keywords internal
#' @noRd
.sus_grid_resolve_area <- function(raster_area, raster_crs, cache_dir,
                                    use_cache, lang, verbose) {
  if (isTRUE(raster_area)) return(NULL)

  rlang::check_installed("sf", reason = "required to resolve raster_area.")

  if (inherits(raster_area, "sf")) {
    return(terra::vect(sf::st_transform(raster_area, raster_crs)))
  }

  if (is.character(raster_area) && length(raster_area) == 1L) {
    rlang::check_installed("geobr", reason = "required to auto-download state boundaries.")
    uf <- toupper(raster_area)
    state_sf <- get_spatial_data_with_cache(
      level = "state", year = 2020, cache_dir = cache_dir,
      use_cache = use_cache, lang = lang, verbose = verbose
    )
    match_col <- intersect(c("abbrev_state", "code_state"), names(state_sf))
    hit <- state_sf[toupper(as.character(state_sf[[match_col[1]]])) == uf, ]
    if (nrow(hit) == 0L) {
      cli::cli_abort(c(
        "{.arg raster_area} = {.val {raster_area}} did not match any Brazilian state.",
        "i" = "Use a 2-letter UF code (e.g. {.val MT}), an {.cls sf} object, or {.code TRUE}/{.code FALSE}."
      ))
    }
    return(terra::vect(sf::st_transform(hit, raster_crs)))
  }

  cli::cli_abort(c(
    "{.arg raster_area} must be {.code TRUE}, {.code FALSE}, an {.cls sf} object, or a 2-letter UF code.",
    "x" = "Got class {.cls {class(raster_area)}}."
  ))
}

#' Crop + mask a raster to a resolved area, if any
#' @param r A `terra::SpatRaster`.
#' @param area_vect `NULL` (no-op) or a `terra::SpatVector` from
#'   `.sus_grid_resolve_area()`.
#' @return The (possibly cropped + masked) `SpatRaster`.
#' @keywords internal
#' @noRd
.sus_grid_crop_mask <- function(r, area_vect) {
  if (is.null(area_vect)) return(r)
  r <- terra::crop(r, area_vect)
  terra::mask(r, area_vect)
}

#' Turn health data into one polygon per municipality
#'
#' `sf` input with one row per unit (e.g. from geobr) only gets `code_muni`.
#' Health data -- data.frame, `climasus_df`, lazy Arrow/DuckDB table, or an
#' `sf` with repeated rows (from [sus_spatial_join()]) -- is reduced to its
#' municipalities; the residence code has priority. Polygons come from the
#' data's own geometry or, without it, from the same cached municipality
#' layer that [sus_spatial_join()] uses.
#' @noRd
.sus_grid_units <- function(x, verbose, lang) {
  if (!inherits(x, "sf") && is.data.frame(x) &&
      any(vapply(x, inherits, logical(1), "sfc"))) {
    x <- sf::st_as_sf(x)
  }
  col <- intersect(c(
    "code_muni", "codigo_municipio_residencia", "residence_municipality_code",
    "municipio_residencia", "residence_municipality", "CODMUNRES", "ID_MN_RESI",
    "MUNIC_RES", "MUN_RES", "CD_MUN", "CD_GEOCMU", "code_municipality"
  ), if (inherits(x, "tbl_lazy")) dplyr::tbl_vars(x) else names(x))[1]

  # Keep the geometry in DuckDB until duplicate municipality rows are removed.
  if (inherits(x, "duckspatial_df") && !is.na(col)) {
    geom <- duckspatial::ddbs_geom_col(x)
    units <- dplyr::select(dplyr::ungroup(x), dplyr::all_of(c(col, geom)))
    units <- dplyr::distinct(units)
    x <- duckspatial::ddbs_collect(units, as = "sf")
  }

  if (inherits(x, "sf")) {
    if (is.na(col)) return(x)
    if (!anyDuplicated(x[[col]])) {
      x$code_muni <- as.character(x[[col]])
      return(x)
    }
  } else {
    if (is.na(col)) {
      cli::cli_abort(c(switch(lang,
        en = "No municipality column found in {.arg municipalities}.",
        es = "No se encontr\u00f3 columna de municipio en {.arg municipalities}.",
        "Nenhuma coluna de munic\u00edpio em {.arg municipalities}."),
        "i" = "{.val code_muni} / {.val codigo_municipio_residencia}"
      ))
    }
    # only the distinct codes are loaded, so lazy tables stay cheap
    x <- as.data.frame(dplyr::collect(dplyr::distinct(
      dplyr::select(dplyr::ungroup(x), dplyr::all_of(col)))))
  }
  names(x)[names(x) == col] <- "code_muni"
  ids <- substr(as.character(x$code_muni), 1L, 7L)

  if (inherits(x, "sf")) {
    x$code_muni <- ids
    units <- x[!is.na(ids) & !duplicated(ids), "code_muni"]
  } else {
    g <- get_spatial_munic_cache(
      level = "munic", cache_dir = path.expand("~/.climasus4r_cache/spatial"),
      use_cache = TRUE, lang = lang, verbose = verbose)   # boundaries, not climate data
    if (is.null(g)) {
      cli::cli_abort(c(switch(lang,
        en = "Could not obtain the municipality polygons (geobr download failed).",
        es = "No se pudieron obtener los pol\u00edgonos municipales (fall\u00f3 geobr).",
        "N\u00e3o foi poss\u00edvel obter os pol\u00edgonos municipais (falha no geobr)."),
        "i" = "{.arg municipalities}: {.cls sf}"
      ))
    }
    ids6 <- unique(substr(ids[!is.na(ids)], 1L, 6L))
    units <- g[substr(as.character(g$code_muni), 1L, 6L) %in% ids6, "code_muni"]
    units$code_muni <- as.character(units$code_muni)
    n_miss <- length(ids6) - nrow(units)
    if (nrow(units) == 0L) {
      cli::cli_abort(switch(lang,
        en = "No municipality polygon found for these codes.",
        es = "Ning\u00fan pol\u00edgono municipal para estos c\u00f3digos.",
        "Nenhum pol\u00edgono municipal para esses c\u00f3digos."))
    }
    if (n_miss > 0L) {
      cli::cli_alert_warning(switch(lang,
        en = "{n_miss} municipality code(s) without polygon ignored.",
        es = "{n_miss} c\u00f3digo(s) de municipio sin pol\u00edgono ignorado(s).",
        "{n_miss} c\u00f3digo(s) de munic\u00edpio sem pol\u00edgono ignorado(s)."))
    }
  }
  sf::st_make_valid(units)
}
