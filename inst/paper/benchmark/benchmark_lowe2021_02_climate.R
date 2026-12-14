# ---------------------------------------------------------------------------
# Benchmark 3 -- step 2: microregion polygons and monthly climate exposures
# for Lowe et al. (2021).
#
# Lowe et al. used CRU TS 4.04 Tmin (0.5 deg) and CRU self-calibrated PDSI;
# here: ERA5-Land daily minimum temperature (sus_grid_era5, ~10 km, averaged
# to monthly means of daily minima) and TerraClimate PDSI (sus_grid_pdsi,
# ~4 km), both area-weighted over the 558 IBGE microregions.
# ---------------------------------------------------------------------------
library(climasus4r)
library(dplyr)
library(sf)

out_dir <- "inst/paper/benchmark/data/lowe2021"
years   <- 2000:2019   # 2000 only feeds the lags of 2001

# 1. Microregions = union of municipalities by IBGE microregion code ---------
lookup <- jsonlite::fromJSON(
  "https://servicodados.ibge.gov.br/api/v1/localidades/municipios",
  simplifyVector = FALSE
)
lookup <- tibble::tibble(
  code_muni  = vapply(lookup, function(x) x$id, numeric(1)),
  code_micro = vapply(lookup, function(x) if (is.null(x$microrregiao)) NA_real_
                      else x$microrregiao$id, numeric(1))
)
saveRDS(lookup, file.path(out_dir, "muni_micro_lookup.rds"))

sf::sf_use_s2(FALSE)
micro <- geobr::read_municipality(year = 2020, simplified = TRUE,
                                  showProgress = FALSE, cache = FALSE) |>
  dplyr::inner_join(lookup, by = "code_muni") |>
  dplyr::group_by(code_micro) |>
  dplyr::summarise(.groups = "drop") |>
  sf::st_make_valid() |>
  dplyr::mutate(code_muni = as.character(code_micro))  # ID column read by sus_grid_*()
stopifnot(nrow(micro) == 558)
saveRDS(micro, file.path(out_dir, "micro_558.rds"))

# 2. PDSI (TerraClimate, monthly) --------------------------------------------
pdsi <- sus_grid_pdsi(years = years, municipalities = micro, lang = "en")

# 3. Tmin (ERA5-Land daily minimum -> monthly mean) --------------------------
tmin <- sus_grid_era5(years = years, vars = "t2m_min",
                      municipalities = micro, lang = "en") |>
  dplyr::mutate(date = lubridate::floor_date(date, "month")) |>
  dplyr::summarise(tmin = mean(tair_min_c, na.rm = TRUE),
                   .by = c(code_muni, date))

clim <- dplyr::full_join(tibble::as_tibble(pdsi), tmin, by = c("code_muni", "date")) |>
  dplyr::transmute(code_micro = as.integer(code_muni), date, pdsi, tmin)
saveRDS(clim, file.path(out_dir, "climate_micro_month.rds"))
