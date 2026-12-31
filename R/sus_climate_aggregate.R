#' Integration of Climate and Health Data
#'
#' @description
#' `sus_climate_aggregate()` aggregates meteorological data to DATASUS health data
#' using epidemiologically rigorous temporal strategies. The function links each
#' health record to the nearest climate station (by Euclidean distance) and applies
#' the requested temporal window.
#'
#' This is the climate-health integration step. Run it after
#' [sus_spatial_join()] (health side, stage `"spatial"`) and after
#' [sus_climate_inmet()] / [sus_climate_fill_inmet()] /
#' [sus_climate_compute_indicators()] (climate side, stage `"climate"`).
#' Hourly climate data are first aggregated to daily resolution. Windows are
#' retroactive (see Details). It is built for INMET-style columns; UNIPLU data
#' ([sus_climate_uniplu()]) only provide `rainfall_mm`.
#'
#' @param health_data A `climasus_df` at stage `"spatial"` produced by
#'   [sus_spatial_join()] (other stages raise an error; a plain tibble is
#'   rejected). Must contain columns `date` (Date), `code_muni` (character), and
#'   geometry column `geom`.
#' @param climate_data A `climasus_df` at stage `"climate"`, from one of two
#'   sources. Its date range must overlap the health data (no overlap is an
#'   error; partial overlap is a warning).
#'   \itemize{
#'     \item Weather stations (e.g. [sus_climate_fill_inmet()] or
#'       [sus_climate_compute_indicators()]): `date` (Date or POSIXct),
#'       `station_code`, `latitude`, `longitude` and climate variables. Each
#'       municipality is matched to its nearest station.
#'     \item Municipality grids (`sus_grid_*()`, e.g. [sus_grid_brdwgd()]):
#'       `code_muni`, `date` and the variables, recognised by having
#'       `code_muni` and no `station_code`. They are joined by `code_muni`, with
#'       no spatial matching. Keep them daily to use windows and lags, which are
#'       counted in days.
#'   }
#' @param climate_var Character vector of climate columns to aggregate, e.g.
#'   `"tair_max_c"` or `c("tair_max_c", "rh_mean_porc")`, or `"all"` (default;
#'   `NULL` is treated as `"all"`) to use every known variable present in
#'   `climate_data`. Names not available are dropped with a warning; an error
#'   is raised if none remain.
#'
#'   Available variables are grouped as follows:
#'
#'   **Atmospheric pressure:**
#'   - `"patm_mb"`, `"patm_max_mb"`, `"patm_min_mb"`
#'
#'   **Air temperature:**
#'   - `"tair_dry_bulb_c"`, `"tair_max_c"`, `"tair_min_c"`
#'
#'   **Dew point temperature:**
#'   - `"dew_tmean_c"`, `"dew_tmax_c"`, `"dew_tmin_c"`
#'
#'   **Relative humidity:**
#'   - `"rh_mean_porc"`, `"rh_max_porc"`, `"rh_min_porc"`
#'
#'   **Precipitation:**
#'   - `"rainfall_mm"`
#'
#'   **Wind:**
#'   - `"ws_2_m_s"` (mean wind speed),
#'   - `"ws_gust_m_s"` (wind gust),
#'   - `"wd_degrees"` (wind direction)
#'
#'   **Solar radiation:**
#'   - `"sr_kj_m2"`
#'
#'   **Biometeorological indices:**
#'   - `"wbgt_c"` (Wet Bulb Globe Temperature)
#'   - `"hi_c"` (Heat Index)
#'   - `"thi_c"` (Temperature-Humidity Index)
#'   - `"wcet_c"` (Wind Chill Equivalent Temperature)
#'   - `"wct_c"` (Wind Chill Temperature)
#'   - `"et_c"` (Effective Temperature)
#'   - `"utci_c"` (Universal Thermal Climate Index)
#'   - `"pet_c"` (Physiological Equivalent Temperature)
#'
#'   **Thermal indices (degree-days):**
#'   - `"cdd_c"` (Cooling Degree Days)
#'   - `"hdd_c"` (Heating Degree Days)
#'   - `"gdd_c"` (Growing Degree Days)
#'
#'   **Derived variables:**
#'   - `"diurnal_range_c"` (daily temperature range)
#'   - `"vapor_pressure_kpa"` (saturation vapor pressure)
#'
#'   **Notes:**
#'   - Not all variables may be available in `climate_data`. Use `names(climate_data)`
#'     to inspect available columns.
#'   - When `"all"` is used, only existing variables in the dataset are selected.
#'   - Derived and index variables depend on prior processing with
#'     `sus_climate_fill_inmet()` or feature engineering steps.
#' @param time_unit Single character string: temporal unit to which climate
#'   data are aggregated before the join. Hourly input is always aggregated to
#'   day first. Periods are dated by their first day, as in
#'   [sus_data_aggregate()]:
#'   \itemize{
#'     \item `"day"` (default), `"week"` (Sunday to Saturday) or `"epiweek"`
#'       (same weeks, plus `epi_year` and `epi_week`, the Brazilian
#'       epidemiological week).
#'     \item `"month"`, `"bimonth"`, `"quarter"`, `"halfyear"`, `"year"`.
#'     \item `"season"`: DJF, MAM, JJA, SON (December starts the summer of the
#'       following January and February).
#'     \item Multiples such as `"5 days"`, `"14 days"` or `"3 months"`.
#'   }
#'   The health `date` is matched against the start date of each period, so
#'   aggregate the health data with the same unit.
#' @param temporal_strategy Single character string, temporal matching
#'   strategy (partial matching allowed; invalid values error). Default
#'   `"exact"`. Options:
#'   \describe{
#'     \item{`"exact"`}{Exact date match (same-day temperature for acute heat-related mortality).}
#'     \item{`"discrete_lag"`}{Climate value exactly L days before event.}
#'     \item{`"moving_window"`}{Sliding window (t-W, t): the total for rainfall and solar
#'       radiation (`<var>_sum_w<W>`), the mean for the others (`<var>_mean_w<W>`).
#'       Missing days are left out of the total, within the `min_obs` limit. **RECOMMENDED** for cumulative exposure.}
#'     \item{`"offset_window"`}{Aggregates historical interval (t-W2, t-W1), ignoring recent days.}
#'     \item{`"distributed_lag"`}{Creates lag matrix 0 to L for DLNM modeling.}
#'     \item{`"degree_days"`}{Calculates Growing Degree Days (GDD) for thermal stress.}
#'     \item{`"seasonal"`}{`season_<var>`: the last climate season (DJF, MAM, JJA, SON)
#'       that had ended before the event, so no later day is read. December
#'       belongs to the following summer. Total for rainfall and radiation,
#'       mean otherwise; `NA` below `min_obs`.}
#'     \item{`"threshold_exceedance"`}{Counts days exceeding threshold (e.g., heatwaves).}
#'     \item{`"cold_wave_exceedance"`}{Counts days below `threshold_value` (required)
#'       in the window `window_days` (required).}
#'     \item{`"weighted_window"`}{Weighted mean with decay function.}
#'   }
#' @param climate_region Single character string, climate classification used to
#'   adapt defaults. `"auto"` (default) detects it from the mean station latitude
#'   (> -5 tropical; -5 to -20 subtropical; < -20 temperate). Or one of
#'   `"tropical"` (North, Northeast), `"subtropical"` (Center-West, Southeast),
#'   `"temperate"` (South); anything else errors.
#' @param window_days Single positive integer (e.g. `7`, `14`): window length
#'   in days, covering `t-window_days` to `t`. Required for `moving_window`,
#'   `degree_days`, `threshold_exceedance`, `cold_wave_exceedance` and
#'   `weighted_window`; ignored by the other strategies.
#' @param lag_days Non-negative integer vector. For `discrete_lag`: the lags in
#'   days, e.g. `7` or `c(0, 7, 14)` (sorted, duplicates dropped; each lag
#'   creates its own column). For `distributed_lag`: the maximum lag `L`; a
#'   vector uses `max(lag_days)` and lags `0:L` are created (use `0:14` or `14`
#'   alike). Required for these two strategies, ignored otherwise.
#' @param offset_days Numeric vector of length 2 (non-negative integers), e.g.
#'   `c(7, 14)`, for `offset_window`. The pair is sorted, so `c(14, 7)` is
#'   equivalent; it aggregates from `t-14` to `t-7`. Required for
#'   `offset_window`, ignored otherwise.
#' @param temp_base Single non-negative number (degC), base for `degree_days`.
#'   If `NULL` (default), uses the region default: 20 (tropical), 18
#'   (subtropical), 15 (temperate). Use 11 for *Aedes aegypti* development, 10
#'   for *Plasmodium*. A warning is shown if it differs by more than 3 degC
#'   from the regional default.
#' @param gdd_temp_var Single character string. Temperature column used by
#'   `degree_days`. Default `"tair_dry_bulb_c"`.
#' @param min_obs Numeric scalar in `[0, 1]`. Minimum proportion of valid
#'   (non-NA) daily observations required within a window for the result to be
#'   computed (otherwise `NA`). Used by the window strategies. Default `0.7`.
#' @param threshold_value Single number (degC) used by `threshold_exceedance`
#'   and `cold_wave_exceedance`. If `NULL`, `threshold_exceedance` uses the
#'   regional heat-wave threshold (tropical 35, subtropical 32, temperate 30);
#'   `cold_wave_exceedance` has no default and requires a value (e.g. `5`).
#' @param threshold_direction Single character string, `"above"` (default,
#'   value > threshold) or `"below"` (value < threshold). Only used by
#'   `threshold_exceedance`; `cold_wave_exceedance` always counts days below
#'   the threshold.
#' @param weights Numeric vector (optional, non-negative) for `weighted_window`,
#'   of length `window_days + 1`, from the event day (position 1) to the oldest
#'   day (position `window_days + 1`). If `NULL`, linearly decreasing weights
#'   from 1.0 to 0.1 are generated. Ignored for other strategies.
#' @param lang Single character string. Message language: `"pt"`
#'   (Portuguese, default), `"en"` (English), or `"es"` (Spanish).
#' @param verbose Logical scalar. If `TRUE` (default), displays progress messages.
#'
#' @param max_fallback_km Station input only. When the nearest station has no
#'   value on a day, the 2nd or 3rd nearest supplies it if it is within this
#'   distance of the municipality. Default `100`; `0` never substitutes.
#'
#' @return A `climasus_df` (tibble) with the original health data and the
#'   integrated climate variables as new columns (names depend on the strategy,
#'   e.g. threshold/lag/window suffixes; strategies other than `"exact"` also
#'   add the same-day value of each variable). Whether the `geom` column
#'   is preserved depends on the strategy. `sus_meta()`: `system` kept from the health data, `stage` set
#'   to `"climate"`, `type` set to the `temporal_strategy`, and a history entry
#'   describing the parameters.
#'
#' @seealso
#' * [sus_spatial_join()] to prepare `health_data`
#' * [sus_climate_inmet()], [sus_climate_fill_inmet()] and
#'   [sus_climate_compute_indicators()] to prepare `climate_data`
#' * [sus_climate_plot_aggregate()] to visualise the result
#'
#' @details
#' ## Temporal Strategies Epidemiological Foundations
#'
#' The choice of strategy should reflect the hypothesized biological mechanism:
#'
#' - **exact**: Immediate effects (heat stroke, hemorrhagic stroke)
#' - **discrete_lag**: Known delayed effect (e.g., temperature 7 days before influences dengue)
#' - **moving_window**: Cumulative exposure without specific lag.
#' - **offset_window**: Defined incubation period (e.g., temperature 14-7 days before death)
#' - **distributed_lag**: Distributed lag analysis (DLNM); generates exposure matrix for `dlnm::crossbasis()`
#' - **degree_days**: Thermal threshold for vector development. GDD above temperature base accumulates over window_days.
#' - **seasonal**: Seasonal climate patterns for ecological or long-term studies
#' - **threshold_exceedance**: Counts days exceeding threshold (ideal for heatwaves)
#' - **cold_wave_exceedance**: Counts days below threshold (ideal for cold extremes in southern regions)
#' - **weighted_window**: Weighted mean modeling biological decay of exposure
#'
#' ## Regional Climate Considerations
#'
#' The function automatically adapts to Brazil's diverse climates:
#'
#' **Tropical (North, Northeast):** Mean temperature 24-28degC, recommended temp_base 20degC (human health),
#' heatwave threshold Tmax > 35degC, high autocorrelation.
#'
#' **Subtropical (Center-West, Southeast):** Mean temperature 18-26degC, recommended temp_base 18degC,
#' heatwave threshold Tmax > 32degC, moderate autocorrelation.
#'
#' **Temperate (South):** Mean temperature 12-24degC, recommended temp_base 15degC,
#' heatwave threshold Tmax > 30degC, **coldwave threshold Tmin < 5degC** (critical),
#' low autocorrelation.
#'
#' ## Data quality rules
#'
#' - Missing is never zero: a day without data is `NA`. A window, season or
#'   period with less than `min_obs` of its days is `NA`. Totals that pass use
#'   the days available, so they can be below the true total.
#' - Repeated records for the same place and date are an error.
#' - Station input: each value comes from the nearest station; its gaps are
#'   filled by the 2nd or 3rd nearest only within `max_fallback_km`.
#'   `station_code` and `station_distance_km` report the nearest one;
#'   `sus_meta(x, "history")` says how much came from the others.
#' - Sub-daily data are reduced to days (UTC) first: totals for rainfall and
#'   radiation, maximum or minimum for the max/min variables, circular mean for
#'   wind direction, mean otherwise.
#' - Climate data by week, month, etc. (from `time_unit` or already summarised)
#'   only work with `"exact"`, as the other strategies count days;
#'   `"discrete_lag"` also takes weeks, with lags multiple of 7.
#' - Municipalities without geometry get `NA` with station input.
#' - With `climate_var = "all"`, the exceedance strategies use temperatures only.
#' - Columns already in `health_data` are kept; the new ones get `.clim1`, etc.
#'
#' ## Causal Inference & Look-Ahead Bias
#'
#' This function uses **retroactive windows** (t-W, t), never symmetric windows (t-W, t+W).
#' The climate of day t+7 cannot cause a health event on day t. This design prevents
#' look-ahead bias, a common methodological error in environmental epidemiology.
#'
#'
#' @references
#' Gasparrini, A. (2011). Distributed lag linear and non-linear models in R: the package dlnm.
#' *Journal of Statistical Software*, 43(8), 1-20.
#'
#' Silveira, I. H., et al. (2023). Heat waves and mortality in the Brazilian Amazon.
#' *International Journal of Hygiene and Environmental Health*, 248, 114109.
#'
#' Marengo, J. A., et al. (2023). A cold wave of winter 2021 in central South America.
#' *Climate Dynamics*, 61, 3-4.
#'
#' @examples
#' \dontrun{
#' # Prepare data
#' df_health <- sus_data_import() |>
#'   sus_data_clean_encoding() |>
#'   sus_data_standardize() |>
#'   sus_spatial_join(level = "munic")
#'
#' df_climate <- sus_climate_inmet(years = 2023, uf = "AM") |>
#'   sus_climate_fill_inmet(target_var = "all", parallel = TRUE)
#'
#' # Example 1: Exact match (same-day temperature)
#' df_exact <- sus_climate_aggregate(
#'   health_data = df_health,
#'   climate_data = df_climate,
#'   climate_var = "tair_dry_bulb_c",
#'   temporal_strategy = "exact"
#' )
#'
#' # Example 2: Moving window (cumulative exposure, RECOMMENDED)
#' df_moving <- sus_climate_aggregate(
#'   health_data = df_health,
#'   climate_data = df_climate,
#'   temporal_strategy = "moving_window",
#'   window_days = 14
#' )
#'
#' # Example 3: Regional adaptation (auto-detect)
#' df_regional <- sus_climate_aggregate(
#'   health_data = df_health,
#'   climate_data = df_climate,
#'   climate_region = "auto",
#'   temporal_strategy = "threshold_exceedance",
#'   window_days = 7
#' )
#'
#' # Example 4: Cold waves (southern regions)
#' df_coldwave <- sus_climate_aggregate(
#'   health_data = df_health_south,
#'   climate_data = df_climate_south,
#'   climate_region = "temperate",
#'   temporal_strategy = "cold_wave_exceedance",
#'   window_days = 7,
#'   threshold_value = 5
#' )
#' }
#'
#' @export
sus_climate_aggregate <- function(
    health_data,
    climate_data,
    climate_var       = "all",
    time_unit         = "day",
    temporal_strategy = "exact",
    climate_region    = "auto",
    window_days       = NULL,
    lag_days          = NULL,
    offset_days       = NULL,
    temp_base         = NULL,
    gdd_temp_var      = "tair_dry_bulb_c",
    min_obs           = 0.7,
    threshold_value   = NULL,
    threshold_direction = "above",
    weights           = NULL,
    lang              = "pt",
    verbose           = TRUE,
    max_fallback_km   = 100
) {

  if (verbose) {
    title_msg <- switch(lang,
      "en" = "climasus4r - Integration of Climate and Health Data",
      "pt" = "climasus4r - Integra\u00e7\u00e3o de Dados Clim\u00e1ticos e de Sa\u00fade",
      "es" = "climasus4r - Integraci\u00f3n de Datos Clim\u00e1ticos y de Salud"
    )
    cli::cli_h1(title_msg)
  }
  
  msg <- .get_messages(lang)
  .check_time_unit(time_unit, "day", lang)
  temporal_strategy <- match.arg(
    temporal_strategy,
    choices = c(
      "exact", "discrete_lag", "moving_window",
      "offset_window", "distributed_lag", "degree_days", "seasonal",
      "threshold_exceedance", "weighted_window", "cold_wave_exceedance"
    )
  )
  if (!is.numeric(max_fallback_km) || length(max_fallback_km) != 1 || is.na(max_fallback_km) ||
      max_fallback_km < 0) {
    cli::cli_abort("{.arg max_fallback_km} must be a single non-negative number.")
  }

  # ===========================================================================
  # 1. HEALTH DATA VALIDATION
  # ===========================================================================
  system <- sus_meta(health_data, "system")
  .validate_health_input(health_data, lang, verbose)

  # ---------------------------------------------------------------------------
  # 2. CLIMATE DATA VALIDATION
  # ---------------------------------------------------------------------------
  .validate_climate_input(climate_data, lang, verbose)

  # ---------------------------------------------------------------------------
  # 3. TEMPORAL OVERLAP VALIDATION
  # ---------------------------------------------------------------------------
  .validate_date_overlap(health_data, climate_data, lang)

  # gridded data already comes by municipality: each one acts as its own "station"
  is_grid <- .is_grid_climate(climate_data)
  if (is_grid) {
    native <- sus_meta(climate_data, "temporal")$unit
    if (!identical(time_unit, "day") && !is.null(native) && native %in% names(.time_unit_levels)) {
      .check_time_unit(time_unit, native, lang)
    }
    climate_data <- .grid_as_stations(climate_data, health_data, lang)
  }

  # ---------------------------------------------------------------------------
  # 4. TARGET CLIMATE VARIABLES VALIDATION
  # ---------------------------------------------------------------------------
  all_vars <- is.null(climate_var) || identical(climate_var, "all")
  climate_var <- .validate_climate_var(
    climate_data, climate_var, lang,
    extra = if (is_grid) names(climate_data)[vapply(climate_data, is.numeric, logical(1))]
  )

  # ---------------------------------------------------------------------------
  # DETECT OR VALIDATE CLIMATE REGION
  # ---------------------------------------------------------------------------
  climate_region <- .detect_climate_region(
    if (is_grid && climate_region == "auto") .health_latitude(health_data, lang) else climate_data,
    climate_region, verbose, lang
  )
  
  if (verbose) {
    cli::cli_alert_info("Climate region: {climate_region}")
  }

  # ---------------------------------------------------------------------------
  # 4. NEW: GET REGION-SPECIFIC DEFAULTS
  # ---------------------------------------------------------------------------
  region_defaults <- .get_region_defaults(climate_region)
  
  # Apply region-specific defaults if user didn't specify
  if (is.null(temp_base)) {
    temp_base <- region_defaults$temp_base_health
    if (verbose) {
      cli::cli_alert_info("Using region-specific temp_base = {temp_base}degC for human health")
    }
  }
  
  # cold waves have no default: the heat-wave threshold would be meaningless
  if (is.null(threshold_value) && identical(temporal_strategy, "threshold_exceedance")) {
    threshold_value <- region_defaults$heatwave_threshold
    if (verbose && temporal_strategy == "threshold_exceedance") {
      cli::cli_alert_info("Using region-specific heatwave threshold = {threshold_value}degC")
    }
  }

   # ---------------------------------------------------------------------------
  # 9. NEW: VALIDATE REGIONAL APPROPRIATENESS
  # ---------------------------------------------------------------------------
    .validate_regional_appropriateness(
      temporal_strategy, climate_region, temp_base, threshold_value, 
      region_defaults, verbose, lang
    )
  # ---------------------------------------------------------------------------
  # 5. STRATEGY AND PARAMETER VALIDATION
  # ---------------------------------------------------------------------------
  window_days  <- .validate_window_days(temporal_strategy, window_days, lang)
  lag_days     <- .validate_lag_days(temporal_strategy, lag_days, lang)
  offset_days  <- .validate_offset_days(temporal_strategy, offset_days, lang)
  .validate_degree_days_params(temporal_strategy, climate_var, gdd_temp_var, temp_base)
  .validate_threshold_params(temporal_strategy, threshold_value, threshold_direction, lang)
  weights <- .validate_weights(temporal_strategy, window_days, weights, lang)
  if (!is.numeric(min_obs) || length(min_obs) != 1 || is.na(min_obs) || min_obs < 0 || min_obs > 1) {
    cli::cli_abort("{.arg min_obs} must be a number between 0 and 1.")
  }
  # a temperature threshold applied to rain or pressure means nothing
  if (temporal_strategy %in% c("threshold_exceedance", "cold_wave_exceedance") && all_vars) {
    climate_var <- grep("^(?!cdd|hdd|gdd|diurnal|dew).*_c$", climate_var, value = TRUE, perl = TRUE)
    if (length(climate_var) == 0) cli::cli_abort("No temperature variable: give {.arg climate_var}.")
  }


  # ---------------------------------------------------------------------------
  # 6. TEMPORAL PRE-AGGREGATION (sub-daily -> day -> time_unit)
  # ---------------------------------------------------------------------------
  if (verbose) cli::cli_progress_step(msg$aggregating)

  # repeated records would be counted twice in every total: refuse them
  repeated <- sum(duplicated(data.table::data.table(
    place = climate_data$station_code, date = as.numeric(climate_data$date)
  )))
  if (repeated > 0) {
    cli::cli_abort(c(
      "{.arg climate_data} has {repeated} repeated record(s) for the same place and date.",
      "i" = "Remove the duplicates (e.g. the same municipality with 6- and 7-digit codes)."
    ))
  }

  native <- sus_meta(climate_data, "temporal")$unit
  subdaily <- identical(native, "hour") ||
    (inherits(climate_data$date, "POSIXt") && any(format(climate_data$date, "%H%M%S") != "000000"))
  if (subdaily) {
    climate_data <- .aggregate_meteo_data(climate_data, time_unit = "day", min_obs = min_obs)
    native <- "day"
  }
  climate_data$date <- as.Date(climate_data$date)
  known <- !is.null(native) &&
    !inherits(try(.check_time_unit(native, "day", lang), silent = TRUE), "try-error")
  if (!known) native <- "day"

  # lags and windows count days: weekly or monthly values cannot fill them
  resolution <- if (identical(time_unit, "day")) native else time_unit
  weekly_lags <- temporal_strategy == "discrete_lag" && resolution %in% c("week", "epiweek") &&
    all(lag_days %% 7 == 0)
  if (resolution != "day" && temporal_strategy != "exact" && !weekly_lags) {
    cli::cli_abort(c(
      "{.arg temporal_strategy} = {.val {temporal_strategy}} counts days, but the climate data would be by {.val {resolution}} ({.arg time_unit}).",
      "i" = "Use daily climate data, or {.val exact}. {.val discrete_lag} also takes weeks, with lags multiple of 7."
    ))
  }
  # data already summarised to `time_unit` are used as they are
  if (!identical(time_unit, "day") && !identical(time_unit, native)) {
    climate_data <- .aggregate_meteo_data(climate_data, time_unit = time_unit,
                                          min_obs = min_obs, native = native)
    climate_data$date <- as.Date(climate_data$date)
  }

  if (verbose) cli::cli_progress_done()

  # days read before the first event: at least a year, so that a station is not
  # discarded because of a few days without data
  lookback <- max(365, window_days, lag_days, offset_days)
  if (all(is.na(health_data$date))) cli::cli_abort("{.arg health_data} has no valid {.field date}.")
  period <- range(as.Date(health_data$date), na.rm = TRUE)
  climate_data <- climate_data[climate_data$date >= period[1] - lookback &
                                 climate_data$date <= period[2], ]

  # ---------------------------------------------------------------------------
  # 7. SPATIAL MATCHING (stations -> municipalities)
  # ---------------------------------------------------------------------------
  if (verbose) cli::cli_progress_step(msg$spatial_match)

  needed <- if (temporal_strategy == "degree_days") gdd_temp_var else climate_var
  join_vars <- union(climate_var, needed)
  map <- NULL
  filled_share <- 0
  if (is_grid) {
    series <- dplyr::mutate(climate_data, code_muni = .data$station_code)
  } else {
    # stations with no value at all in the period cannot represent a municipality
    has_data <- rowSums(!is.na(as.data.frame(climate_data)[needed])) > 0
    stations <- climate_data[climate_data$station_code %in%
                               unique(climate_data$station_code[has_data]), ]
    map <- .match_stations(stations, health_data, verbose = verbose)
    # the nearest station always counts; the others only replace its gaps if close
    map <- map[map$rank == 1 | map$distance_km <= max_fallback_km, ]
    series <- .municipal_series(stations, map, join_vars)
    filled_share <- attr(series, "filled_share")
    far <- sum(map$rank == 1 & map$distance_km > 100)
    if (far > 0) {
      cli::cli_warn("{far} municipality(ies) more than 100 km from the nearest station: see {.field station_distance_km}.")
    }
  }
  if (verbose) cli::cli_progress_done()

  # ---------------------------------------------------------------------------
  # 8. TEMPORAL STRATEGY
  # ---------------------------------------------------------------------------
  if (verbose) cli::cli_progress_step(msg$temporal_join)

  new_cols <- .climate_strategy(
    health_data, series, climate_var, temporal_strategy, window_days, lag_days, offset_days,
    temp_base, gdd_temp_var, threshold_value, threshold_direction, weights, min_obs
  )
  if (!is.null(map)) {
    nearest <- map[map$rank == 1, ]
    i <- match(as.character(health_data$code_muni), nearest$code_muni)
    new_cols$station_code <- nearest$station_code[i]
    new_cols$station_distance_km <- round(nearest$distance_km[i], 1)
  }

  # columns already in health_data are kept: the new ones get .clim1, .clim2...
  wanted <- names(new_cols)
  names(new_cols) <- utils::tail(make.unique(c(names(health_data), wanted), sep = ".clim"),
                                 length(wanted))
  renamed <- names(new_cols)[names(new_cols) != wanted]
  if (length(renamed) > 0) {
    cli::cli_warn("Column(s) already in {.arg health_data}; new ones named {.field {renamed}}.")
  }
  df_agg <- health_data
  for (col in names(new_cols)) df_agg[[col]] <- new_cols[[col]]

  if (verbose) cli::cli_progress_done()
  
  # ---------------------------------------------------------------------------
  # 9. METADATA HISTORY CONSTRUCTION
  # ---------------------------------------------------------------------------
  agg_details <- c()
  
  # Temporal strategy (main)
  agg_details <- c(agg_details, sprintf("Strategy: %s", temporal_strategy))
  
  # Climate variables
  if (length(climate_var) <= 3) {
    agg_details <- c(
      agg_details,
      sprintf("Variables: %s", paste(climate_var, collapse = ", "))
    )
  } else {
    agg_details <- c(
      agg_details,
      sprintf(
        "Variables: %s and %d more",
        paste(utils::head(climate_var, 3), collapse = ", "),
        length(climate_var) - 3
      )
    )
  }
  
  # Climate region
  agg_details <- c(
    agg_details,
    sprintf("Climate region: %s (%s)", 
            climate_region,
            region_defaults$description)
  )
  
  # Time unit
  if (!is.null(time_unit) && time_unit != "day") {
    agg_details <- c(agg_details, sprintf("Time unit: %s", time_unit))
  }
  
  # Strategy-specific parameters
  if (temporal_strategy %in% c("moving_window", "degree_days", 
                                "threshold_exceedance", "weighted_window", 
                                "cold_wave_exceedance") && !is.null(window_days)) {
    agg_details <- c(agg_details, sprintf("Window: %d day(s)", window_days))
  }
  
  if (temporal_strategy == "discrete_lag" && !is.null(lag_days)) {
    if (length(lag_days) <= 3) {
      agg_details <- c(
        agg_details,
        sprintf("Lags: %s", paste(lag_days, collapse = ", "))
      )
    } else {
      agg_details <- c(
        agg_details,
        sprintf("Lags: %s and %d more", 
                paste(utils::head(lag_days, 3), collapse = ", "),
                length(lag_days) - 3)
      )
    }
  }
  
  if (temporal_strategy == "distributed_lag" && !is.null(lag_days)) {
    agg_details <- c(agg_details, sprintf("Max lag: %d day(s)", max(lag_days)))
  }
  
  if (temporal_strategy == "offset_window" && !is.null(offset_days)) {
    agg_details <- c(
      agg_details,
      sprintf("Offset window: [t-%d, t-%d]", offset_days[2], offset_days[1])
    )
  }
  
  if (temporal_strategy == "degree_days") {
    agg_details <- c(
      agg_details,
      sprintf("GDD temp base: %.1fdegC (var: %s)", temp_base, gdd_temp_var)
    )
  }
  
  if (temporal_strategy == "threshold_exceedance" && !is.null(threshold_value)) {
    dir_symbol <- if (threshold_direction == "above") ">" else "<"
    agg_details <- c(
      agg_details,
      sprintf("Threshold: %s %.1f", dir_symbol, threshold_value)
    )
  }
  
  if (temporal_strategy == "cold_wave_exceedance" && !is.null(threshold_value)) {
    agg_details <- c(
      agg_details,
      sprintf("Cold wave threshold: < %.1fdegC", threshold_value)
    )
  }
  
  if (temporal_strategy == "weighted_window" && !is.null(weights)) {
    agg_details <- c(
      agg_details,
      sprintf("Weighted window: %d weights provided", length(weights))
    )
  }
  
  # Minimum observations
  if (min_obs != 0.7) {
    agg_details <- c(agg_details, sprintf("Min obs: %.0f%%", min_obs * 100))
  }
  
  if (filled_share > 0) {
    agg_details <- c(agg_details, sprintf("%.1f%% of station values from the 2nd or 3rd nearest",
                                          100 * filled_share))
  }

  # Sub-daily aggregation note
  if (subdaily) {
    agg_details <- c(agg_details, "Hourly data aggregated to daily")
  }
  
  # Create history message
  history_msg <- sprintf(
    "Climate aggregation [%s]",
    paste(agg_details, collapse = " | ")
  )
  

  # ---------------------------------------------------------------------------
  # 9. METADATA UPDATE
  # ---------------------------------------------------------------------------
  df_agg <- .set_climate_agg_meta(df_agg, system, type=temporal_strategy, history_msg = history_msg)
  
  return(df_agg)
}


# =============================================================================
# VALIDATION HELPERS
# =============================================================================

#' Returns list of messages in selected language
#' @keywords internal
#' @noRd
.get_messages <- function(lang = "pt") {
  messages <- list(
    pt = list(
      aggregating   = "Aggregating temporal data...",
      spatial_match = "Performing spatial matching...",
      temporal_join = "Integrating temporal data..."
    ),
    en = list(
      aggregating   = "Aggregating temporal data...",
      spatial_match = "Performing spatial matching...",
      temporal_join = "Integrating temporal data..."
    ),
    es = list(
      aggregating   = "Agregando datos temporales...",
      spatial_match = "Realizando coincidencia espacial...",
      temporal_join = "Integrando datos temporales..."
    )
  )
  messages[[lang]] %||% messages[["en"]]
}



#' Validates health data object
#' @keywords internal
#' @noRd
.validate_health_input <- function(health_data, lang, verbose) {
  if (!inherits(health_data, "climasus_df")) {
    cli::cli_abort(.msg_not_climasus_df(lang, "health"))
  }
  current_stage  <- sus_meta(health_data, "stage")
  required_stage <- "spatial"
  if (is.null(current_stage) || current_stage != required_stage) {
    cli::cli_abort(.msg_wrong_stage(
      lang, "health", current_stage, required_stage, "sus_spatial_join(...)"
    ))
  }
  if (verbose) cli::cli_alert_success(.msg_stage_validated(lang))
}


#' Validates climate data object
#' @keywords internal
#' @noRd
.validate_climate_input <- function(climate_data, lang, verbose) {
  if (!inherits(climate_data, "climasus_df")) {
    cli::cli_abort(.msg_not_climasus_df(lang, "climate"))
  }
  current_stage  <- sus_meta(climate_data, "stage")
  required_stage <- "climate"
  if (is.null(current_stage) || current_stage != required_stage) {
    cli::cli_abort(.msg_wrong_stage(
      lang, "climate", current_stage, required_stage,
      "sus_climate_inmet(...) followed by sus_climate_fill_inmet(..., evaluation = FALSE) and sus_climate_compute_indicators(...)"
    ))
  }
  # Aceita dados provenientes de sus_climate_fill_inmet() (source = "INMET") ou
  # sus_climate_compute_indicators() (source = "compute_indicators" ou NULL).
  # Quando os metadados temporais estão ausentes ou o source é desconhecido,
  # emite aviso em vez de abortar — compatibilidade com pipelines externos.
  temporal_meta <- sus_meta(climate_data, "temporal")
  valid_sources <- c("INMET", "compute_indicators", "indicators")
  if (!.is_grid_climate(climate_data) && !is.null(temporal_meta) &&
      !is.null(temporal_meta$source) &&
      !temporal_meta$source %in% valid_sources) {
    cli::cli_warn(paste0(
      "climate_data source '", temporal_meta$source, "' is not in the ",
      "recognized list (", paste(valid_sources, collapse = ", "), "). ",
      "Proceeding with caution."
    ))
  }
  if (verbose) cli::cli_alert_success(.msg_stage_validated(lang))
}


# sus_grid_* tables: one row per municipality and date, no stations
#' @noRd
.is_grid_climate <- function(climate_data) {
  !"station_code" %in% names(climate_data) && "code_muni" %in% names(climate_data)
}

# Keeps the municipalities of the health data, written with its own codes (grids
# may carry 6 or 7 digits), in the station columns the pipeline groups by
#' @noRd
.grid_as_stations <- function(climate_data, health_data, lang) {
  codes <- unique(as.character(health_data$code_muni))
  grid <- as.data.frame(climate_data)
  code <- codes[match(substr(as.character(grid$code_muni), 1L, 6L), substr(codes, 1L, 6L))]
  grid <- grid[!is.na(code), !names(grid) %in% c("code_muni", "geom", "geometry", .time_unit_cols)]
  if (nrow(grid) == 0) {
    cli::cli_abort(switch(lang,
      en = "No {.field code_muni} of {.arg health_data} is in {.arg climate_data}.",
      es = "Ning\u00fan {.field code_muni} de {.arg health_data} est\u00e1 en {.arg climate_data}.",
      "Nenhum {.field code_muni} de {.arg health_data} est\u00e1 em {.arg climate_data}."))
  }
  grid$station_code <- grid$station_name <- code[!is.na(code)]
  structure(tibble::as_tibble(grid), sus_meta = attr(climate_data, "sus_meta"),
            class = c("climasus_df", "tbl_df", "tbl", "data.frame"))
}

# Grids have no station coordinates: the region comes from the municipalities
#' @noRd
.health_latitude <- function(health_data, lang) {
  lat <- tryCatch({
    box <- sf::st_bbox(sf::st_as_sf(health_data))
    mean(c(box[["ymin"]], box[["ymax"]]))
  }, error = function(e) NA_real_)
  if (!is.finite(lat)) {
    cli::cli_abort(switch(lang,
      en = "No geometry in {.arg health_data}: give {.arg climate_region}.",
      es = "{.arg health_data} no tiene geometr\u00eda: indique {.arg climate_region}.",
      "{.arg health_data} sem geometria: informe {.arg climate_region}."))
  }
  list(latitude = lat)
}

#' Validates temporal overlap between health and climate data
#' @keywords internal
#' @noRd
.validate_date_overlap <- function(health_data, climate_data, lang) {
  health_dates  <- sus_meta(health_data, "temporal")
  climate_dates <- sus_meta(climate_data, "temporal")

  if (is.null(health_dates) || is.null(climate_dates) ||
      is.null(health_dates$start) || is.null(climate_dates$start)) {
    cli::cli_warn(.msg_cannot_validate_dates(lang))
    return(invisible(NULL))
  }

  h_start <- as.Date(health_dates$start);  h_end <- as.Date(health_dates$end)
  c_start <- as.Date(climate_dates$start); c_end <- as.Date(climate_dates$end)

  if (h_end < c_start || h_start > c_end) {
    cli::cli_abort(.msg_no_date_overlap(lang, h_start, h_end, c_start, c_end))
  }
  if (h_start < c_start || h_end > c_end) {
    cli::cli_warn(.msg_partial_date_overlap(
      lang, c_start, c_end,
      max(h_start, c_start), min(h_end, c_end)
    ))
  }
  invisible(NULL)
}


#' Validates and resolves target climate variables
#' @keywords internal
#' @noRd
.validate_climate_var <- function(climate_data, climate_var, lang, extra = NULL) {
  known_climate_cols <- c(
    #Variavies INMET
    "patm_mb", "patm_max_mb", "patm_min_mb",
    "tair_dry_bulb_c", "tair_max_c", "tair_min_c",
    "dew_tmean_c", "dew_tmax_c", "dew_tmin_c",
    "rh_max_porc", "rh_min_porc", "rh_mean_porc",
    "rainfall_mm", "ws_gust_m_s", "ws_2_m_s", "wd_degrees", "sr_kj_m2",
    #indices biometeorologicos
    "wbgt_c", "hi_c", "thi_c", "wcet_c", "wct_c",
    "et_c", "utci_c", "pet_c",
    # indices termicos acumulados
    "cdd_c", "hdd_c", "gdd_c",
    # Derivadas
    "diurnal_range_c",
    #Umidade derivada
    "vapor_pressure_kpa" 
  )
  available <- intersect(union(known_climate_cols, extra), colnames(climate_data))
  if (length(available) == 0) cli::cli_abort(.msg_no_climate_vars(lang))
  if (identical(climate_var, "all") || is.null(climate_var)) return(available)

  missing_vars <- setdiff(climate_var, available)
  if (length(missing_vars) > 0) {
    cli::cli_warn(.msg_missing_climate_vars(lang, missing_vars, available))
    climate_var <- intersect(climate_var, available)
  }
  if (length(climate_var) == 0) cli::cli_abort(.msg_no_valid_climate_vars(lang))
  return(climate_var)
}

#' NEW: Detect climate region based on latitude
#' @keywords internal
#' @noRd
.detect_climate_region <- function(climate_data, climate_region, verbose, lang) {
  if (climate_region != "auto") {
    # Validate specified region
    if (!climate_region %in% c("tropical", "subtropical", "temperate")) {
      cli::cli_abort(
        "{.arg climate_region} must be 'auto', 'tropical', 'subtropical', or 'temperate'."
      )
    }
    return(climate_region)
  }
  
  # Auto-detect based on latitude
  mean_lat <- mean(climate_data$latitude, na.rm = TRUE)
  
  if (mean_lat > -5) {
    detected <- "tropical"
  } else if (mean_lat > -20) {
    detected <- "subtropical"
  } else {
    detected <- "temperate"
  }
  
  if (verbose) {
    cli::cli_alert_info(
      "Auto-detecting climate region based on latitude ({round(mean_lat, 1)}deg): {detected}"
    )
  }
  
  detected
}


#' NEW: Get region-specific defaults
#' @keywords internal
#' @noRd
.get_region_defaults <- function(climate_region) {
  defaults <- list(
    tropical = list(
      temp_base_health = 20,
      temp_base_vector = 11,
      heatwave_threshold = 35,
      coldwave_threshold = NA,
      description = "Tropical (North, Northeast)"
    ),
    subtropical = list(
      temp_base_health = 18,
      temp_base_vector = 11,
      heatwave_threshold = 32,
      coldwave_threshold = 10,
      description = "Subtropical (Center-West, Southeast)"
    ),
    temperate = list(
      temp_base_health = 15,
      temp_base_vector = 11,
      heatwave_threshold = 30,
      coldwave_threshold = 5,
      description = "Temperate (South)"
    )
  )
  
  defaults[[climate_region]]
}


#' NEW: Validate regional appropriateness of parameters
#' @keywords internal
#' @noRd
.validate_regional_appropriateness <- function(
    temporal_strategy, climate_region, temp_base, threshold_value,
    region_defaults, verbose, lang
) {
  if (temporal_strategy == "degree_days") {
    recommended_base <- region_defaults$temp_base_health
    
    if (abs(temp_base - recommended_base) > 3) {
      cli::cli_alert_warning(
        "temp_base = {temp_base}degC may be inappropriate for {climate_region} region. ",
        "Recommended: {recommended_base}degC. ",
        "Proceed with caution or override with explicit justification."
      )
    }
  }
  
  if (temporal_strategy == "threshold_exceedance") {
    recommended_threshold <- region_defaults$heatwave_threshold
    
    if (abs(threshold_value - recommended_threshold) > 3) {
      cli::cli_alert_warning(
        "Heatwave threshold = {threshold_value}degC may be inappropriate for {climate_region} region. ",
        "Recommended: {recommended_threshold}degC."
      )
    }
  }
  
  if (temporal_strategy == "cold_wave_exceedance" && is.na(region_defaults$coldwave_threshold)) {
    cli::cli_alert_warning(
      "cold_wave_exceedance strategy not recommended for {climate_region} region. ",
      "Cold extremes are not a major health concern in this region."
    )
  }
}

#' Validates window_days parameter
#' @keywords internal
#' @noRd
.validate_window_days <- function(temporal_strategy, window_days, lang) {
  if (!temporal_strategy %in% c("moving_window", "degree_days", "threshold_exceedance",
                               "weighted_window", "cold_wave_exceedance")) return(NULL)
  if (is.null(window_days)) {
    cli::cli_abort("{.arg window_days} must be provided for strategy '{temporal_strategy}'.")
  }
  if (!is.numeric(window_days) || length(window_days) != 1 || window_days < 1) {
    cli::cli_abort("{.arg window_days} must be a positive integer.")
  }
  as.integer(window_days)
}


#' Validates lag_days parameter
#' @keywords internal
#' @noRd
.validate_lag_days <- function(temporal_strategy, lag_days, lang) {
  if (!temporal_strategy %in% c("discrete_lag", "distributed_lag")) return(NULL)
  if (is.null(lag_days)) {
    cli::cli_abort("{.arg lag_days} must be provided for strategy '{temporal_strategy}'.")
  }
  if (!is.numeric(lag_days) || any(lag_days < 0)) {
    cli::cli_abort("{.arg lag_days} must contain non-negative integers.")
  }
  if (temporal_strategy == "distributed_lag") {
    if (length(lag_days) > 1) {
      cli::cli_alert_info("Distributed lag uses sequence 0:max. Using max value: {max(lag_days)}")
      return(as.integer(max(lag_days)))
    }
    return(as.integer(lag_days))
  }
  as.integer(sort(unique(lag_days)))
}


#' Validates offset_days parameter
#' @keywords internal
#' @noRd
.validate_offset_days <- function(temporal_strategy, offset_days, lang) {
  if (temporal_strategy != "offset_window") return(invisible(NULL))
  if (is.null(offset_days) || length(offset_days) != 2) {
    cli::cli_abort("{.arg offset_days} must be a numeric vector of length 2 (e.g., c(7, 14)).")
  }
  if (!is.numeric(offset_days) || any(offset_days < 0)) {
    cli::cli_abort("{.arg offset_days} must contain non-negative integers.")
  }
  as.integer(sort(offset_days))
}


#' Validates degree_days parameters
#' @keywords internal
#' @noRd
.validate_degree_days_params <- function(temporal_strategy, climate_var, gdd_temp_var, temp_base) {
  if (temporal_strategy != "degree_days") return(invisible(NULL))
  if (!gdd_temp_var %in% climate_var && !identical(climate_var, "all")) {
    cli::cli_alert_info("GDD temperature variable '{gdd_temp_var}' not in climate_var. Attempting to use it anyway.")
  }
  if (!is.numeric(temp_base) || length(temp_base) != 1 || temp_base < 0) {
    cli::cli_abort("{.arg temp_base} must be a positive numeric value (e.g., 11 for Aedes aegypti).")
  }
  invisible(NULL)
}

#' Validates threshold_exceedance parameters
#' @keywords internal
#' @noRd
.validate_threshold_params <- function(temporal_strategy, threshold_value, threshold_direction, lang) {
  if (!temporal_strategy %in% c("threshold_exceedance", "cold_wave_exceedance")) {
    return(invisible(NULL))
  }
  if (is.null(threshold_value) || !is.numeric(threshold_value) || length(threshold_value) != 1) {
    cli::cli_abort("{.arg threshold_value} must be a scalar number for strategy '{temporal_strategy}'.")
  }
  if (!threshold_direction %in% c("above", "below")) {
    cli::cli_abort("{.arg threshold_direction} must be 'above' or 'below'.")
  }
  invisible(NULL)
}


#' Validates and builds weight vector for weighted_window
#' @keywords internal
#' @noRd
.validate_weights <- function(temporal_strategy, window_days, weights, lang) {
  if (temporal_strategy != "weighted_window") return(NULL)
  n_expected <- window_days + 1L
  if (is.null(weights)) {
    # Automatic linear weights: 1.0 (event day) down to ~0.1 (oldest day)
    weights <- seq(1.0, 0.1, length.out = n_expected)
    cli::cli_alert_info(
      paste0("Weights not provided. Using automatic linear decay: ",
             "1.0 (event day) to ", round(min(weights), 2), " (oldest day).")
    )
    return(weights)
  }
  if (!is.numeric(weights) || any(weights < 0)) {
    cli::cli_abort("{.arg weights} must be a non-negative numeric vector.")
  }
  if (length(weights) != n_expected) {
    cli::cli_abort(paste0(
      "{.arg weights} must have length window_days + 1 = ", n_expected,
      " (event day + ", window_days, " previous days). ",
      "Provided length: ", length(weights), "."
    ))
  }
  weights
}

# --- Helper function imputation ---

# =============================================================================
# SPATIAL MATCHING
# =============================================================================

#' The `k` nearest stations of each municipality
#'
#' @return A tibble `code_muni`, `station_code`, `distance_km`, `rank`.
#' @keywords internal
#' @noRd
.match_stations <- function(df, spatial_obj, k = 3L, verbose = FALSE) {
  cols <- c("station_code", "latitude", "longitude")
  if (!"station_code" %in% names(df)) {
    cli::cli_abort("{.arg climate_data} must contain {.field station_code}.")
  }
  # sus_climate_compute_indicators() may drop the coordinates
  if (!all(cols %in% names(df))) {
    meta <- attr(df, "station_metadata")
    if (!is.null(meta) && all(cols %in% names(meta))) {
      df <- dplyr::left_join(df, dplyr::select(meta, dplyr::all_of(cols)), by = "station_code")
    }
  }
  missing_cols <- setdiff(cols, names(df))
  if (length(missing_cols) > 0) {
    cli::cli_abort("{.arg climate_data} is missing {.field {missing_cols}}, needed to match stations.")
  }
  if (!"code_muni" %in% names(spatial_obj)) {
    cli::cli_abort("{.arg health_data} needs {.field code_muni}: run {.fn sus_spatial_join} first.")
  }
  stations <- dplyr::distinct(tibble::as_tibble(df), .data$station_code, .data$latitude,
                              .data$longitude)
  stations <- stations[stats::complete.cases(stations) & !duplicated(stations$station_code), ]
  if (nrow(stations) == 0) cli::cli_abort("No station has coordinates in {.arg climate_data}.")
  stations <- sf::st_as_sf(stations, coords = c("longitude", "latitude"), crs = 4674)

  # one geometry per municipality: health_data has one row per event
  first <- which(!duplicated(spatial_obj$code_muni) & !is.na(spatial_obj$code_muni))
  codes <- as.character(spatial_obj$code_muni)[first]
  shapes <- sf::st_geometry(sf::st_as_sf(spatial_obj))[first]
  empty <- sf::st_is_empty(shapes)
  if (any(empty)) {
    cli::cli_warn("{sum(empty)} municipality(ies) without geometry get no climate data: {.val {codes[empty]}}.")
    codes <- codes[!empty]
    shapes <- shapes[!empty]
  }
  if (length(codes) == 0) cli::cli_abort("No municipality in {.arg health_data} has a geometry.")
  if (!identical(sf::st_crs(shapes), sf::st_crs(stations))) {
    shapes <- sf::st_transform(shapes, sf::st_crs(stations))
  }
  points <- suppressWarnings(sf::st_point_on_surface(shapes))
  distance <- matrix(as.numeric(sf::st_distance(points, stations)) / 1000, nrow = length(codes))

  k <- min(k, nrow(stations))
  map <- do.call(rbind, lapply(seq_along(codes), function(i) {
    o <- order(distance[i, ])[seq_len(k)]
    tibble::tibble(code_muni = codes[i],
                   station_code = stations$station_code[o],
                   distance_km = distance[i, o], rank = seq_len(k))
  }))
  if (verbose) {
    d <- map$distance_km[map$rank == 1]
    cli::cli_inform(c("v" = "Spatial matching completed:",
      "i" = "{length(d)} municipality(ies); distance to the nearest station (km): median {round(stats::median(d), 1)}, max {round(max(d), 1)}."))
  }
  map
}

# One row per municipality and date: each value comes from the nearest of the
# matched stations that has it
#' @noRd
.municipal_series <- function(climate_data, map, vars) {
  climate <- tibble::as_tibble(as.data.frame(climate_data))
  series <- expand.grid(code_muni = unique(map$code_muni), date = sort(unique(climate$date)),
                        stringsAsFactors = FALSE)
  for (v in vars) series[[v]] <- NA_real_
  source_key <- paste(climate$station_code, as.integer(climate$date))
  filled <- 0
  total <- 0
  for (r in sort(unique(map$rank))) {
    station <- map$station_code[map$rank == r][match(series$code_muni, map$code_muni[map$rank == r])]
    i <- match(paste(station, as.integer(series$date)), source_key)
    for (v in vars) {
      use <- is.na(series[[v]]) & !is.na(climate[[v]][i])
      series[[v]][use] <- climate[[v]][i][use]
      total <- total + sum(use)
      if (r > 1) filled <- filled + sum(use)
    }
  }
  attr(series, "filled_share") <- if (total > 0) filled / total else 0
  series
}

# =============================================================================
# TEMPORAL STRATEGIES
# =============================================================================
# Every strategy reads the same matrix: one row per health record, one column per
# day before it. Health rows are never joined, so none is lost, repeated or
# reordered, and only days up to the event are read.

#' @noRd
.lag_matrix <- function(health_key, series_key, x, lags) {
  matrix(x[unlist(lapply(lags, function(l) match(health_key - l, series_key)))],
         nrow = length(health_key), ncol = length(lags))
}

# NA where fewer than `min_obs` of the days have data: missing is never zero
#' @noRd
.window_value <- function(m, rule, min_obs, weights = rep(1, ncol(m))) {
  n <- rowSums(!is.na(m))
  w <- matrix(weights, nrow(m), ncol(m), byrow = TRUE)
  den <- rowSums(w * !is.na(m))
  out <- switch(rule,
    sum = rowSums(m * w, na.rm = TRUE),
    mean_circular = atan2(rowSums(w * sin(m * pi / 180), na.rm = TRUE),
                          rowSums(w * cos(m * pi / 180), na.rm = TRUE)) * 180 / pi,
    rowSums(m * w, na.rm = TRUE) / den
  )
  if (rule == "mean_circular") out <- round(out, 6) %% 360
  out[n == 0 | den == 0 | n / ncol(m) < min_obs] <- NA_real_
  out
}

#' New columns of a temporal strategy
#'
#' @param health `code_muni` and `date` of the health records.
#' @param series One row per `code_muni` and `date` (a `Date`) with the variables.
#' @return A named list of columns, aligned with `health`.
#' @keywords internal
#' @noRd
.climate_strategy <- function(health, series, vars, strategy, window_days, lag_days,
                              offset_days, temp_base, gdd_temp_var, threshold_value,
                              threshold_direction, weights, min_obs) {
  munis <- unique(c(as.character(series$code_muni), as.character(health$code_muni)))
  key <- function(muni, date) match(as.character(muni), munis) * 1e6 + as.integer(date)
  h <- key(health$code_muni, as.Date(health$date))
  h[is.na(health$date)] <- NA
  s <- key(series$code_muni, series$date)
  rules <- .build_agg_rules(vars)
  rule <- stats::setNames(rules$agg_type, rules$climate_var)
  lagged <- function(v, lags) .lag_matrix(h, s, series[[v]], lags)
  out <- list()
  # the value on the event day accompanies every strategy
  same_day <- stats::setNames(lapply(vars, function(v) series[[v]][match(h, s)]), vars)

  if (strategy == "exact") return(same_day)

  if (strategy == "discrete_lag") {
    for (l in sort(unique(lag_days))) {
      for (v in vars) out[[paste0("lag", l, "_", v)]] <- series[[v]][match(h - l, s)]
    }
  } else if (strategy == "distributed_lag") {
    for (l in seq(0L, max(lag_days))) {
      for (v in vars) out[[paste0(v, "_lag", l)]] <- series[[v]][match(h - l, s)]
    }
  } else if (strategy == "moving_window") {
    for (v in vars) {
      suffix <- if (rule[[v]] == "sum") "_sum_w" else "_mean_w"
      out[[paste0(v, suffix, window_days)]] <-
        .window_value(lagged(v, 0:window_days), rule[[v]], min_obs)
    }
  } else if (strategy == "offset_window") {
    for (v in vars) {
      out[[paste0("off", offset_days[1], "to", offset_days[2], "_", v)]] <-
        .window_value(lagged(v, offset_days[1]:offset_days[2]), rule[[v]], min_obs)
    }
  } else if (strategy == "weighted_window") {
    for (v in vars) {
      out[[paste0("wwin", window_days, "_", v)]] <-
        .window_value(lagged(v, 0:window_days), rule[[v]], min_obs, weights)
    }
  } else if (strategy == "degree_days") {
    excess <- pmax(lagged(gdd_temp_var, 0:window_days) - temp_base, 0)
    out[[paste0("gdd_w", window_days, "tbase", temp_base)]] <- .window_value(excess, "sum", min_obs)
  } else if (strategy %in% c("threshold_exceedance", "cold_wave_exceedance")) {
    cold <- strategy == "cold_wave_exceedance"
    above <- !cold && threshold_direction == "above"
    stem <- if (cold) {
      paste0("cold", window_days, "_lt", threshold_value, "_")
    } else {
      paste0("exc", window_days, "_", if (above) "gt" else "lt",
             gsub("\\.", "p", as.character(threshold_value)), "_")
    }
    for (v in vars) {
      m <- lagged(v, 0:window_days)
      n <- rowSums(!is.na(m))
      count <- rowSums(if (above) m > threshold_value else m < threshold_value, na.rm = TRUE)
      count[n == 0 | n / ncol(m) < min_obs] <- NA_real_
      out[[paste0("n", stem, v)]] <- count
      out[[paste0("p", stem, v)]] <- round(count / n, 4L)
    }
  } else if (strategy == "seasonal") {
    # the last season (DJF, MAM, JJA, SON) that had ended before the event
    date <- as.Date(health$date)
    known <- !is.na(date)
    previous <- rep(as.Date(NA), length(date))
    previous[known] <- get_brazilian_season_start(get_brazilian_season_start(date[known]) - 1)
    dates <- unique(series$date)
    begin <- get_brazilian_season_start(dates)[match(series$date, dates)]
    group <- key(series$code_muni, begin)
    wanted <- match(key(health$code_muni, previous), unique(group))
    # every season has at most 92 days: one row per season, one column per day
    cell <- cbind(match(group, unique(group)), as.integer(series$date - begin) + 1L)
    first <- unique(group)
    begins <- begin[!duplicated(group)]
    size <- as.integer(get_brazilian_season_start(begins + 95) - begins)
    for (v in vars) {
      m <- matrix(NA_real_, length(first), 92)
      m[cell] <- series[[v]]
      value <- .window_value(m, rule[[v]], 0)
      value[rowSums(!is.na(m)) / size < min_obs] <- NA_real_
      out[[paste0("season_", v)]] <- value[wanted]
    }
  }
  c(out, same_day)
}

#' Daily rule of each variable
#' @keywords internal
#' @noRd
.build_agg_rules <- function(vars) {
  dplyr::tibble(
    climate_var = vars,
    agg_type    = dplyr::case_when(
      vars %in% c("sr_kj_m2", .time_unit_sums) ~ "sum",
      vars == "wd_degrees"                    ~ "mean_circular",
      TRUE                                    ~ "mean"
    )
  )
}


#' Circular mean (wind direction)
#'
#' @description
#' Calculates vector mean of angles in degrees using sine/cosine decomposition.
#' Avoids the arithmetic mean artifact of angles (e.g., mean of 1 deg and 359 deg should be 0 degC, not 180 deg).
#'
#' @keywords internal
#' @noRd
.circular_mean <- function(x, na_rm = TRUE) {
  x <- x[!is.na(x)]
  if (length(x) == 0L) return(NA_real_)
  rad <- x * pi / 180
  round(atan2(mean(sin(rad)), mean(cos(rad))) * 180 / pi, 6) %% 360
}


# #' Updates climasus_df metadata after aggregation
# #' @keywords internal
# #' @noRd
# .set_climate_agg_meta <- function(df, system) {
#   if (!inherits(df, "climasus_df")) {
#     meta <- list(
#       system   = system,
#       stage    = "climate",
#       type     = "agg",
#       spatial  = inherits(df, "sf"),
#       temporal = NULL,
#       created  = Sys.time(),
#       modified = Sys.time(),
#       history  = sprintf("[%s] Climate aggregation", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
#       user     = list()
#     )
#     base_classes <- setdiff(class(df), "climasus_df")
#     structure(df, sus_meta = meta, class = c("climasus_df", base_classes))
#   } else {
#     sus_meta(df, stage = "climate", type = "agg")
#   }
# }

.set_climate_agg_meta <- function(df, system, type, history_msg = NULL) {
  if (!inherits(df, "climasus_df")) {
    meta <- list(
      system   = system,
      stage    = "climate",
      type     = type,
      spatial  = inherits(df, "sf"),
      temporal = NULL,
      created  = Sys.time(),
      modified = Sys.time(),
      history  = sprintf("[%s] Climate aggregation", format(Sys.time(), "%Y-%m-%d %H:%M:%S")),
      user     = list()
    )
    
    # Add detailed history if provided
    if (!is.null(history_msg)) {
      meta$history <- c(meta$history, history_msg)
    }
    
    base_classes <- setdiff(class(df), "climasus_df")
    df <- structure(df, sus_meta = meta, class = c("climasus_df", base_classes))
  } else {
    # Update existing climasus_df
    if (!is.null(history_msg)) {
      df <- sus_meta(df, add_history = history_msg)
    }
    df <- sus_meta(df, stage = "climate", type = type)
  }
  
  return(df)
}

# =============================================================================
# ERROR MESSAGE HELPERS
# =============================================================================

.msg_not_climasus_df <- function(lang, data_type) {
  pipeline_steps <- list(
    health = list(
      pt = c(
        "  1. sus_data_import() or sus_data_read()",
        "  2. sus_data_clean_encoding()",
        "  3. sus_data_standardize()",
        "  4. sus_data_filter_cid()",
        "  5. sus_data_filter_demographics()",
        "  6. sus_data_aggregate()",
        "  7. sus_spatial_join()"
      ),
      en = c(
        "  1. sus_data_import() or sus_data_read()",
        "  2. sus_data_clean_encoding()",
        "  3. sus_data_standardize()",
        "  4. sus_data_filter_cid()",
        "  5. sus_data_filter_demographics()",
        "  6. sus_data_aggregate()",
        "  7. sus_spatial_join()"
      )
    ),
    climate = list(
      pt = c(
        "  1. sus_climate_inmet()",
        "  2. sus_climate_fill_inmet(evaluation = FALSE)"
      ),
      en = c(
        "  1. sus_climate_inmet()",
        "  2. sus_climate_fill_inmet(evaluation = FALSE)"
      )
    )
  )
  steps <- pipeline_steps[[data_type]][[lang]] %||% pipeline_steps[[data_type]][["en"]]
  base  <- list(
    pt = "Input is not a climasus_df object.",
    en = "Input is not a climasus_df object.",
    es = "La entrada no es un objeto climasus_df."
  )
  paste0(
    base[[lang]] %||% base[["en"]],
    "\nThis function requires data from the CLIMASUS4r pipeline.\n\nPrepare your data:\n",
    paste(steps, collapse = "\n")
  )
}

.msg_wrong_stage <- function(lang, data_type, current, required, hint) {
  labels <- list(
    health  = list(pt = "health",  en = "health",  es = "salud"),
    climate = list(pt = "climate",  en = "climate", es = "clima")
  )
  dl <- labels[[data_type]][[lang]] %||% labels[[data_type]][["en"]]
  base <- list(
    pt = paste0("{dl} data has invalid stage.\n",
                "Current: {current} | Required: {required}\n",
                "Run: {dl}_data <- {hint}"),
    en = paste0("{dl} data has invalid stage.\n",
                "Current: {current} | Required: {required}\n",
                "Please run: {dl}_data <- {hint}")
  )
  glue::glue(base[[lang]] %||% base[["en"]],
             dl = dl, current = current %||% "unknown",
             required = required, hint = hint)
}

.msg_wrong_source <- function(lang) {
  msgs <- list(
    pt = "Climate data must be from INMET source.",
    en = "Climate data must be from INMET source.",
    es = "Los datos climaticos deben ser de fuente INMET."
  )
  msgs[[lang]] %||% msgs[["en"]]
}

.msg_stage_validated <- function(lang) {
  msgs <- list(
    pt = "Data stage validated: aggregation allowed",
    en = "Data stage validated: aggregation allowed",
    es = "Etapa de datos validada: agregacion permitida"
  )
  msgs[[lang]] %||% msgs[["en"]]
}

.msg_cannot_validate_dates <- function(lang) {
  msgs <- list(
    pt = "Cannot validate date overlap: temporal metadata missing.",
    en = "Cannot validate date overlap: temporal metadata missing.",
    es = "No se puede validar superposicion de fechas: metadatos temporales faltantes."
  )
  msgs[[lang]] %||% msgs[["en"]]
}

.msg_no_date_overlap <- function(lang, h_start, h_end, c_start, c_end) {
  msgs <- list(
    pt = paste0("No date overlap between health and climate data.\n",
                "Health: ", h_start, " to ", h_end, "\n",
                "Climate: ", c_start, " to ", c_end),
    en = paste0("No date overlap between health and climate data.\n",
                "Health: ", h_start, " to ", h_end, "\n",
                "Climate: ", c_start, " to ", c_end)
  )
  msgs[[lang]] %||% msgs[["en"]]
}

.msg_partial_date_overlap <- function(lang, c_start, c_end, eff_start, eff_end) {
  msgs <- list(
    pt = paste0("Health data extends beyond climate range.\n",
                "Climate available: ", c_start, " to ", c_end, "\n",
                "Effective period: ", eff_start, " to ", eff_end),
    en = paste0("Health data extends beyond climate range.\n",
                "Climate available: ", c_start, " to ", c_end, "\n",
                "Effective period: ", eff_start, " to ", eff_end)
  )
  msgs[[lang]] %||% msgs[["en"]]
}

.msg_no_climate_vars <- function(lang) {
  msgs <- list(
    pt = "No recognized climate variables found in data.",
    en = "No recognized climate variables found in data.",
    es = "No se encontraron variables climaticas reconocidas."
  )
  msgs[[lang]] %||% msgs[["en"]]
}

.msg_missing_climate_vars <- function(lang, missing, available) {
  msgs <- list(
    pt = paste0("Variables not found: ", paste(missing, collapse = ", "),
                ". Using: ", paste(available, collapse = ", ")),
    en = paste0("Variables not found: ", paste(missing, collapse = ", "),
                ". Using: ", paste(available, collapse = ", "))
  )
  msgs[[lang]] %||% msgs[["en"]]
}

.msg_no_valid_climate_vars <- function(lang) {
  msgs <- list(
    pt = "No valid climate variables remaining after validation.",
    en = "No valid climate variables remaining after validation.",
    es = "No quedan variables climaticas validas."
  )
  msgs[[lang]] %||% msgs[["en"]]
}