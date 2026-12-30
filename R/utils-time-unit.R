# Temporal aggregation shared by the sus_grid_*() and sus_climate_*() functions.
# Period names and period dates follow sus_data_aggregate(), so results join to
# health data.

# Columns that describe a period instead of measuring the environment
.time_unit_cols <- c("n_hours", "n_days", "n_months", "n_years", "epi_year", "epi_week")

# Coarseness of each unit: a source can only be summarised to its own level or above
.time_unit_levels <- c(hour = 0, day = 1, week = 2, epiweek = 2, month = 3,
                       bimonth = 3, quarter = 3, season = 3, halfyear = 3, year = 4)

# Totals are summed over the period; every other variable is averaged
.time_unit_sums <- c("rainfall_mm", "rainfall_chirps_mm", "eto_mm", "n_fires")

#' Abort unless `time_unit` is valid and not finer than the `native` resolution
#' @noRd
.check_time_unit <- function(time_unit, native, lang = "pt") {
  msg <- .time_unit_msgs[[if (identical(lang, "en") || identical(lang, "es")) lang else "pt"]]
  if (!is.character(time_unit) || length(time_unit) != 1 || is.na(time_unit)) {
    cli::cli_abort(msg$invalid)
  }
  if (time_unit == native) return(invisible(time_unit))
  base <- sub("s$", "", sub("^\\s*[0-9]+\\s*", "", time_unit))
  level <- unname(.time_unit_levels[base])
  if (is.na(level) || level == 0 ||
      (!time_unit %in% c("season", "epiweek") && inherits(try(
        lubridate::floor_date(as.Date("2000-05-17"), time_unit), silent = TRUE
      ), "try-error"))) {
    cli::cli_abort(msg$invalid)
  }
  # weeks do not fit into months, so a monthly source cannot become weekly
  if (level < .time_unit_levels[[native]]) cli::cli_abort(msg$finer)
  invisible(time_unit)
}

#' First day of the period of each date
#' @noRd
.period_start <- function(dates, time_unit) {
  switch(time_unit,
    season  = get_brazilian_season_start(dates),
    epiweek = lubridate::floor_date(dates, "week", week_start = 7),
    lubridate::floor_date(dates, time_unit)
  )
}

#' Run an exported function at its native resolution and aggregate the result
#'
#' Used as `return(.with_time_unit(sys.function(), match.call(), parent.frame(), ...))`
#' at the top of the function, so every return path of it is covered.
#' @noRd
.with_time_unit <- function(fun, call, env, time_unit, native, lang = "pt",
                            aggregator = .aggregate_time_unit) {
  .check_time_unit(time_unit, native, lang)
  call$time_unit <- NULL
  call[[1L]] <- fun
  if (time_unit == native) return(eval(call, env))
  msg <- .time_unit_msgs[[if (identical(lang, "en") || identical(lang, "es")) lang else "pt"]]
  # without municipalities these functions return files or rasters
  if ("raster_area" %in% names(formals(fun)) && is.null(call[["municipalities"]])) {
    cli::cli_abort(msg$no_table)
  }
  data <- eval(call, env)
  if (!is.data.frame(data)) cli::cli_abort(msg$no_table)

  meta <- attr(data, "sus_meta")
  # a source may fall back to a coarser product (GHAP annual)
  if (!is.null(meta$temporal$unit)) .check_time_unit(time_unit, meta$temporal$unit, lang)
  result <- aggregator(data, time_unit)

  if (nrow(result) > 0) {
    meta$temporal$start <- min(result$date)
    meta$temporal$end <- max(result$date)
  }
  meta$temporal$unit <- time_unit
  meta$history <- c(meta$history, sprintf("[%s] aggregated to '%s'",
                                          format(Sys.time(), "%Y-%m-%d %H:%M:%S"), time_unit))
  structure(result, sus_meta = meta, class = c("climasus_df", class(result)))
}

#' Aggregate a `code_* x date` table: sums for totals, means for the rest
#' @noRd
.aggregate_time_unit <- function(data, time_unit) {
  native <- attr(data, "sus_meta")$temporal$unit
  data <- tibble::as_tibble(as.data.frame(data))
  is_value <- vapply(data, is.numeric, logical(1)) & !grepl("^code_", names(data))
  values <- names(data)[is_value]
  keys <- setdiff(names(data), c(values, "date"))
  data$date <- .period_start(as.Date(data$date), time_unit)

  # how many rows each period summarises; fire tables only have days with fires
  count <- if (!"n_fires" %in% values) {
    paste0("n_", if (is.null(native)) "day" else native, "s")
  }
  if (!is.null(count)) data[[count]] <- 1L

  result <- data |>
    dplyr::summarise(
      # first, while n_fires still holds the daily counts: mean FRP per fire
      dplyr::across(dplyr::any_of("frp_mean"),
                    ~ if (all(is.na(.x))) NA_real_ else
                      stats::weighted.mean(.x, .data$n_fires, na.rm = TRUE)),
      # NA days are not removed: an incomplete period stays NA instead of a low total
      dplyr::across(dplyr::any_of(c(.time_unit_sums, count)), sum),
      dplyr::across(dplyr::any_of(setdiff(values, c(.time_unit_sums, "frp_mean"))), mean),
      .by = dplyr::all_of(c(keys, "date"))
    ) |>
    dplyr::select(dplyr::all_of(c(keys, "date", values, count)))

  if (time_unit == "epiweek") {
    result <- dplyr::mutate(result,
                            epi_year = as.integer(lubridate::epiyear(.data$date)),
                            epi_week = as.integer(lubridate::epiweek(.data$date)),
                            .after = "date")
  }
  result
}

.time_unit_msgs <- list(
  pt = list(
    invalid = "{.arg time_unit} inv\u00e1lido. Use: day, week, epiweek, month, bimonth, quarter, season, halfyear, year ou m\u00faltiplos como \"5 days\".",
    finer = "{.arg time_unit} \u00e9 mais fino que a resolu\u00e7\u00e3o dos dados ({native}).",
    no_table = "{.arg time_unit} exige o resultado em tabela: informe {.arg municipalities}."
  ),
  en = list(
    invalid = "Invalid {.arg time_unit}. Use: day, week, epiweek, month, bimonth, quarter, season, halfyear, year or multiples such as \"5 days\".",
    finer = "{.arg time_unit} is finer than the resolution of the data ({native}).",
    no_table = "{.arg time_unit} needs a table result: give {.arg municipalities}."
  ),
  es = list(
    invalid = "{.arg time_unit} inv\u00e1lido. Use: day, week, epiweek, month, bimonth, quarter, season, halfyear, year o m\u00faltiplos como \"5 days\".",
    finer = "{.arg time_unit} es m\u00e1s fino que la resoluci\u00f3n de los datos ({native}).",
    no_table = "{.arg time_unit} necesita un resultado en tabla: indique {.arg municipalities}."
  )
)
