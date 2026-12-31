# sus_climate_aggregate(): the 10 temporal strategies, with station and grid input.
# Expected values come from a plain base-R oracle written from the documented
# rules, never from the package's own helpers.
# Real INMET + BR-DWGD checks: Sys.setenv(CLIMASUS_REAL_TESTS = "true")

skip_if_not_installed("sf")

days <- function(a, b) seq(as.Date(a), as.Date(b), by = "day")
munis <- c("110001", "110002")

as_climasus <- function(d, stage, type, unit, source = NULL) {
  structure(tibble::as_tibble(d),
            sus_meta = list(system = "SINAN", stage = stage, type = type, history = character(),
                            temporal = list(start = min(as.Date(d$date)), end = max(as.Date(d$date)),
                                            unit = unit, source = source)),
            class = c("climasus_df", "tbl_df", "tbl", "data.frame"))
}

square <- function(x, y) sf::st_polygon(list(rbind(c(x, y), c(x + 1, y), c(x + 1, y + 1),
                                                   c(x, y + 1), c(x, y))))

# one row per municipality and date, crossing two new years; municipalities far apart
make_health <- function(dates = as.Date(c("2023-01-10", "2023-03-01", "2023-07-15", "2023-12-20",
                                          "2024-01-15", "2024-02-29"))) {
  h <- expand.grid(code_muni = munis, date = dates, stringsAsFactors = FALSE)
  h$n_casos <- seq_len(nrow(h))
  h$geom <- sf::st_sfc(square(-64, -10), square(-61, -13), crs = 4674)[match(h$code_muni, munis)]
  as_climasus(h, "spatial", "munic", "day")
}

# daily truth with gaps: isolated NAs, one 10-day hole and one fully missing event day
make_daily <- function() {
  set.seed(42)
  d <- expand.grid(date = days("2022-06-01", "2024-03-31"), code_muni = munis,
                   stringsAsFactors = FALSE)
  n <- nrow(d)
  d$tair_dry_bulb_c <- round(stats::runif(n, 18, 36), 1)
  d$tair_min_c <- round(stats::runif(n, 5, 22), 1)
  d$rainfall_mm <- round(pmax(stats::rnorm(n, 4, 8), 0), 1)
  for (v in c("tair_dry_bulb_c", "tair_min_c", "rainfall_mm")) d[[v]][sample(n, 40)] <- NA
  hole <- d$code_muni == "110001" & d$date %in% days("2023-06-30", "2023-07-09")
  d$rainfall_mm[hole] <- NA
  event <- d$code_muni == "110002" & d$date == as.Date("2023-07-15")
  d[event, c("rainfall_mm", "tair_dry_bulb_c")] <- NA
  d
}
vars <- c("tair_dry_bulb_c", "tair_min_c", "rainfall_mm")

as_grid <- function(d) {
  d$code_muni <- paste0(d$code_muni, "5") # 7 digits on purpose: health uses 6
  as_climasus(d, "climate", "brdwgd", "day", "BR-DWGD")
}

as_stations <- function(d) {
  i <- match(d$code_muni, munis)
  d$station_code <- c("A001", "A002")[i]
  d$station_name <- c("alfa", "beta")[i]
  d$latitude <- c(-9.5, -12.5)[i]
  d$longitude <- c(-63.5, -60.5)[i]
  d$code_muni <- NULL
  as_climasus(d, "climate", "inmet", "day", "INMET")
}

# ---- oracle ------------------------------------------------------------------

is_total <- function(v) v == "rainfall_mm"

values_on <- function(d, muni, dates, v) {
  s <- d[d$code_muni == muni, ]
  s[[v]][match(dates, s$date)]
}

agg <- function(x, v, denom, min_obs = 0.7) {
  if (sum(!is.na(x)) / denom < min_obs || all(is.na(x))) return(NA_real_)
  if (is_total(v)) sum(x, na.rm = TRUE) else mean(x, na.rm = TRUE)
}

per_row <- function(h, f) vapply(seq_len(nrow(h)), function(i) f(h$code_muni[i], h$date[i]), numeric(1))

expected <- function(strategy, h, d) {
  out <- list()
  temperature_only <- strategy %in% c("threshold_exceedance", "cold_wave_exceedance")
  for (v in if (temperature_only) setdiff(vars, "rainfall_mm") else vars) {
    at <- function(m, dates) values_on(d, m, dates, v)
    if (strategy == "exact") {
      out[[v]] <- per_row(h, function(m, t) at(m, t))
    } else if (strategy == "discrete_lag") {
      for (l in c(0, 7)) out[[paste0("lag", l, "_", v)]] <- per_row(h, function(m, t) at(m, t - l))
    } else if (strategy == "distributed_lag") {
      for (l in 0:5) out[[paste0(v, "_lag", l)]] <- per_row(h, function(m, t) at(m, t - l))
    } else if (strategy == "moving_window") {
      name <- paste0(v, if (is_total(v)) "_sum_w14" else "_mean_w14")
      out[[name]] <- per_row(h, function(m, t) agg(at(m, t - 0:14), v, 15))
    } else if (strategy == "offset_window") {
      out[[paste0("off7to14_", v)]] <- per_row(h, function(m, t) agg(at(m, t - 7:14), v, 8))
    } else if (strategy == "weighted_window") {
      w <- 5:1
      out[[paste0("wwin4_", v)]] <- per_row(h, function(m, t) {
        x <- at(m, t - 0:4)
        ok <- !is.na(x)
        if (mean(ok) < 0.7) return(NA_real_)
        if (is_total(v)) sum(x[ok] * w[ok]) else sum(x[ok] * w[ok]) / sum(w[ok])
      })
    } else if (strategy == "seasonal") {
      out[[paste0("season_", v)]] <- per_row(h, function(m, t) {
        month_start <- as.Date(format(t, "%Y-%m-01"))
        back <- as.integer(format(t, "%m")) %% 3 # months since the season began
        current <- seq(month_start, by = "-1 month", length.out = back + 1)[back + 1]
        previous <- seq(current, by = "-3 months", length.out = 2)[2]
        span <- seq(previous, current - 1, by = "day")
        agg(at(m, span), v, length(span))
      })
    } else if (strategy %in% c("threshold_exceedance", "cold_wave_exceedance")) {
      hot <- strategy == "threshold_exceedance"
      thr <- if (hot) 28 else 15
      stem <- paste0(if (hot) "nexc14_gt" else "ncold14_lt", thr, "_", v)
      count <- function(m, t) {
        x <- at(m, t - 0:14)
        if (mean(!is.na(x)) < 0.7) return(c(NA_real_, NA_real_))
        n <- sum(if (hot) x > thr else x < thr, na.rm = TRUE)
        c(n, n / sum(!is.na(x)))
      }
      out[[stem]] <- per_row(h, function(m, t) count(m, t)[1])
      out[[sub("^n", "p", stem)]] <- per_row(h, function(m, t) count(m, t)[2])
    }
  }
  if (strategy == "degree_days") {
    out$gdd_w14tbase18 <- per_row(h, function(m, t) {
      x <- values_on(d, m, t - 0:14, "tair_dry_bulb_c")
      if (mean(!is.na(x)) < 0.7) NA_real_ else sum(pmax(x - 18, 0), na.rm = TRUE)
    })
  }
  out
}

strategies <- list(
  exact = list(),
  discrete_lag = list(lag_days = c(0, 7)),
  moving_window = list(window_days = 14),
  offset_window = list(offset_days = c(7, 14)),
  distributed_lag = list(lag_days = 5),
  degree_days = list(window_days = 14, temp_base = 18),
  seasonal = list(),
  threshold_exceedance = list(window_days = 14, threshold_value = 28),
  cold_wave_exceedance = list(window_days = 14, threshold_value = 15),
  weighted_window = list(window_days = 4, weights = 5:1)
)

run <- function(h, clim, strategy, ...) {
  args <- c(list(h, clim, temporal_strategy = strategy, verbose = FALSE, ...), strategies[[strategy]])
  suppressWarnings(suppressMessages(do.call(sus_climate_aggregate, args)))
}

expect_matches <- function(result, want, keys, h, label) {
  expect_equal(nrow(result), nrow(h), info = label)
  i <- match(paste(keys$code_muni, keys$date), paste(result$code_muni, as.Date(result$date)))
  expect_false(anyNA(i), info = paste(label, "rows lost"))
  for (col in names(want)) {
    expect_true(col %in% names(result), info = paste(label, "missing column", col))
    if (col %in% names(result)) {
      expect_equal(as.numeric(result[[col]][i]), want[[col]], tolerance = 1e-3,
                   label = paste(label, col))
    }
  }
}

# ---- 10 strategies x 2 sources -----------------------------------------------

health <- make_health()
daily <- make_daily()

for (source in c("station", "grid")) {
  clim <- if (source == "grid") as_grid(daily) else as_stations(daily)
  for (strategy in names(strategies)) {
    test_that(paste(source, strategy), {
      result <- run(health, clim, strategy)
      expect_matches(result, expected(strategy, health, daily), health, health,
                     paste(source, strategy))
      expect_identical(sus_meta(result, "stage"), "climate")
    })
  }
}

# ---- hourly INMET input ------------------------------------------------------

test_that("hourly INMET input is reduced to days: rain summed, temperature averaged", {
  h <- make_health(as.Date(c("2023-03-02", "2023-03-05")))
  set.seed(7)
  hr <- expand.grid(hour = 0:23, date = days("2023-03-01", "2023-03-05"),
                    code_muni = munis, stringsAsFactors = FALSE)
  hr$tair_dry_bulb_c <- stats::runif(nrow(hr), 20, 30)
  hr$rainfall_mm <- stats::runif(nrow(hr), 0, 2)
  hr$tair_max_c <- hr$tair_dry_bulb_c + 1
  truth <- stats::aggregate(cbind(rainfall_mm, tair_dry_bulb_c, tair_max_c) ~ date + code_muni,
                            data = hr, FUN = identity, simplify = FALSE)
  truth$rainfall_mm <- vapply(truth$rainfall_mm, sum, 1)
  truth$tair_dry_bulb_c <- vapply(truth$tair_dry_bulb_c, mean, 1)
  truth$tair_max_c <- vapply(truth$tair_max_c, max, 1)

  st <- as_stations(hr)
  st$date <- as.POSIXct(format(st$date), tz = "UTC") + st$hour * 3600
  st$hour <- NULL
  attr(st, "sus_meta")$temporal$unit <- "hour"
  result <- run(h, st, "exact")
  for (v in c("rainfall_mm", "tair_dry_bulb_c", "tair_max_c")) {
    want <- per_row(h, function(m, t) values_on(truth, m, t, v))
    expect_equal(result[[v]], want, tolerance = 1e-8, label = v)
  }
})

# ---- time_unit ---------------------------------------------------------------

period_of <- list(
  week = function(d) d - as.integer(format(d, "%w")),
  epiweek = function(d) d - as.integer(format(d, "%w")),
  month = function(d) as.Date(format(d, "%Y-%m-01"))
)

for (unit in names(period_of)) {
  for (source in c("station", "grid")) {
    test_that(paste("time_unit", unit, source), {
      full <- daily
      full[vars] <- lapply(full[vars], function(x) ifelse(is.na(x), 1, x))
      clim <- if (source == "grid") as_grid(full) else as_stations(full)
      starts <- unique(period_of[[unit]](as.Date(c("2023-03-15", "2023-09-10"))))
      h <- make_health(starts)
      result <- run(h, clim, "exact", time_unit = unit)
      for (v in vars) {
        want <- per_row(h, function(m, t) {
          s <- full[full$code_muni == m & period_of[[unit]](full$date) == t, ]
          if (is_total(v)) sum(s[[v]]) else if (v == "tair_min_c") min(s[[v]]) else mean(s[[v]])
        })
        expect_equal(result[[v]], want, tolerance = 1e-8, label = paste(unit, source, v))
      }
    })
  }
}

# ---- reliability: missing data must never look like a measurement ------------

test_that("a day without rainfall data is NA, not 0 mm", {
  h <- make_health(as.Date("2023-07-15"))
  # the two stations are 450 km apart, too far to stand in for each other
  for (clim in list(as_stations(daily), as_grid(daily))) {
    for (strategy in c("exact", "discrete_lag", "distributed_lag")) {
      result <- run(h, clim, strategy)
      col <- c(exact = "rainfall_mm", discrete_lag = "lag0_rainfall_mm",
               distributed_lag = "rainfall_mm_lag0")[[strategy]]
      expect_true(is.na(result[[col]][result$code_muni == "110002"]), info = strategy)
    }
  }
})

test_that("a week with no rainfall data at all is NA", {
  h <- make_health(as.Date("2023-07-02")) # whole week inside the 10-day hole
  result <- run(h, as_grid(daily), "exact", time_unit = "week")
  expect_true(is.na(result$rainfall_mm[result$code_muni == "110001"]))
})

test_that("no future value leaks into the lagged strategies", {
  h <- make_health(as.Date("2023-03-01"))
  future <- daily
  future[future$date > as.Date("2023-03-01"), vars] <- 999
  for (strategy in names(strategies)) {
    expect_identical(run(h, as_grid(daily), strategy), run(h, as_grid(future), strategy),
                     ignore_attr = TRUE, info = strategy)
  }
})

test_that("a window, period or season with too few days is NA, not a low total", {
  d <- daily
  d[vars] <- lapply(d[vars], function(x) ifelse(is.na(x), 1, x))
  d$rainfall_mm[d$date %in% days("2023-06-28", "2023-07-01")] <- NA # 3 of 7 days left
  week <- run(make_health(as.Date("2023-06-25")), as_grid(d), "exact", time_unit = "week")
  expect_true(all(is.na(week$rainfall_mm)))
  d$rainfall_mm[d$date %in% days("2023-03-01", "2023-05-31")] <- NA
  season <- run(make_health(as.Date("2023-07-15")), as_grid(d), "seasonal")
  expect_true(all(is.na(season$season_rainfall_mm)))
})

test_that("sub-daily data with few hours does not become a daily total", {
  hr <- expand.grid(hour = 0:23, date = days("2023-03-01", "2023-03-02"),
                    code_muni = munis, stringsAsFactors = FALSE)
  hr$tair_dry_bulb_c <- 25
  hr$rainfall_mm <- ifelse(hr$date == as.Date("2023-03-02") & hr$hour > 2, NA, 1)
  hr$wd_degrees <- ifelse(hr$hour %% 2 == 0, 350, 10)
  st <- as_stations(hr)
  st$date <- as.POSIXct(format(st$date), tz = "UTC") + st$hour * 3600
  st$hour <- NULL
  attr(st, "sus_meta")$temporal$unit <- "hour"
  result <- run(make_health(days("2023-03-01", "2023-03-02")), st, "exact")
  expect_equal(result$rainfall_mm, c(24, 24, NA, NA))
  expect_equal(result$wd_degrees, rep(0, 4), tolerance = 1e-6) # north, not south
})

test_that("repeated climate records are refused", {
  expect_error(run(health, as_grid(rbind(daily, daily[1:5, ])), "exact"), "repeated")
  expect_error(run(health, as_stations(rbind(daily, daily[1:5, ])), "moving_window"), "repeated")
})

test_that("a gap in the nearest station is filled only by a close one", {
  st <- as_stations(daily)
  near <- st$station_code == "A002"
  st$latitude[near] <- -9.6 # 90-odd km from municipality 110001
  st$longitude[near] <- -63.0
  st$latitude[!near] <- -9.5
  h <- make_health(as.Date("2023-07-02")) # A001 has no rain that week
  other <- daily$rainfall_mm[daily$code_muni == "110002" & daily$date == as.Date("2023-07-02")]
  filled <- run(h, st, "exact", max_fallback_km = 200)
  expect_equal(filled$rainfall_mm[filled$code_muni == "110001"], other)
  expect_identical(filled$station_code[filled$code_muni == "110001"], "A001")
  expect_true(any(grepl("2nd or 3rd", sus_meta(filled, "history"))))
  alone <- run(h, st, "exact", max_fallback_km = 0)
  expect_true(is.na(alone$rainfall_mm[alone$code_muni == "110001"]))
})

test_that("results keep health columns, order, geometry and metadata", {
  attr(health, "sus_meta")$history <- "imported"
  for (strategy in names(strategies)) {
    result <- run(health, as_grid(daily), strategy)
    for (col in names(health)) expect_identical(result[[col]], health[[col]], info = strategy)
    expect_identical(sus_meta(result, "system"), "SINAN", info = strategy)
    expect_true("imported" %in% sus_meta(result, "history"), info = strategy)
  }
})

test_that("missing health dates give NA instead of an error", {
  h <- health
  h$date[1] <- NA
  for (strategy in names(strategies)) {
    result <- run(h, as_grid(daily), strategy)
    added <- setdiff(names(result), names(h))
    expect_true(all(is.na(result[1, added])), info = strategy)
  }
})

test_that("a station without any data gives way, one with gaps does not", {
  st <- as_stations(daily)
  h <- make_health(as.Date("2023-03-01"))
  gaps <- st # 110001's station: no data in the year before, complete at the event
  gaps[gaps$station_code == "A001" & gaps$date < as.Date("2023-02-20"), vars] <- NA
  result <- run(h, gaps, "exact")
  expect_identical(result$station_code[result$code_muni == "110001"], "A001")
  dead <- st
  dead[dead$station_code == "A001", vars] <- NA
  result <- run(h, dead, "exact")
  expect_identical(result$station_code, c("A002", "A002"))
  expect_true(all(result$station_distance_km[1] > 100))
})

test_that("a municipality without geometry gets NA and does not stop the others", {
  h <- health
  h$geom[h$code_muni == "110002"] <- sf::st_polygon()
  result <- run(h, as_stations(daily), "exact")
  expect_true(all(is.na(result$tair_dry_bulb_c[h$code_muni == "110002"])))
  expect_false(all(is.na(result$tair_dry_bulb_c[h$code_muni == "110001"])))
})

test_that("wind direction stays between 0 and 360", {
  d <- daily
  d$wd_degrees <- 270
  result <- run(health, as_grid(d), "moving_window")
  expect_equal(result$wd_degrees_mean_w14, rep(270, nrow(health)))
})

test_that("chained runs never overwrite a column", {
  once <- run(health, as_grid(daily), "exact")
  attr(once, "sus_meta")$stage <- "spatial"
  other <- daily
  other$rainfall_mm <- other$rainfall_mm + 100
  twice <- run(once, as_grid(other), "exact")
  attr(twice, "sus_meta")$stage <- "spatial"
  other$rainfall_mm <- other$rainfall_mm + 100
  thrice <- run(twice, as_grid(other), "exact")
  expect_identical(thrice$rainfall_mm, once$rainfall_mm)
  expect_equal(thrice$rainfall_mm.clim1, once$rainfall_mm + 100)
  expect_equal(thrice$rainfall_mm.clim2, once$rainfall_mm + 200)
})

test_that("the plot function recognises the columns of every strategy", {
  for (strategy in setdiff(names(strategies), "exact")) {
    result <- run(health, as_grid(daily), strategy)
    added <- setdiff(names(result), names(health))
    expect_true(all(added %in% .cpa_detect_climate_cols(result)), info = strategy)
  }
})

test_that("weekly climate data accept lags in whole weeks only", {
  d <- daily
  d[vars] <- lapply(d[vars], function(x) ifelse(is.na(x), 1, x))
  h <- make_health(as.Date("2023-03-12"))
  lagged <- suppressMessages(sus_climate_aggregate(h, as_grid(d), time_unit = "week",
    temporal_strategy = "discrete_lag", lag_days = 7, verbose = FALSE))
  before <- d$code_muni == "110001" & d$date %in% days("2023-03-05", "2023-03-11")
  expect_equal(lagged$lag7_rainfall_mm[1], sum(d$rainfall_mm[before]))
  expect_error(sus_climate_aggregate(h, as_grid(d), time_unit = "month",
    temporal_strategy = "discrete_lag", lag_days = 7, verbose = FALSE), "time_unit")
})

test_that("window strategies refuse weekly or monthly data", {
  monthly <- as_grid(daily[format(daily$date, "%d") == "01", ])
  attr(monthly, "sus_meta")$temporal$unit <- "month"
  expect_error(run(health, monthly, "moving_window"), "month")
  expect_error(run(health, monthly, "exact"), NA)
  expect_error(run(health, as_grid(daily), "moving_window", time_unit = "month"), "time_unit")
})

test_that("cold waves need their own threshold", {
  expect_error(suppressMessages(sus_climate_aggregate(
    health, as_grid(daily), temporal_strategy = "cold_wave_exceedance",
    window_days = 7, verbose = FALSE)), "threshold_value")
})

# ---- inputs ------------------------------------------------------------------

test_that("sf health data gives the same values in all strategies", {
  sf_health <- health
  sf_health <- sf::st_sf(as.data.frame(sf_health), sf_column_name = "geom")
  attr(sf_health, "sus_meta") <- attr(health, "sus_meta")
  class(sf_health) <- c("climasus_df", class(sf_health))
  for (clim in list(as_grid(daily), as_stations(daily))) {
    for (strategy in names(strategies)) {
      expect_matches(run(sf_health, clim, strategy), expected(strategy, health, daily),
                     health, health, paste("sf", strategy))
    }
  }
})

test_that("climate data for other municipalities is an error", {
  other <- daily
  other$code_muni <- "999999"
  expect_error(run(health, as_grid(other), "exact"), "code_muni")
})

test_that("invalid arguments are errors", {
  g <- as_grid(daily)
  call <- function(...) suppressMessages(sus_climate_aggregate(health, g, verbose = FALSE, ...))
  expect_error(call(time_unit = "semester"))
  expect_error(call(temporal_strategy = "moving_window"))
  expect_error(call(temporal_strategy = "discrete_lag"))
  expect_error(call(temporal_strategy = "offset_window"))
  expect_error(call(temporal_strategy = "weighted_window", window_days = 4, weights = 1:3))
  expect_error(call(temporal_strategy = "nope"))
})

# ---- real INMET and BR-DWGD (opt-in: downloads, slow) ------------------------

test_that("real RO data: exact returns the source values, station and grid", {
  skip_if_not(identical(Sys.getenv("CLIMASUS_REAL_TESTS"), "true"))
  quiet <- function(x) suppressWarnings(suppressMessages(x))
  inmet <- quiet(sus_climate_inmet(years = 2024, uf = "RO", time_unit = "day", verbose = FALSE))
  grid <- quiet(sus_grid_brdwgd(years = 2024, uf = "RO", vars = c("pr", "tmean"), verbose = FALSE))
  mun <- quiet(climasus4r:::get_spatial_munic_cache(
    level = "munic", cache_dir = path.expand("~/.climasus4r_cache/spatial"),
    use_cache = TRUE, lang = "pt", verbose = FALSE))
  mun <- sf::st_as_sf(mun)
  mun <- mun[substr(as.character(mun$code_muni), 1, 2) == "11", ]
  h <- expand.grid(i = seq_len(nrow(mun)), date = days("2024-03-01", "2024-03-10"))
  h <- data.frame(code_muni = substr(as.character(mun$code_muni), 1, 6)[h$i], date = h$date,
                  n_casos = 1, geom = sf::st_geometry(mun)[h$i])
  h <- as_climasus(h, "spatial", "munic", "day")

  from_grid <- run(h, grid, "exact")
  want <- grid$rainfall_mm[match(paste(from_grid$code_muni, from_grid$date),
                                 paste(grid$code_muni, grid$date))]
  expect_equal(from_grid$rainfall_mm, want)
  expect_false(anyNA(from_grid$rainfall_mm))

  # every station value in the result must be one INMET actually reported that day
  from_station <- run(h, inmet, "exact")
  for (v in intersect(c("rainfall_mm", "tair_dry_bulb_c"), names(from_station))) {
    reported <- paste(as.Date(inmet$date), round(inmet[[v]], 6))[!is.na(inmet[[v]])]
    got <- from_station[!is.na(from_station[[v]]), ]
    expect_true(all(paste(got$date, round(got[[v]], 6)) %in% reported), info = v)
  }
})
