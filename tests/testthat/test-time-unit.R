# a stand-in for the exported functions: daily table with the usual column kinds
fake_source <- function(n_days = 3L, municipalities = "310620", time_unit = NULL) {
  if (!is.null(time_unit)) {
    return(.with_time_unit(sys.function(), match.call(), parent.frame(), time_unit, "day"))
  }
  d <- tibble::tibble(
    code_muni = "310620",
    date = as.Date("2023-12-31") + seq_len(n_days) - 1L,
    rainfall_mm = 1, pm25_mean = seq_len(n_days) * 10
  )
  structure(d, sus_meta = list(temporal = list(unit = "day"), history = character()),
            class = c("climasus_df", class(d)))
}
environment(fake_source) <- new.env(parent = asNamespace("climasus4r"))

test_that("totals are summed, other variables averaged, rows counted", {
  r <- fake_source(time_unit = "month")
  expect_named(r, c("code_muni", "date", "rainfall_mm", "pm25_mean", "n_days"))
  expect_equal(r$date, as.Date(c("2023-12-01", "2024-01-01")))
  expect_equal(r$rainfall_mm, c(1, 2))
  expect_equal(r$pm25_mean, c(10, 25))
  expect_equal(sus_meta(r, "temporal")$unit, "month")
})

test_that("season keeps December with the following January", {
  r <- fake_source(time_unit = "season")
  expect_equal(r$date, as.Date("2023-12-01"))
  expect_equal(r$n_days, 3L)
})

test_that("a unit finer than the source or unknown is an error", {
  expect_error(.check_time_unit("week", "month"), "time_unit")
  expect_error(.check_time_unit("month", "year"), "time_unit")
  expect_error(.check_time_unit("fortnight", "day"), "time_unit")
  expect_silent(.check_time_unit("day", "hour"))
})

test_that("FRP is averaged per fire, not per day", {
  d <- tibble::tibble(code_muni = "1", date = as.Date("2023-01-01") + 0:1,
                      n_fires = c(1L, 3L), frp_mean = c(10, 30))
  r <- .aggregate_time_unit(d, "month")
  expect_equal(r$n_fires, 4L)
  expect_equal(r$frp_mean, 25)
  expect_false("n_days" %in% names(r))
})

test_that("every source validates time_unit before downloading", {
  expect_error(sus_grid_era5(2023, time_unit = "fortnight"), "time_unit")
  expect_error(sus_grid_fires(2023, time_unit = "fortnight"), "time_unit")
  expect_error(sus_grid_pollution_cams(time_unit = "hour"), "time_unit")
  expect_error(sus_grid_chirps(time_unit = "week"), "time_unit")
  expect_error(sus_grid_pollution_merra2(time_unit = "week"), "time_unit")
  expect_error(sus_grid_pollution_ghap(time_unit = "week"), "time_unit")
  expect_error(sus_grid_pdsi(time_unit = "day"), "time_unit")
  expect_error(sus_climate_inmet(time_unit = "fortnight"), "time_unit")
  expect_error(sus_grid_era5(2023, time_unit = "month"), "municipalities")
})

test_that("station data: season is dated and quarter is not left daily", {
  h <- data.frame(date = as.Date("2023-12-31") + 0:1, station_code = "A", rainfall_mm = 1)
  s <- .aggregate_meteo_data(h, "season")
  expect_equal(s$date, as.Date("2023-12-01"))
  expect_equal(s$rainfall_mm, 2)
  expect_equal(.aggregate_meteo_data(h, "quarter")$date,
               as.Date(c("2023-10-01", "2024-01-01")))
})

test_that("joining aggregated grids ignores the period columns", {
  health <- new_climasus_df(
    tibble::tibble(code_muni = "310620", date = as.Date("2023-12-01"), n_obitos = 3),
    list(system = "SIM", stage = "aggregate", type = "agg", history = character(0))
  )
  grid <- fake_source(time_unit = "season")
  meta <- attr(grid, "sus_meta")
  meta$stage <- "climate"
  attr(grid, "sus_meta") <- meta
  r <- sus_grid_join(health, grid, verbose = FALSE)
  expect_equal(r$rainfall_mm, 3)
  expect_false("n_days" %in% names(r))
})
