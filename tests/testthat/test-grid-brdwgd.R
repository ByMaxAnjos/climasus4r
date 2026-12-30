# Offline tests: a tiny Parquet with the layout of the Zenodo files stands in for them
fake_brdwgd <- function(dir) {
  dates <- as.Date(c("2022-12-31", "2023-01-01", "2023-01-02", "2024-03-20"))
  for (v in c("Tmax", "Tmin", "pr")) {
    d <- expand.grid(code_muni = c(3106200, 3170206, 3550308), date = dates,
                     stat = c("mean", "max"))
    d$name <- paste0(v, "_3.2.3_", d$stat)
    base <- c(Tmax = 30, Tmin = 20, pr = 5)[[v]]
    d$value <- ifelse(d$stat == "mean", base, 999) + (d$code_muni == 3170206)
    con <- DBI::dbConnect(duckdb::duckdb())
    duckdb::duckdb_register(con, "d", d[c("code_muni", "date", "name", "value")])
    DBI::dbExecute(con, sprintf("COPY d TO '%s' (FORMAT PARQUET)",
                                file.path(dir, paste0(v, ".parquet"))))
    DBI::dbDisconnect(con, shutdown = TRUE)
  }
}

local_brdwgd <- function(env = parent.frame()) {
  src <- withr::local_tempdir(.local_envir = env)
  fake_brdwgd(src)
  testthat::local_mocked_bindings(
    .brdwgd_url = function(file_var) file.path(src, paste0(file_var, ".parquet")),
    .env = env
  )
  list(src = src, cache = withr::local_tempdir(.local_envir = env))
}

get_mg <- function(p, ...) {
  sus_grid_brdwgd(years = 2023, uf = "MG", cache_dir = p$cache, verbose = FALSE, ...)
}

test_that("returns one row per municipality and day with the mean statistic", {
  p <- local_brdwgd()
  r <- get_mg(p)
  expect_s3_class(r, "climasus_df")
  expect_named(r, c("code_muni", "date", "tair_max_c", "tair_min_c", "rainfall_mm"))
  expect_equal(nrow(r), 4L)  # 2 MG municipalities x 2 days; SP and 2022 are left out
  expect_setequal(r$code_muni, c("310620", "317020"))
  expect_equal(r$tair_max_c[r$code_muni == "310620"], c(30, 30))
  expect_equal(sus_meta(r, "stage"), "climate")
  expect_equal(sus_meta(r, "type"), "brdwgd")
})

test_that("tmean is the midpoint of tmax and tmin", {
  p <- local_brdwgd()
  r <- get_mg(p, vars = "tmean")
  expect_named(r, c("code_muni", "date", "tair_dry_bulb_c"))
  expect_equal(r$tair_dry_bulb_c[r$code_muni == "310620"], c(25, 25))
})

test_that("municipality codes with 6 or 7 digits select the same rows", {
  p <- local_brdwgd()
  a <- sus_grid_brdwgd(2023, vars = "pr", municipalities = "310620",
                       cache_dir = p$cache, verbose = FALSE)
  b <- sus_grid_brdwgd(2023, vars = "pr", municipalities = 3106200,
                       cache_dir = p$cache, verbose = FALSE)
  expect_equal(a$rainfall_mm, c(5, 5))
  expect_equal(a$code_muni, b$code_muni)
})

test_that("a second call is served from the cache", {
  p <- local_brdwgd()
  first <- get_mg(p)
  unlink(p$src, recursive = TRUE)
  expect_equal(get_mg(p)$tair_max_c, first$tair_max_c)
  expect_length(list.files(p$cache, "\\.part$", recursive = TRUE), 0L)
})

test_that("years control the source: 2024-2025 use the grid, Zenodo 2024 warns", {
  p <- local_brdwgd()
  expect_error(sus_grid_brdwgd(2026, uf = "MG", cache_dir = p$cache), "2025")
  expect_error(
    sus_grid_brdwgd(2025, uf = "MG", source = "zenodo", cache_dir = p$cache),
    "2024"
  )
  expect_warning(
    sus_grid_brdwgd(2024, uf = "MG", vars = "pr", source = "zenodo",
                    cache_dir = p$cache, verbose = FALSE),
    "20/03/2024"
  )
})

test_that("2024-2025 read the v3.2.4 grid and do not warn about partial 2024", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  square <- function(x) sf::st_as_sfc(sf::st_bbox(
    c(xmin = x, ymin = -10, xmax = x + 0.5, ymax = -9.5), crs = 4326))
  muni <- sf::st_sf(code_muni = c("110020", "110030"),
                    geometry = c(square(-64), square(-62)))
  calls <- character()
  local_mocked_bindings(
    get_spatial_munic_cache = function(...) muni,
    .brdwgd_grid_series = function(v, units, years, months, cache_dir, use_cache,
                                   msg, verbose) {
      calls <<- c(calls, v)
      data.frame(code_muni = rep(units$code_muni, each = 2),
                 date = as.Date(c("2025-01-01", "2025-01-02")),
                 value = 1, stringsAsFactors = FALSE)
    }
  )
  dir <- withr::local_tempdir()
  expect_warning(
    r <- sus_grid_brdwgd(2025, months = 1, vars = c("tmax", "tmin", "pr"),
                         uf = "RO", cache_dir = dir, verbose = FALSE),
    NA
  )
  expect_setequal(calls, c("tmax", "tmin", "pr"))
  expect_equal(nrow(r), 4L)
  expect_named(r, c("code_muni", "date", "tair_max_c", "tair_min_c", "rainfall_mm"))
  expect_match(sus_meta(r, "temporal")$source, "3.2.4")
})

test_that("v3.2.4 grid URLs and variable names map correctly", {
  expect_equal(climasus4r:::.brdwgd_grid_files[["eto"]], "ET")
  expect_equal(
    climasus4r:::.brdwgd_grid_url("pr", 2025),
    paste0("https://github.com/fcoliveira-utfpr/dados_met/releases/",
           "download/pr-anual-v1/pr_2025.nc")
  )
})

test_that("the result joins to health data with lags", {
  p <- local_brdwgd()
  health <- new_climasus_df(
    tibble::tibble(code_muni = "310620", date = as.Date("2023-01-02"), n_obitos = 3),
    list(system = "SIM", stage = "aggregate", type = "agg", history = character(0))
  )
  r <- sus_grid_join(health, get_mg(p), lag_days = 1, verbose = FALSE)
  expect_equal(r$tair_max_c_lag1, 30)
})

test_that("time_unit sums rainfall and averages temperature per period", {
  p <- local_brdwgd()
  m <- get_mg(p, time_unit = "month")
  expect_named(m, c("code_muni", "date", "tair_max_c", "tair_min_c", "rainfall_mm",
                    "n_days"))
  expect_equal(m$n_days, c(2L, 2L))
  expect_equal(m$date, as.Date(c("2023-01-01", "2023-01-01")))
  expect_equal(m$rainfall_mm[m$code_muni == "310620"], 10)  # 2 days of 5 mm
  expect_equal(m$tair_max_c[m$code_muni == "310620"], 30)
  expect_equal(sus_meta(m, "temporal")$unit, "month")
  y <- get_mg(p, time_unit = "year", vars = "tmean")
  expect_equal(y$tair_dry_bulb_c[y$code_muni == "310620"], 25)
})

test_that("epiweek, season and multi-day units date the periods", {
  p <- local_brdwgd()
  one <- function(u) {
    r <- get_mg(p, vars = "pr", time_unit = u)
    r[r$code_muni == "310620", ]
  }
  # 2023-01-01 is a Sunday: first day of epidemiological week 1
  w <- one("epiweek")
  expect_equal(w$date, as.Date("2023-01-01"))
  expect_equal(c(w$epi_year, w$epi_week, w$n_days), c(2023L, 1L, 2L))
  expect_equal(one("week")$date, w$date)
  expect_equal(one("season")$date, as.Date("2022-12-01"))
  expect_equal(one("quarter")$rainfall_mm, 10)
  expect_equal(one("5 days")$n_days, 2L)
  expect_error(one("fortnight"), "time_unit")
  expect_error(one("hour"), "time_unit")
})
