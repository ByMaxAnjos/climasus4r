# sus_grid_chirps: failed days are reported and never frozen in the Parquet cache
test_that("coverage is reused for duplicate polygons and recalculated for a new grid", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  geom <- sf::st_as_sfc(sf::st_bbox(c(xmin = 0.3, ymin = 0.25, xmax = 1.8, ymax = 2),
                                     crs = 4326))
  muni <- sf::st_sf(code_muni = c("3146107", "3146206"), geometry = c(geom, geom))
  first <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2,
                       vals = c(1, 2, 3, 4), crs = "EPSG:4326")
  second <- first
  terra::values(second) <- c(NA, 5, 7, 2)
  shifted <- terra::shift(first, dx = 0.25)
  for (fun in c("mean", "sum", "median", "min", "max")) {
    extract <- .chirps_extractor(muni, fun)
    for (r in list(first, second, shifted)) {
      expected <- exactextractr::exact_extract(r, muni, fun = fun, progress = FALSE)
      expect_equal(extract(r), expected, tolerance = 1e-7)
    }
  }
})

test_that("incomplete months are not cached; complete ones are not re-read", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  muni <- sf::st_sf(
    code_muni = "3146107",
    geometry = sf::st_as_sfc(sf::st_bbox(
      c(xmin = -44, ymin = -20.5, xmax = -43.5, ymax = -20), crs = 4326))
  )
  dir <- withr::local_tempdir()
  reads <- 0L
  fail_day <- "05"
  local_mocked_bindings(.chirps_read_window = function(row, window, ...) {
    reads <<- reads + 1L
    if (format(row$date_val, "%d") == fail_day) return(NULL)
    terra::rast(window, resolution = 0.05, vals = 1, crs = "EPSG:4326")
  })
  run <- function() sus_grid_chirps("daily", years = 2020, months = 1,
    municipalities = muni, cache_dir = dir, verbose = FALSE, parallel = FALSE)

  expect_warning(x <- run(), "2020-01-05")
  expect_equal(nrow(x), 30)
  expect_equal(sus_meta(x, "user")$missing_dates, as.Date("2020-01-05"))
  expect_length(list.files(dir, "parquet$", recursive = TRUE), 0)

  fail_day <- "none"
  expect_equal(nrow(run()), 31)
  reads <- 0L
  expect_equal(nrow(run()), 31)
  expect_equal(reads, 0L)
})

test_that("an unreachable server aborts instead of being skipped", {
  dest <- file.path(withr::local_tempdir(), "a.tif")
  expect_error(
    climasus4r:::.chirps_download_file("http://127.0.0.1:1/a.tif", dest, FALSE, FALSE,
      climasus4r:::.chirps_msgs$en, tries = 1L),
    "unavailable"
  )
  expect_length(list.files(dirname(dest)), 0)
})

test_that(".chirps_read_window crops a cached file and drops -9999", {
  skip_if_not_installed("terra")
  f <- file.path(withr::local_tempdir(), "a.tif")
  r <- terra::rast(terra::ext(-45, -43, -21, -19), resolution = 0.5,
                   crs = "EPSG:4326", vals = c(-9999, 1:15))
  terra::writeRaster(r, f)
  out <- climasus4r:::.chirps_read_window(
    list(cache_tif = f), terra::ext(-45, -44.2, -19.9, -19), TRUE, FALSE, NULL)
  expect_equal(dim(out)[1:2], c(2, 2))
  expect_equal(terra::values(out, mat = FALSE), c(NA, 1, 4, 5))
})

test_that("a missing COG falls back to the global file across GDAL wordings", {
  skip_if_not_installed("terra")
  tif <- file.path(withr::local_tempdir(), "full.tif")
  terra::writeRaster(
    terra::rast(terra::ext(0, 1, 0, 1), resolution = 0.5, vals = 1,
                crs = "EPSG:4326"),
    tif)
  real_read <- climasus4r:::.chirps_try_read_window
  local_mocked_bindings(
    .chirps_try_read_window = function(path, window) {
      if (!startsWith(path, "/vsicurl/")) return(real_read(path, window))
      list(raster = NULL, problems = paste0(
        "`/vsicurl/https://data.chc.ucsb.edu/x.cog' does not exist in the ",
        "file system, and is not recognized as a supported dataset name."))
    },
    .chirps_download_file = function(url, cache_path, use_cache, verbose, msg, tries = 3L) tif
  )
  row <- list(cache_tif = tempfile(), filename = "x.tif.gz",
              url = "https://example.invalid/x.tif.gz",
              url_window = "https://example.invalid/x.cog")
  out <- climasus4r:::.chirps_read_window(
    row, terra::ext(0, 1, 0, 1), FALSE, FALSE, climasus4r:::.chirps_msgs$en)
  expect_true(inherits(out, "SpatRaster"))
})

test_that("a COG connection timeout falls back to one global download attempt", {
  skip_if_not_installed("terra")
  tif <- file.path(withr::local_tempdir(), "full.tif")
  terra::writeRaster(
    terra::rast(terra::ext(0, 1, 0, 1), resolution = 0.5, vals = 1,
                crs = "EPSG:4326"),
    tif)
  real_read <- climasus4r:::.chirps_try_read_window
  seen_tries <- integer()
  local_mocked_bindings(
    .chirps_try_read_window = function(path, window) {
      if (!startsWith(path, "/vsicurl/")) return(real_read(path, window))
      list(raster = NULL,
           problems = "CURL error: Failed to connect; Timeout was reached")
    },
    .chirps_download_file = function(url, cache_path, use_cache, verbose, msg, tries = 3L) {
      seen_tries <<- c(seen_tries, tries)
      tif
    }
  )
  row <- list(cache_tif = tempfile(), filename = "x.tif.gz",
              url = "https://example.invalid/x.tif.gz",
              url_window = "https://example.invalid/x.cog")
  out <- climasus4r:::.chirps_read_window(
    row, terra::ext(0, 1, 0, 1), FALSE, FALSE, climasus4r:::.chirps_msgs$en)
  expect_true(inherits(out, "SpatRaster"))
  expect_equal(seen_tries, 1L)
})

test_that("network failure wordings are recognised as transient", {
  msgs <- c(
    "CURL error: Failed to connect; Timeout was reached",
    "CURL error: Couldn't connect to server",
    "CURL error: Could not resolve host: data.chc.ucsb.edu",
    "GDAL) HTTP error code: 0 - https://data.chc.ucsb.edu/x.cog",
    "CURL error: Operation timed out after 8001 milliseconds",
    "Connection reset by peer", "SSL handshake failed"
  )
  for (m in msgs) expect_true(climasus4r:::.chirps_is_transient_error(m), info = m)
  expect_false(climasus4r:::.chirps_is_transient_error("HTTP response code: 404"))
})

test_that("a daily download uses a short timeout and is not retried after a timeout", {
  dest <- file.path(withr::local_tempdir(), "chirps-v2.0.2020.01.09.tif.gz")
  calls <- 0L
  seen_timeouts <- integer()
  testthat::local_mocked_bindings(
    download.file = function(url, destfile, ...) {
      calls <<- calls + 1L
      seen_timeouts <<- c(seen_timeouts, getOption("timeout"))
      warning("URL 'x': Timeout of 45 seconds was reached")
    },
    .package = "utils"
  )
  expect_error(
    climasus4r:::.chirps_download_file("https://example.invalid/x.tif.gz", dest,
      FALSE, FALSE, climasus4r:::.chirps_msgs$en, tries = 3L),
    "unavailable"
  )
  expect_equal(calls, 1L)
  expect_equal(seen_timeouts, 45L)
  expect_length(list.files(dirname(dest)), 0)
})

test_that("non-404 COG failures get one short global download attempt", {
  skip_if_not_installed("terra")
  tif <- file.path(withr::local_tempdir(), "full.tif")
  terra::writeRaster(
    terra::rast(terra::ext(0, 1, 0, 1), resolution = 0.5, vals = 1,
                crs = "EPSG:4326"),
    tif)
  real_read <- climasus4r:::.chirps_try_read_window
  seen_tries <- integer()
  local_mocked_bindings(
    .chirps_try_read_window = function(path, window) {
      if (!startsWith(path, "/vsicurl/")) return(real_read(path, window))
      list(raster = NULL, problems = "HTTP response error: 403 Forbidden")
    },
    .chirps_download_file = function(url, cache_path, use_cache, verbose, msg, tries = 3L) {
      seen_tries <<- c(seen_tries, tries)
      tif
    }
  )
  row <- list(cache_tif = tempfile(), filename = "x.tif.gz",
              url = "https://example.invalid/x.tif.gz",
              url_window = "https://example.invalid/x.cog")
  out <- climasus4r:::.chirps_read_window(
    row, terra::ext(0, 1, 0, 1), FALSE, FALSE, climasus4r:::.chirps_msgs$en)
  expect_true(inherits(out, "SpatRaster"))
  expect_equal(seen_tries, 1L)
})

test_that("server-down errors carry structured fields for parallel workers", {
  e <- tryCatch(
    climasus4r:::.chirps_abort_down(climasus4r:::.chirps_msgs$en, "x.tif.gz", "timeout"),
    error = function(e) e)
  expect_s3_class(e, "chirps_server_down")
  expect_equal(e$chirps_filename, "x.tif.gz")
  expect_equal(e$chirps_reason, "timeout")
  expect_match(conditionMessage(e), "unavailable")
})

test_that("transient COG connection failures are retried", {
  skip_if_not_installed("terra")
  attempts <- 0L
  local_mocked_bindings(.chirps_try_read_window = function(path, window) {
    attempts <<- attempts + 1L
    if (attempts == 1L) {
      return(list(raster = NULL,
                  problems = "CURL error: Failed to connect; Timeout was reached"))
    }
    list(raster = terra::rast(window, resolution = 0.1, vals = 1,
                              crs = "EPSG:4326"), problems = character())
  })
  row <- list(cache_tif = tempfile(), filename = "chirps-v2.0.2025.01.tif.gz",
              url = "https://example.invalid/file.tif.gz",
              url_window = "https://example.invalid/file.cog")
  out <- climasus4r:::.chirps_read_window(
    row, terra::ext(0, 1, 0, 1), FALSE, FALSE, climasus4r:::.chirps_msgs$en)
  expect_true(inherits(out, "SpatRaster"))
  expect_equal(attempts, 2L)
})

test_that("version 3.0 uses its own URLs and never reuses the 2.0 cache", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  muni <- sf::st_sf(code_muni = "3146107", geometry = sf::st_as_sfc(sf::st_bbox(
    c(xmin = -44, ymin = -20.5, xmax = -43.5, ymax = -20), crs = 4326)))
  dir <- withr::local_tempdir()
  urls <- character()
  local_mocked_bindings(.chirps_read_window = function(row, window, ...) {
    urls <<- c(urls, row$url_window)
    terra::rast(window, resolution = 0.05, vals = 1, crs = "EPSG:4326")
  })
  run <- function(...) sus_grid_chirps(years = 2020, months = 1,
    municipalities = muni, cache_dir = dir, verbose = FALSE, ...)
  run(); run(version = "3.0")
  expect_length(urls, 2)
  expect_match(urls[2], "CHIRPS/v3.0/monthly/global/tifs/chirps-v3.0.2020.01.tif", fixed = TRUE)
  expect_match(
    climasus4r:::.chirps_file_info("daily", 2020, 1, 5, "3.0")$url,
    "v3.0/daily/final/rnl/2020/chirps-v3.0.rnl.2020.01.05.tif", fixed = TRUE)
  expect_error(run(version = "3.0", resolution = "annual"), "CHIRPS 3.0")
})

test_that("municipality cache is separated by aggregation function", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  muni <- sf::st_sf(code_muni = "3146107", geometry = sf::st_as_sfc(sf::st_bbox(
    c(xmin = -44, ymin = -20.5, xmax = -43.5, ymax = -20), crs = 4326)))
  dir <- withr::local_tempdir()
  reads <- 0L
  local_mocked_bindings(.chirps_read_window = function(row, window, ...) {
    reads <<- reads + 1L
    terra::rast(window, resolution = 0.05, vals = 1, crs = "EPSG:4326")
  })
  run <- function(agg_fun) sus_grid_chirps("monthly", years = 2020, months = 1,
    municipalities = muni, agg_fun = agg_fun, cache_dir = dir, verbose = FALSE)

  run("mean")
  run("sum")
  run("sum")
  expect_equal(reads, 2L)
})

test_that("Parquet cache missing a municipality-date row is rejected", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  muni <- sf::st_sf(code_muni = "3146107", geometry = sf::st_as_sfc(sf::st_bbox(
    c(xmin = -44, ymin = -20.5, xmax = -43.5, ymax = -20), crs = 4326)))
  dir <- withr::local_tempdir()
  reads <- 0L
  local_mocked_bindings(.chirps_read_window = function(row, window, ...) {
    reads <<- reads + 1L
    terra::rast(window, resolution = 0.05, vals = 1, crs = "EPSG:4326")
  })
  run <- function() sus_grid_chirps("daily", years = 2020, months = 1,
    municipalities = muni, cache_dir = dir, verbose = FALSE, parallel = FALSE)

  complete <- run()
  reads <- 0L
  local_mocked_bindings(.read_parquet_smart = function(path) complete[-1, ])
  expect_equal(nrow(run()), 31L)
  expect_equal(reads, 31L)
})

test_that("health data (data.frame, lazy table or repeated sf) can be `municipalities`", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  skip_if_not_installed("arrow")
  square <- function(x) sf::st_as_sfc(sf::st_bbox(
    c(xmin = x, ymin = -10, xmax = x + 0.5, ymax = -9.5), crs = 4326))
  dir <- withr::local_tempdir()
  local_mocked_bindings(get_spatial_munic_cache = function(...)
    sf::st_sf(code_muni = c(1100205, 1100304, 1100049),
              geom = c(square(-64), square(-60), square(-62))))
  local_mocked_bindings(.chirps_read_window = function(row, window, ...)
    terra::rast(window, resolution = 0.05, vals = 1, crs = "EPSG:4326"))
  run <- function(x) sus_grid_chirps("monthly", years = 2020, months = 1,
    municipalities = x, cache_dir = dir, verbose = FALSE)

  # residence wins over other 7-digit columns
  health <- data.frame(codigo_unidade_saude = "1100049",
                       codigo_municipio_notificacao = "110004",
                       codigo_municipio_residencia = c("110020", "110030", "110020"))
  expect_equal(run(health)$code_muni, c("1100205", "1100304"))
  expect_equal(run(arrow::arrow_table(health))$code_muni, c("1100205", "1100304"))

  joined <- sf::st_sf(code_muni = c("110020", "110020"),
                      geom = c(square(-64), square(-64)))
  expect_equal(run(joined)$code_muni, "110020")   # repeated sf keeps its codes

  expect_error(run(data.frame(codigo_unidade_saude = "1100049")), "municip")
})

test_that("parallel and workers are validated", {
  expect_error(sus_grid_chirps(years = 2020, parallel = NA), "parallel")
  expect_error(sus_grid_chirps(years = 2020, workers = 0), "workers")
})

test_that("months read before a server failure stay cached; DuckDB and plain sf work", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  skip_if_not_installed("duckdb")
  skip_if_not_installed("dbplyr")
  square <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = -64, ymin = -10, xmax = -63.5, ymax = -9.5), crs = 4326))
  local_mocked_bindings(get_spatial_munic_cache = function(...)
    sf::st_sf(code_muni = 1100205, geom = square))
  down <- TRUE
  read <- integer()
  local_mocked_bindings(.chirps_read_window = function(row, window, ...) {
    if (down && row$month == 2) stop("server down")
    read <<- c(read, row$month)
    terra::rast(window, resolution = 0.05, vals = 1, crs = "EPSG:4326")
  })
  dir <- withr::local_tempdir()
  run <- function(x) sus_grid_chirps("monthly", years = 2020, months = 1:2,
    municipalities = x, cache_dir = dir, verbose = FALSE)

  con <- DBI::dbConnect(duckdb::duckdb())
  withr::defer(DBI::dbDisconnect(con, shutdown = TRUE))
  DBI::dbWriteTable(con, "h", data.frame(codigo_municipio_residencia = "110020"))
  health <- dplyr::tbl(con, "h")

  expect_error(run(health), "server down")
  down <- FALSE
  read <- integer()
  expect_equal(nrow(run(health)), 2)
  expect_equal(read, 2L)

  # sf with only the residence column, next to another 6-digit column
  x <- sf::st_sf(codigo_municipio_notificacao = "110004",
                 codigo_municipio_residencia = "110020", geom = square)
  expect_equal(unique(run(x)$code_muni), "110020")
})

test_that("parallel failures preserve completed monthly groups", {
  skip_if_not_installed("terra")
  skip_if_not_installed("sf")
  skip_if_not_installed("exactextractr")
  skip_if_not_installed("future")
  skip_if_not_installed("furrr")
  square <- sf::st_as_sfc(sf::st_bbox(
    c(xmin = -64, ymin = -10, xmax = -63.5, ymax = -9.5), crs = 4326))
  muni <- sf::st_sf(code_muni = 1100205, geom = square)
  local_mocked_bindings(get_spatial_munic_cache = function(...) muni)
  # Exercise the parallel block's error handling without opening worker sockets
  # (restricted test runners may not permit localhost server sockets).
  local_mocked_bindings(.sus_plan = function(...) invisible())
  local_mocked_bindings(.sus_map = function(X, FUN, parallel = FALSE) lapply(X, FUN))
  fail_month <- 2L
  local_mocked_bindings(.chirps_read_window = function(row, window, ...) {
    if (row$month == fail_month) stop("simulated CHIRPS timeout")
    terra::rast(window, resolution = 0.05, vals = 1, crs = "EPSG:4326")
  })
  dir <- withr::local_tempdir()
  run <- function() sus_grid_chirps("monthly", years = 2020, months = 1:2,
    municipalities = muni, cache_dir = dir, verbose = FALSE,
    parallel = TRUE, workers = 2)

  expect_error(run(), "simulated CHIRPS timeout")
  expect_true(any(grepl("202001", list.files(file.path(dir, "parquet"),
                                               recursive = TRUE))))
  fail_month <- 0L
  expect_equal(nrow(run()), 2L)
})
