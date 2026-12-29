# sus_grid_chirps: failed days are reported and never frozen in the Parquet cache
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
    municipalities = muni, cache_dir = dir, verbose = FALSE)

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

test_that("an unreachable window aborts without downloading the global file", {
  skip_if_not_installed("terra")
  local_mocked_bindings(.chirps_download_file = function(...) stop("downloaded"))
  row <- list(cache_tif = tempfile(), filename = "a.tif",
              url = "http://127.0.0.1:1/a.tif", url_window = "http://127.0.0.1:1/a.cog")
  expect_error(
    climasus4r:::.chirps_read_window(row, terra::ext(0, 1, 0, 1), FALSE, FALSE,
      climasus4r:::.chirps_msgs$en),
    "unavailable"
  )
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
    municipalities = muni, cache_dir = dir, verbose = FALSE)

  complete <- run()
  reads <- 0L
  local_mocked_bindings(.read_parquet_smart = function(path) complete[-1, ])
  expect_equal(nrow(run()), 31L)
  expect_equal(reads, 31L)
})
