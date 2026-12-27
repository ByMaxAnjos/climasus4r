era5_dl <- function(path, size = NULL) {
  suppressWarnings(climasus4r:::.era5_download_file(
    "https://example.invalid/f.nc", path, use_cache = TRUE, verbose = FALSE,
    msg = climasus4r:::.era5_msgs$pt, expected_size = size
  ))
}

fake_download <- function(n_bytes, then = function() 0L) {
  function(url, destfile, ...) {
    writeBin(raw(n_bytes), destfile)
    then()
  }
}

test_that("an interrupted or incomplete download leaves nothing in the cache", {
  path <- file.path(withr::local_tempdir(), "f.nc")
  failures <- list(
    interrupt = function() rlang::interrupt(),
    warning = function() { warning("downloaded length 3 != reported length 10"); 0L }
  )
  for (f in failures) {
    testthat::local_mocked_bindings(download.file = fake_download(3, f), .package = "utils")
    tryCatch(era5_dl(path), interrupt = function(e) NULL)
    expect_length(list.files(dirname(path)), 0L)
  }
})

test_that("a cached file with the wrong size is downloaded again", {
  path <- file.path(withr::local_tempdir(), "f.nc")
  writeBin(raw(3), path)
  testthat::local_mocked_bindings(download.file = fake_download(10), .package = "utils")
  expect_equal(era5_dl(path, size = 10), path)
  expect_equal(file.size(path), 10)
})

test_that("a complete cached file is not downloaded again", {
  path <- file.path(withr::local_tempdir(), "f.nc")
  writeBin(raw(10), path)
  testthat::local_mocked_bindings(
    download.file = function(...) stop("must not download"), .package = "utils"
  )
  expect_equal(era5_dl(path, size = 10), path)
  expect_equal(era5_dl(path), path)  # size unknown (offline): keep the file
})
