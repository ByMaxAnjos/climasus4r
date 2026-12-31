test_that("UNIPLU reads only requested stations and years through Arrow", {
  skip_if_not_installed("arrow")
  tmp <- withr::local_tempdir()
  path <- file.path(tmp, "table_data.parquet")
  fixture <- tibble::tibble(
    gauge_code = c("a", "a", "a", "b"),
    datetime = as.POSIXct(c("2019-12-31", "2020-01-01", "2022-06-01", "2020-02-01"),
                          tz = "UTC"),
    rain_mm = c(1, 2, 3, 4)
  )
  arrow::write_parquet(fixture, path)

  out <- climasus4r:::.uniplu_read_observations(path, "a", c(2020, 2022))
  expect_equal(out$gauge_code, c("a", "a"))
  expect_equal(as.integer(format(out$datetime, "%Y")), c(2020L, 2022L))
  expect_equal(out$rain_mm, c(2, 3))
})

test_that("UNIPLU rejects years after the published dataset period before downloading", {
  expect_error(
    sus_climate_uniplu(years = 2026, uf = "RO", verbose = FALSE),
    "1885 and 2025"
  )
})
