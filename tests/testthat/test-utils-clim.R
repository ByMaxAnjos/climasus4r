# Tests for pure helper functions in R/utils-clim.R

test_that(".expand_year_range handles NULL, single year, and vectors", {
  expect_null(.expand_year_range(NULL))
  expect_identical(.expand_year_range(2020), 2020L)
  expect_identical(.expand_year_range(c(2022, 2020, 2021)), c(2020L, 2021L, 2022L))
  expect_identical(.expand_year_range(c(2020, 2020, 2021)), c(2020L, 2021L))
})

test_that(".calculate_dew_point matches known Magnus-formula values", {
  # At 100% RH, dew point equals air temperature
  expect_equal(.calculate_dew_point(20, 100), 20, tolerance = 1e-6)

  # Lower humidity gives a lower dew point than air temperature
  dp <- .calculate_dew_point(25, 50)
  expect_lt(dp, 25)
  expect_gt(dp, 0)
})

test_that(".calculate_dew_point is vectorised", {
  result <- .calculate_dew_point(c(20, 25, 30), c(100, 80, 60))
  expect_length(result, 3)
  expect_true(all(is.finite(result)))
})

