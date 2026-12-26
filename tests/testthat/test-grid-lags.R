panel <- function() {
  h <- tidyr::expand_grid(date = as.Date("2015-01-01") + 0:39, code_muni = c("310620", "313670"))
  h$n_internacoes <- 1L
  g <- tidyr::expand_grid(date = as.Date("2014-12-01") + 0:70, code_muni = c("3106200", "3136702"))
  g$rainfall_mm <- as.numeric(g$date - as.Date("2014-12-01")) + ifelse(g$code_muni == "3106200", 0, 1000)
  list(h = new_climasus_df(h, list(system = "SIH-RD", stage = "spatial", type = "munic", backend = "tibble")),
       g = new_climasus_df(g, list(stage = "climate", type = "era5_land", backend = "tibble")))
}

test_that("lags are per municipality and use the climate before the health series", {
  p <- panel()
  r <- sus_grid_join(p$h, p$g, lag_days = 21, verbose = FALSE)
  expect_equal(nrow(r), 80L)
  expect_true(all(paste0("rainfall_mm_lag", 0:21) %in% names(r)))
  expect_false(anyNA(r))
  expect_equal(r$rainfall_mm_lag0, r$rainfall_mm)
  expect_true(all(r$rainfall_mm - r$rainfall_mm_lag7 == 7))
  expect_equal(sus_meta(r, "type"), "distributed_lag")
  expect_equal(names(sus_grid_join(p$h, p$g, verbose = FALSE)), c("date", "code_muni", "n_internacoes", "rainfall_mm"))
})

test_that("a climate series that starts too late is reported", {
  p <- panel(); g <- p$g[p$g$date >= as.Date("2015-01-01"), ]
  g <- new_climasus_df(tibble::as_tibble(g), sus_meta(p$g))
  expect_warning(sus_grid_join(p$h, g, lag_days = 5, verbose = FALSE), "5 primeiros dias")
})

test_that("the joined table goes straight into sus_mod_dlnm()", {
  skip_if_not_installed("dlnm")
  set.seed(1)
  g <- tidyr::expand_grid(date = as.Date("2014-12-01") + 0:760, code_muni = c("310620", "313670"))
  g$rainfall_mm <- stats::rgamma(nrow(g), 1, 0.1)
  h <- g[g$date >= as.Date("2015-01-01"), c("date", "code_muni")]; h$n_internacoes <- stats::rpois(nrow(h), 2)
  r <- sus_grid_join(new_climasus_df(h, list(system = "SIH-RD", stage = "spatial", type = "munic", backend = "tibble")),
                     new_climasus_df(g, list(stage = "climate", type = "era5_land", backend = "tibble")), lag_days = 21, verbose = FALSE)
  m <- suppressMessages(sus_mod_dlnm(r, outcome_col = "n_internacoes", climate_col = "rainfall_mm", lag_max = 21, ref_value = 0, verbose = FALSE))
  expect_s3_class(m, "climasus_dlnm")
})

test_that("cross-correlation follows days, not municipalities", {
  set.seed(1); n <- 400
  rain <- stats::rgamma(n, 1); cases <- c(rep(0, 7), rain[1:(n - 7)])
  d <- tidyr::expand_grid(i = 1:n, code_muni = as.character(1:20))
  d <- new_climasus_df(tibble::tibble(date = as.Date("2015-01-01") + d$i, code_muni = d$code_muni, rainfall_mm = rain[d$i], n_internacoes = cases[d$i]),
                       list(stage = "climate", type = "era5_land", backend = "tibble"))
  p <- suppressMessages(sus_climate_plot_aggregate(d, outcome_col = "n_internacoes", climate_cols = "rainfall_mm", plot_type = "ccf", max_lag = 21, verbose = FALSE))
  expect_equal(abs(p$data$lag_val[which.max(p$data$acf_val)]), 7)
  cat("sinal da defasagem:", p$data$lag_val[which.max(p$data$acf_val)], "\n")
})

test_that("single-series models warn about several rows per date", {
  p <- panel(); d <- sus_grid_join(p$h, p$g, verbose = FALSE)
  expect_warning(try(suppressMessages(sus_mod_casecrossover(d, "n_internacoes", "rainfall_mm", verbose = FALSE)), silent = TRUE), "linhas por data")
})
