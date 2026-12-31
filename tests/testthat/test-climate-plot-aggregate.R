test_that("automatic selection ranks signed correlations on each column's finite pairs", {
  d <- data.frame(
    date = as.Date("2024-01-01") + 1:6, n_casos = 1:6,
    lag7_rainfall_mm = c(6, 5, 4, 3, NA, Inf),
    spi_3 = c(1, 3, 2, 4, 6, 5), spei_3 = 1,
    mvwin7_temp = c(1, 2, rep(NA, 4))
  )
  p <- sus_climate_plot_aggregate(d, climate_cols = "auto", plot_type = "scatter",
                                  verbose = FALSE)
  ranking <- attr(p, "climate_ranking")
  expect_identical(ranking$variable, c("lag7_rainfall_mm", "spi_3", "spei_3", "mvwin7_temp"))
  expect_equal(ranking$rho, c(-1, stats::cor(d$spi_3, d$n_casos, method = "spearman"),
                              NA, NA))
  expect_equal(ranking$n, c(4, 6, 6, 2))
  expect_equal(p$data$x_val, 6:3)
  expect_error(sus_climate_plot_aggregate(d, climate_cols = "absent"), "not found")
  expect_error(sus_climate_plot_aggregate(d, climate_cols = "auto", max_cols = 0), "max_cols")
  d$n_casos <- 1L
  expect_error(sus_climate_plot_aggregate(d, climate_cols = "auto"), "No estimable")
})

test_that("both lag conventions support a single profile through lag 48", {
  set.seed(42)
  d <- data.frame(date = as.Date("2024-01-01") + 1:100, n_casos = rnorm(100))
  for (cols in list(paste0("lag", 0:48, "_temp"), paste0("temp_lag", 0:48))) {
    series <- d
    for (col in cols) series[[col]] <- rnorm(100)
    series[[cols[18]]] <- -series$n_casos
    series$temp <- series[[cols[1]]]
    p <- sus_climate_plot_aggregate(series, plot_type = "corr_rank", verbose = FALSE)
    expect_equal(p$data$lag_val, 0:48)
    expect_identical(attr(p, "climate_ranking")$variable[1], cols[18])
    expect_equal(p$data$rho[18], -1)
    expect_equal(nrow(attr(p, "climate_ranking")), 49L)
    m <- sus_climate_plot_aggregate(series, plot_type = "corr_matrix", verbose = FALSE)
    expect_equal(length(m$layers), 1L)
    expect_equal(nrow(m$data), 50 * 51 / 2)
    s <- sus_climate_plot_aggregate(series, climate_cols = "auto", plot_type = "distribution",
                                    max_cols = 2, verbose = FALSE)
    expect_equal(length(unique(s$data$variable)), 2L)
    expect_equal(nrow(attr(s, "climate_ranking")), 49L)
  }
})

test_that("mixed exposures use ranked bars and retain the full table", {
  d <- data.frame(date = as.Date("2024-01-01") + 1:10, n_casos = 1:10,
                  off7to14_temp = 10:1, gdd_w21tbase11 = 1:10,
                  temp_mean_w7 = c(1:8, NA, NA), wcet_c = 1:10)
  p <- sus_climate_plot_aggregate(d, plot_type = "corr_rank", max_cols = 2, verbose = FALSE)
  expect_equal(as.character(p$data$variable), c("off7to14_temp", "gdd_w21tbase11"))
  expect_equal(nrow(attr(p, "climate_ranking")), 4L)
  expect_equal(attr(p, "climate_ranking")$n, c(10, 10, 10, 8))
})
