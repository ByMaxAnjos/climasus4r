# sus_mod_af() and sus_mod_excess(): every day must get the RR of its own exposure
# history, checked against dlnm::crosspred(at = <matrix of lagged exposures>).

skip_if_not_installed("dlnm")
skip_if_not_installed("MASS")

af_fit <- function(n = 500, lag = 10) {
  set.seed(3)
  x <- round(26 + 4 * sin(2 * pi * seq(-lag, n - 1) / 365) + stats::rnorm(n + lag, 0, 1.5), 1) # ties
  m <- sapply(0:lag, function(l) x[(lag + 1:n) - l])
  colnames(m) <- paste0("tair_dry_bulb_c_lag", 0:lag)
  y <- stats::rpois(n, exp(1 + 0.08 * (rowMeans(m) - 26)))
  df <- structure(
    tibble::as_tibble(data.frame(date = as.Date("2020-01-01") + seq_len(n) - 1, n_casos = y, m)),
    sus_meta = list(system = "SIM", stage = "climate", type = "distributed_lag", history = character()),
    class = c("climasus_df", "tbl_df", "tbl", "data.frame"))
  suppressWarnings(suppressMessages(
    sus_mod_dlnm(df, "n_casos", "tair_dry_bulb_c", lag_max = lag, verbose = FALSE)))
}

fit <- af_fit()
fit$diagnostics$has_autocorr <- FALSE # tested on its own below
x <- fit$data_daily$tair_dry_bulb_c_lag0
cases <- fit$data_daily$y

history <- as.matrix(fit$data_daily[paste0("tair_dry_bulb_c_lag", 0:10)])
cen <- fit$meta$ref_value

rr_by_day <- function(model, keep = function(v) TRUE) {
  cb <- fit$crossbasis
  h <- history
  h[!keep(h)] <- cen
  as.numeric(dlnm::crosspred(cb, model, at = unname(h), cen = cen)$allRRfit)
}

test_that("AN uses the exposure that occurred at each lag", {
  af <- sus_mod_af(fit, nsim = 0, verbose = FALSE)
  an <- cases * (1 - 1 / rr_by_day(fit$model))
  expect_equal(af$daily$an, an)
  expect_equal(af$total$an, c(
    sum(an),
    sum(cases * (1 - 1 / rr_by_day(fit$model, function(v) v >= cen))),
    sum(cases * (1 - 1 / rr_by_day(fit$model, function(v) v <= cen)))
  ))
})

test_that("Monte Carlo intervals equal one crosspred per draw", {
  set.seed(1)
  af <- sus_mod_af(fit, nsim = 40, range = c(28, Inf), verbose = FALSE)
  set.seed(1)
  nms <- grep("^cb", names(stats::coef(fit$model)), value = TRUE)
  draws <- MASS::mvrnorm(40, stats::coef(fit$model)[nms], stats::vcov(fit$model)[nms, nms])
  sims <- apply(draws, 1, function(b) {
    model <- fit$model
    model$coefficients[nms] <- b
    c(sum(cases * (1 - 1 / rr_by_day(model))),
      sum(cases * (1 - 1 / rr_by_day(model, function(v) v >= 28))))
  }) / sum(cases)
  ci <- function(v) unname(stats::quantile(v, c(0.025, 0.975)))
  expect_equal(c(af$total$af_lo[1], af$total$af_hi[1]), ci(sims[1, ]))
  expect_equal(c(af$custom$af_lo, af$custom$af_hi), ci(sims[2, ]))
})

test_that("delta-method bounds respect alpha", {
  wide <- sus_mod_af(fit, nsim = 0, alpha = 0.05, verbose = FALSE)$total
  narrow <- sus_mod_af(fit, nsim = 0, alpha = 0.5, verbose = FALSE)$total
  expect_true(narrow$af_lo[1] > wide$af_lo[1] && narrow$af_hi[1] < wide$af_hi[1])
})

test_that("the matrix works for other bases", {
  for (argvar in list(list(fun = "lin"), list(fun = "bs", degree = 2, df = 4),
                      list(fun = "thr", thr.value = 27, side = "h"),
                      list(fun = "strata", breaks = c(24, 28)))) {
    cb <- dlnm::crossbasis(history, lag = 10, argvar = argvar, arglag = list(fun = "strata", df = 3))
    b <- seq_len(ncol(cb)) / 100
    want <- dlnm::crosspred(cb, coef = b, vcov = diag(length(b)), model.link = "log",
                            at = unname(history), cen = cen)$allfit
    expect_equal(drop(.dlnm_history_matrix(cb, history, cen) %*% b), as.numeric(want),
                 ignore_attr = TRUE, info = argvar$fun)
  }
})

test_that("the AF recovers a known burden", {
  # linear effect spread over the lags: the true AN is known for every day
  set.seed(9)
  n <- 3000
  x <- 26 + 4 * sin(2 * pi * seq(-10, n - 1) / 365) + stats::rnorm(n + 10, 0, 2)
  m <- sapply(0:10, function(l) x[(11:(n + 10)) - l])
  colnames(m) <- paste0("tair_dry_bulb_c_lag", 0:10)
  log_rr <- rowSums(0.01 * (m - 20))
  y <- stats::rpois(n, 20 * exp(log_rr))
  df <- structure(
    tibble::as_tibble(data.frame(date = as.Date("2015-01-01") + seq_len(n) - 1, n_casos = y, m)),
    sus_meta = list(system = "SIM", stage = "climate", type = "distributed_lag", history = character()),
    class = c("climasus_df", "tbl_df", "tbl", "data.frame"))
  f <- suppressWarnings(suppressMessages(sus_mod_dlnm(
    df, "n_casos", "tair_dry_bulb_c", lag_max = 10, ref_value = 20, dof_per_year = 1L,
    argvar = list(fun = "lin"), verbose = FALSE)))
  truth <- sum(y * (1 - exp(-log_rr))) / sum(y)
  total <- suppressWarnings(sus_mod_af(f, verbose = FALSE))$total[1, ]
  expect_equal(total$af, truth, tolerance = 0.1)
  expect_true(total$af_lo < truth && truth < total$af_hi)
})

test_that("excess from a DLNM uses the counterfactual at the reference", {
  dates <- fit$data_daily$date
  ex <- suppressWarnings(suppressMessages(sus_mod_excess(
    fit, method = "from_dlnm", study_period = as.character(dates[c(201, 500)]),
    control_period = as.character(dates[c(1, 200)]), verbose = FALSE)))
  want <- (stats::fitted(fit$model) / rr_by_day(fit$model))[201:500]
  expect_equal(ex$daily$expected, unname(want), tolerance = 0.01)
})

test_that("the delta method is close to Monte Carlo", {
  set.seed(1)
  mc <- sus_mod_af(fit, nsim = 4000, verbose = FALSE)$total[1, ]
  delta <- sus_mod_af(fit, nsim = 0, verbose = FALSE)$total[1, ]
  expect_equal(delta$af_hi - delta$af_lo, mc$af_hi - mc$af_lo, tolerance = 0.15)
})

test_that("period AF comes from the unrounded AN", {
  af <- sus_mod_af(fit, nsim = 0, by = "month", verbose = FALSE)
  month <- format(af$daily$date, "%Y-%m")
  want <- tapply(af$daily$an, month, sum) / tapply(af$daily$cases, month, sum)
  expect_equal(af$by_period$af, as.numeric(want))
  expect_equal(sum(af$by_period$cases), sum(cases))
})

test_that("residual autocorrelation reaches the user", {
  bad <- fit
  bad$diagnostics$has_autocorr <- TRUE
  expect_warning(af <- sus_mod_af(bad, nsim = 0, verbose = FALSE, lang = "en"), "autocorrelation")
  expect_true(af$meta$residual_autocorr)
  expect_output(print(af), "WARNING")
})

test_that("invalid arguments are errors", {
  expect_error(sus_mod_af(fit, range = c(27, 22), verbose = FALSE), "range")
  expect_error(sus_mod_af(fit, nsim = -1, verbose = FALSE), "nsim")
  expect_error(sus_mod_af(fit, alpha = 2, verbose = FALSE), "alpha")
})

test_that("a missing covariate keeps days and predictions aligned", {
  d <- tibble::as_tibble(fit$data_daily)
  names(d)[names(d) == "y"] <- "n_casos"
  d$cbo <- sin(seq_len(nrow(d)))
  d$cbo[c(50, 51, 90)] <- NA
  d <- structure(d, class = c("climasus_df", class(d)), sus_meta = list(
    system = "SIM", stage = "climate", type = "distributed_lag", history = character()))
  f <- suppressWarnings(suppressMessages(sus_mod_dlnm(
    d, "n_casos", "tair_dry_bulb_c", lag_max = 10, covariates = "cbo", verbose = FALSE)))
  expect_equal(nrow(f$data_daily), nrow(d) - 3)
  expect_length(stats::fitted(f$model), nrow(f$data_daily))
  expect_no_error(suppressWarnings(sus_mod_af(f, nsim = 0, verbose = FALSE)))
})
