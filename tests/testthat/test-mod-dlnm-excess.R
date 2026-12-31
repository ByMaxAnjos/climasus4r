# sus_mod_dlnm(): incomplete series. sus_mod_excess(): "spline" and "serfling".
# ("from_dlnm" is in test-mod-af.R)

quiet <- function(x) suppressWarnings(suppressMessages(x))

# ---- sus_mod_dlnm ------------------------------------------------------------

dlnm_data <- function(n = 700, lag = 7, base = 1) {
  set.seed(5)
  x <- 26 + 4 * sin(2 * pi * seq(1 - lag, n) / 365) + stats::rnorm(n + lag, 0, 2)
  m <- sapply(0:lag, function(l) x[(lag + 1:n) - l])
  colnames(m) <- paste0("tair_dry_bulb_c_lag", 0:lag)
  y <- stats::rpois(n, exp(base + 0.05 * (rowMeans(m) - 26)))
  as_dl(data.frame(date = as.Date("2020-01-01") + seq_len(n) - 1, n_casos = y, m))
}
as_dl <- function(d) structure(
  tibble::as_tibble(as.data.frame(d)), class = c("climasus_df", "tbl_df", "tbl", "data.frame"),
  sus_meta = list(system = "SIM", stage = "climate", type = "distributed_lag", history = character()))
fit_dl <- function(d, ...) sus_mod_dlnm(d, "n_casos", "tair_dry_bulb_c", verbose = FALSE, ...)
warnings_of <- function(expr) {
  w <- character()
  withCallingHandlers(suppressMessages(expr), warning = function(c) {
    w <<- c(w, conditionMessage(c)); invokeRestart("muffleWarning")
  })
  w
}

test_that("a missing count is not a zero", {
  skip_if_not_installed("dlnm")
  d <- dlnm_data()
  d$n_casos[101:150] <- NA
  w <- warnings_of(f <- fit_dl(d, lang = "en"))
  expect_equal(nrow(f$data_daily), nrow(d) - 50)
  expect_true(any(grepl("50 day", w)))
})

test_that("absent dates are announced, complete series are not", {
  skip_if_not_installed("dlnm")
  d <- dlnm_data()
  expect_false(any(grepl("absent|left out", warnings_of(fit_dl(d, lang = "en")))))
  positive <- as_dl(d[d$n_casos > 0, ])
  absent <- as.integer(diff(range(positive$date))) + 1 - nrow(positive)
  expect_gt(absent, 0)
  expect_true(any(grepl(paste(absent, "date"), warnings_of(fit_dl(positive, lang = "en")))))
})

test_that("several municipalities are added up, whatever the row order", {
  skip_if_not_installed("dlnm")
  d <- dlnm_data()
  two <- as_dl(rbind(as.data.frame(d), as.data.frame(d))[sample(2 * nrow(d)), ])
  f <- quiet(fit_dl(two))
  expect_equal(f$data_daily$y, 2 * d$n_casos)
  expect_equal(f$models$rr, quiet(fit_dl(d))$models$rr)
})

test_that("dispersion is the Pearson one used in the standard errors", {
  skip_if_not_installed("dlnm")
  f <- quiet(fit_dl(dlnm_data(base = -1.5)))
  expect_equal(f$diagnostics$disp_ratio, summary(f$model)$dispersion, tolerance = 1e-3)
})

test_that("a categorical covariate is an error, not a silent NA", {
  skip_if_not_installed("dlnm")
  d <- dlnm_data()
  d$dow <- weekdays(d$date)
  expect_error(quiet(fit_dl(d, covariates = "dow")), "dow")
})

test_that("the model recovers a known effect", {
  skip_if_not_installed("dlnm")
  f <- quiet(fit_dl(dlnm_data(3000, base = 3), argvar = list(fun = "lin"), ref_value = 24))
  p <- f$pred
  true_log_rr <- 0.05 * (p$predvar - 24)
  expect_equal(as.numeric(log(p$allRRfit)), true_log_rr, tolerance = 0.15)
})

# ---- sus_mod_excess ----------------------------------------------------------

days <- seq(as.Date("2015-01-01"), as.Date("2020-12-31"), "day")
study <- days >= as.Date("2020-01-01")
t <- as.numeric(days - days[1])
mu <- exp(3 + 0.00005 * t + 0.25 * cos(2 * pi * (t - 190) / 365.25))
excess <- function(y, method, ..., d = data.frame(date = days, n = y)) {
  quiet(sus_mod_excess(d, "n", method = method, verbose = FALSE, ...))
}
y2020 <- c("2020-01-01", "2020-12-31")

for (method in c("spline", "serfling")) {
  test_that(paste(method, "predicts the year after the control period"), {
    set.seed(11)
    y <- stats::rpois(length(days), mu)
    r <- excess(y, method, study_period = y2020)
    expect_equal(r$total$expected, sum(mu[study]), tolerance = 0.08)
    expect_true(all(abs(r$daily$expected / mu[study] - 1) < 0.25))
    expect_lt(mean(r$daily$is_excess), 0.08)

    # 300 extra cases in June are found, and only there
    june <- format(days, "%Y-%m") == "2020-06"
    y[june] <- y[june] + 10
    r2 <- excess(y, method, study_period = y2020, by = "month")
    expect_equal(r2$total$excess - r$total$excess, 300)
    expect_equal(which.max(r2$by_period$excess), 6L)
  })

  test_that(paste(method, "total interval is the delta method of the sum"), {
    set.seed(12)
    r <- excess(stats::rpois(length(days), mu), method, study_period = y2020, by = "season")
    # by simulation of the coefficients, independently of the package
    m <- r$model
    dates <- days[study]
    tt <- as.numeric(dates - days[1]) / 365.25
    x <- if (method == "serfling") {
      cbind(1, tt, tt^2, sin(2 * pi * tt), cos(2 * pi * tt), sin(4 * pi * tt), cos(4 * pi * tt))
    } else {
      cbind(1, .sex_season_basis(dates, 8), tt)
    }
    expect_equal(as.numeric(exp(x %*% stats::coef(m))), as.numeric(r$daily$expected))
    draws <- MASS::mvrnorm(4000, stats::coef(m), stats::vcov(m))
    totals <- colSums(exp(x %*% t(draws)))
    ci <- unname(stats::quantile(totals, c(0.025, 0.975)))
    expect_equal(c(r$total$expected_lo, r$total$expected_hi), ci, tolerance = 0.01)
    # narrower than adding up the daily limits
    expect_gt(r$total$expected_lo, sum(r$daily$expected_lo))
    expect_equal(sum(r$by_period$observed), r$total$observed)
  })
}

test_that("the seasonal spline is continuous at the new year and complete", {
  b <- .sex_season_basis(as.Date(c("2019-12-31", "2020-01-01", "2019-07-01")), 8)
  expect_lt(max(abs(b[1, ] - b[2, ])), 0.05)
  expect_equal(dim(b), c(3L, 7L))
})

test_that("inside the control period the spline follows the calendar", {
  set.seed(13)
  y <- stats::rpois(length(days), mu)
  r <- excess(y, "spline")
  x <- t / 365.25
  want <- stats::fitted(stats::glm(y ~ splines::ns(x, df = 48), family = stats::quasipoisson()))
  expect_equal(as.numeric(r$daily$expected), as.numeric(want), tolerance = 1e-6)
})

test_that("less than a year of control cannot predict other days", {
  d <- data.frame(date = days, n = 5)
  expect_error(excess(d = d, method = "spline", control_period = c("2019-06-01", "2019-12-31"),
                      study_period = y2020), "ano")
})

test_that("missing counts and repeated dates do not distort the excess", {
  set.seed(14)
  y <- stats::rpois(length(days), mu)
  full <- excess(y, "spline", study_period = y2020)
  gap <- y
  gap[which(study)[61:120]] <- NA
  r <- excess(gap, "spline", study_period = y2020)
  keep <- !is.na(r$daily$observed)
  expect_equal(r$total$excess, round(sum(full$daily$excess[keep]), 1), tolerance = 0.05)
  expect_false(anyNA(r$daily$cum_excess))

  split <- data.frame(date = rep(days, 2), n = c(y, y))
  twice <- excess(d = split, method = "spline", study_period = y2020)
  expect_equal(twice$total$observed, 2 * full$total$observed)
  expect_equal(twice$total$expected, 2 * full$total$expected, tolerance = 1e-4)
})

test_that("December belongs to the next summer", {
  key <- .mod_period_key(as.Date(c("2019-12-15", "2020-01-15", "2020-07-01")), "season")
  expect_equal(key$year, c(2020, 2020, 2020))
  expect_equal(key$season, c("DJF", "DJF", "JJA"))
})

test_that("error messages are readable in the three languages", {
  d <- data.frame(date = days, n = 5)
  for (l in c("pt", "en", "es")) {
    e <- tryCatch(quiet(sus_mod_excess(d, "casos", lang = l)), error = conditionMessage)
    expect_match(e, "casos")
    expect_no_match(e, "err_|\\{|parse")
  }
})
