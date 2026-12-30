# Statistical checks of sus_mod_casecrossover, _its, _ml, _vulnerability_index, _swot

quiet <- function(e) suppressWarnings(suppressMessages(e))
msgs  <- function(e) paste(cli::ansi_strip(capture.output(suppressWarnings(e), type = "message")), collapse = " ")

# ---- case-crossover ---------------------------------------------------------
cc_days <- function(n = 1096, seed = 1) {
  set.seed(seed)
  data.frame(date = as.Date("2018-01-01") + seq_len(n) - 1, temp = rnorm(n))
}
cc <- function(d, ...) quiet(sus_mod_casecrossover(d, exposure_col = "temp", verbose = FALSE, ...))

test_that("conditional Poisson with weekday strata equals the case-crossover likelihood", {
  skip_if_not_installed("survival")
  d <- cc_days(730)
  d$n_obitos <- rpois(730, 3 * exp(0.2 * d$temp))
  d$ym_dow <- format(d$date, "%Y-%m-%u")
  r <- cc(d, stratum = "ym_dow", family = "poisson")
  # one matched set per case day, weighted by the number of cases
  ex <- do.call(rbind, lapply(split(d, d$ym_dow), function(z)
    do.call(rbind, lapply(which(z$n_obitos > 0), function(i)
      data.frame(id = paste(z$ym_dow[1], i), case = as.integer(seq_len(nrow(z)) == i), temp = z$temp, w = z$n_obitos[i])))))
  strata <- survival::strata
  g <- summary(survival::coxph(survival::Surv(rep(1, nrow(ex)), case) ~ temp + strata(id), ex, weights = w, ties = "breslow"))
  expect_equal(r$or_table$estimate, g$coefficients[1, "coef"], tolerance = 1e-5)
  expect_equal(log(r$or_table$or_hi / r$or_table$or) / qnorm(.975), g$coefficients[1, "se(coef)"], tolerance = 1e-4)
})

test_that("clogit uses the exact conditional likelihood (and runs with survival not attached)", {
  skip_if_not_installed("survival")
  d <- cc_days()
  d$n_obitos <- rbinom(nrow(d), 1, plogis(-0.5 + 0.5 * d$temp))
  # brute force: elementary symmetric polynomials
  nll <- function(b) -sum(vapply(split(d, format(d$date, "%Y-%m")), function(k) {
    f <- 1
    for (u in exp(b * k$temp)) f <- c(f, 0) + u * c(0, f)
    b * sum(k$temp[k$n_obitos == 1]) - log(f[sum(k$n_obitos) + 1])
  }, numeric(1)))
  expect_equal(cc(d, method = "clogit", stratum = "month")$or_table$estimate, optimize(nll, c(-1, 2))$minimum, tolerance = 1e-3)
})

test_that("lags follow the calendar when days are missing, and gaps are reported", {
  d <- cc_days(2000, 9)
  l2 <- c(NA, NA, head(d$temp, -2))
  d$n_obitos <- rpois(2000, 5 * exp(0.3 * ifelse(is.na(l2), 0, l2)))
  set.seed(2)
  g <- d[-sample(3:1999, 400), ]
  r <- cc(g, lag = 2)
  expect_equal(r$data$exposure_val, l2[match(r$data$date, d$date)])
  expect_equal(r$or_table$estimate, 0.3, tolerance = 0.12)
  expect_match(msgs(sus_mod_casecrossover(g, exposure_col = "temp", verbose = FALSE, lang = "en")), "400 day\\(s\\) missing")
  expect_no_match(msgs(sus_mod_casecrossover(d, exposure_col = "temp", verbose = FALSE, lang = "en")), "missing from")
})

test_that("strata without cases do not narrow the interval", {
  d <- cc_days(2000, 3)
  d$n_obitos <- rpois(2000, .02) * (1 + rpois(2000, 1))
  r <- cc(d)
  tot <- tapply(r$data$outcome_val, r$data$stratum_id, sum)
  expect_true(any(tot == 0))
  k <- r$data[tot[r$data$stratum_id] > 0, ]
  g <- summary(glm(outcome_val ~ exposure_val + factor(stratum_id), quasipoisson(), k))
  expect_equal(log(r$or_table$or_hi / r$or_table$or) / qnorm(.975), g$coefficients[2, 2], tolerance = 1e-4)
})

test_that("case-crossover arguments and labels are honest", {
  d <- cc_days()
  d$n_obitos <- rnbinom(nrow(d), size = 1, mu = 5)
  expect_gt(cc(d, family = "poisson")$diagnostics$disp_ratio, 2)
  expect_equal(cc(d, lag = c(0, 6))$or_table$lag_spec, "0,6")
  expect_equal(cc(d, lag = 0:6)$or_table$lag_spec, "0-6")
  expect_error(cc(d, lag = -1), "lag")
  expect_error(cc(d, family = "negbin"), "family")
  expect_error(cc(d, outcome_col = "typo"), "typo")
  expect_s3_class(cc(d, lang = "fr"), "climasus_casecrossover")
  d$temp <- as.numeric(format(d$date, "%m"))
  expect_error(cc(d), "estratos")
  expect_error(cc(d, method = "clogit"), "estratos")
  expect_error(cc(d, method = "clogit", stratum = "month"), "estratos")
  d$temp <- rnorm(nrow(d))
  expect_match(msgs(print(cc(d))), "RR =")
})

# ---- interrupted time series ------------------------------------------------
its_days <- function(lev = -.2, sl = -2e-4, ar = 0, n = 2192) {
  set.seed(1)
  d <- data.frame(date = as.Date("2014-01-01") + seq_len(n) - 1)
  d$t <- 0:(n - 1)
  d$D <- as.numeric(d$date >= as.Date("2017-01-01"))
  d$S <- pmax(0, as.numeric(d$date - as.Date("2017-01-01")))
  e <- if (ar > 0) as.numeric(arima.sim(list(ar = ar), n, sd = .15)) else 0
  d$n_obitos <- rpois(n, exp(3 + 1e-4 * d$t + lev * d$D + sl * d$S + .2 * sin(2 * pi * d$t / 365.25) + e))
  d$cv <- rnorm(n)
  d
}
its <- function(d, ...) quiet(sus_mod_its(d, interruption_dates = "2017-01-01", verbose = FALSE, ...))

test_that("ITS equals an independent segmented regression and its counterfactual", {
  d <- its_days()
  r <- its(d)
  w <- 2 * pi * as.numeric(format(d$date, "%j")) / 365.25
  g <- glm(n_obitos ~ t + D + S + sin(w) + cos(w) + sin(2 * w) + cos(2 * w), quasipoisson(), d)
  expect_equal(log(r$effects$level_ratio), unname(coef(g)["D"]), tolerance = 1e-6)
  expect_equal(r$effects$slope_daily_log, unname(coef(g)["S"]), tolerance = 1e-6)
  X <- model.matrix(g); X[, c("D", "S")] <- 0
  expect_equal(as.numeric(r$counterfactual$counterfactual), as.numeric(exp(X %*% coef(g))), tolerance = 1e-6)
  expect_equal(log(r$effects$level_ci_hi / r$effects$level_ratio) / qnorm(.975), summary(g)$coefficients["D", 2], tolerance = 1e-5)
})

test_that("ITS drops rows with a missing covariate everywhere", {
  d <- its_days()
  d$cv[1:500] <- NA
  r <- its(d, covariates = "cv")
  expect_equal(r$meta$n_obs, nobs(r$model))
  # Poisson with intercept and step: mean fitted = mean observed in each segment
  s <- its(d, covariates = "cv", counterfactual = FALSE)$segments
  expect_equal(s$mean_predicted, s$mean_observed)
})

test_that("ITS reports autocorrelation, overdispersion and bad dates", {
  expect_lt(its(its_days(ar = .7))$meta$autocorr_pval, .001)
  expect_match(msgs(sus_mod_its(its_days(ar = .7), interruption_dates = "2017-01-01", verbose = FALSE, lang = "en")), "autocorrelation")
  expect_gt(its(its_days())$meta$autocorr_pval, .01)
  d <- its_days()
  d$n_obitos <- rnbinom(nrow(d), size = 2, mu = 20)
  expect_gt(its(d, family = "poisson")$meta$disp_ratio, 2)
  bad <- function(x) quiet(sus_mod_its(d, interruption_dates = x, verbose = FALSE))
  expect_error(bad(c("2017-01-01", "xx")), "AAAA-MM-DD")
  expect_equal(nrow(bad(c("2017-01-01", "2017-01-01"))$effects), 1L)
})

# ---- machine learning -------------------------------------------------------
test_that("ML predictions are out of fold, unrounded and never invented", {
  skip_if_not_installed("xgboost")
  set.seed(1)
  n <- 300
  d <- data.frame(g = rep(letters[1:6], 50), x = rnorm(n), z = rnorm(n))
  d$y <- rpois(n, exp(1 + .5 * d$x))
  fit <- function(d, ...) quiet(sus_mod_ml(d, "y", nrounds = 40, verbose = FALSE, ...))
  r <- fit(d, feature_cols = c("x", "z"), id_col = "g", nfold = 6)
  ref <- fit(d, feature_cols = c("x", "z"), id_col = "g", nfold = 6)
  expect_identical(r$predictions, ref$predictions)
  expect_equal(r$performance$RMSE_cv, sqrt(mean((d$y - r$predictions$cv_predicted)^2)))

  # a missing group is a group: its rows used to be "predicted" as exactly 0
  d2 <- d; d2$g[d2$g == "a"] <- NA
  expect_equal(fit(d2, feature_cols = c("x", "z"), id_col = "g", nfold = 6)$predictions$cv_predicted,
               r$predictions$cv_predicted)

  expect_error(fit(d, feature_cols = c("x", "y")), "y")
  d2$g <- "a"
  expect_error(fit(d2, feature_cols = c("x", "z"), id_col = "g"), "grupo")
  expect_equal(is.na(predict(r, data.frame(x = c(1, NA), z = 0))), c(FALSE, TRUE))

  d3 <- d; d3$y <- d$y * 1e-6
  p <- fit(d3, feature_cols = c("x", "z"), objective = "reg:squarederror")
  expect_equal(p$predictions$residual, d3$y - p$predictions$cv_predicted)
  expect_true(all(p$predictions$cv_predicted != 0))

  d$date <- as.Date("2020-01-01") + seq_len(n)
  expect_match(msgs(sus_mod_ml(d, "y", c("x", "z"), nrounds = 5, verbose = FALSE, lang = "en")), "folds are random")
})

# ---- vulnerability index ----------------------------------------------------
vi_exp <- data.frame(city = c("a", "b", "c", "d"), h = c(10, 20, 30, 50))
vi_ac  <- data.frame(city = c("a", "b", "c", "d"), hdi = c(.9, .7, .6, .5))
vi <- function(...) quiet(sus_mod_vulnerability_index(..., verbose = FALSE))

test_that("the index equals a hand calculation, with weights and direction", {
  v <- vi(vi_exp, NULL, vi_ac, pillar_weights = c(exposure = 3, adaptive_capacity = 1))
  E <- (vi_exp$h - 10) / 40; A <- (vi_ac$hdi - .5) / .4
  expect_equal(unname(coef(v)[vi_exp$city]), round((3 * E + 1 - A) / 4, 4))
  expect_equal(v$vi_table$city[1], "d")
  x <- (3 * E + 1 - A) / 4
  expect_equal(v$gini_coefficient, mean(abs(outer(x, x, "-"))) / (2 * mean(x)))
})

test_that("missing indicators stay missing", {
  s <- data.frame(city = c("a", "b", "c", "d"), old = c(1, 1, NA, 1), none = NA_real_)
  for (m in c("minmax", "zscore")) {
    v <- vi(vi_exp, s, vi_ac, normalize = m)
    expect_true(is.na(v$normalized_indicators$sen_old[3]))
    expect_true(all(is.na(v$normalized_indicators$sen_none)))
    expect_true(is.na(v$vi_table$sensitivity_score[v$vi_table$city == "c"]))
  }
  expect_match(msgs(sus_mod_vulnerability_index(vi_exp, s, vi_ac, verbose = FALSE, lang = "en")), "1 city/cities without data")
})

test_that("z-score index does not favour cities lacking adaptive capacity", {
  v <- vi(vi_exp, NULL, vi_ac[1:3, ], normalize = "zscore")
  z <- function(x) (x - mean(x)) / sd(x)
  expect_equal(unname(coef(v)[c("a", "b", "c", "d")]),
               round(c((z(vi_exp$h)[1:3] - z(vi_ac$hdi[1:3])) / 2, z(vi_exp$h)[4]), 4))
  expect_true(is.na(v$gini_coefficient))
})

test_that("misspelled weights are reported and bad fits error", {
  expect_match(msgs(sus_mod_vulnerability_index(vi_exp, weights = c(hh = 5), verbose = FALSE, lang = "en")), "hh")
  expect_match(msgs(sus_mod_vulnerability_index(vi_exp, pillar_weights = c(exposur = 5), verbose = FALSE, lang = "en")), "exposur")
  expect_error(vi(vi_exp, weights = c(h = -1)), "weights")
  expect_error(vi(vi_exp, fits = list(1)), "climasus_dlnm")
})

# ---- SWOT -------------------------------------------------------------------
swot <- function(...) quiet(sus_mod_swot(..., verbose = FALSE, lang = "en"))
fake_af <- function(total, heat, cold) {
  p <- c(total, heat, cold)
  structure(list(total = tibble::tibble(
    component = c("total", "heat", "cold"), af = p / 100, af_lo = 0, af_hi = 0, af_pct = p,
    af_pct_lo = 0, af_pct_hi = 0, an = p * 10, an_lo = 0, an_hi = 0, n_cases = 1000)), class = "climasus_af")
}
score_of <- function(s, code) { i <- s$indicators[s$indicators$ind_code == code, ]; stats::setNames(i$norm_score, i$entity) }

test_that("SWOT puts the vulnerability index on the 0-100 scale", {
  s <- swot(vi(vi_exp, NULL, vi_ac))
  expect_equal(score_of(s, "exposure_vi")[c("a", "d")], c(a = 0, d = 100))
  expect_equal(score_of(s, "exposure_inv")[c("a", "d")], c(a = 100, d = 0))
  expect_equal(score_of(s, "adaptive_capacity_vi")[c("a", "d")], c(a = 100, d = 0))
  expect_equal(s$scores$T_cat[s$scores$entity == "d"], "High")
  # the absent pillar has no score and is not counted
  expect_equal(s$scores$n_W, rep(0L, 4))
  expect_true(all(is.na(s$scores$W_score)))
  z <- swot(vi(vi_exp, NULL, vi_ac, normalize = "zscore"))
  expect_equal(range(score_of(z, "vi_score_threat")), c(0, 100))
})

test_that("a protective attributable fraction is not a weakness", {
  s <- swot(af = fake_af(-30, -30, 4))
  expect_equal(unname(score_of(s, "heat_af_pct")), 0)
  expect_equal(unname(score_of(s, "af_total_inv")), 100)
  expect_equal(unname(score_of(s, "cold_af_pct")), 4)
  expect_equal(s$indicators$raw_value[s$indicators$ind_code == "heat_af_pct"], -30)
})

test_that("the largest burden is the weakest strength", {
  af <- list(big = fake_af(20, 15, 5), mid = fake_af(10, 5, 5), small = fake_af(1, 1, 0))
  s <- swot(burden = quiet(sus_mod_burden(af, verbose = FALSE)))
  expect_equal(score_of(s, "burden_rank_inv"), c(big = 0, mid = 50, small = 100))
  expect_equal(score_of(s, "burden_an")[["big"]], 100)
  # a single component used to leave no entity at all
  h <- swot(burden = quiet(sus_mod_burden(af, component = "heat", verbose = FALSE)))
  expect_equal(nrow(h$scores), 3L)
  # cities of both sources receive the shared indicators
  u <- swot(vi(vi_exp), af = af$mid, burden = quiet(sus_mod_burden(af, verbose = FALSE)))
  expect_length(score_of(u, "heat_af_pct"), 7L)
})

test_that("the heat RR is the one at P95, as labelled", {
  dl <- structure(list(exposure_response = tibble::tibble(pct = c(.5, .95, .99), rr = c(1, 1.2, 2))), class = "climasus_dlnm")
  expect_equal(swot(dlnm = dl)$indicators$raw_value, 1.2)
  expect_error(swot(dlnm = dl, labels = "a"), "length 3")
})

test_that("case-crossover compares the same weekday of the same month by default", {
  set.seed(21)
  n <- 1461
  d <- data.frame(date = as.Date("2018-01-01") + seq_len(n) - 1)
  dow <- as.integer(format(d$date, "%u"))
  d$x <- stats::rnorm(n) + (dow >= 6) # the exposure has a weekly pattern too
  d$n <- stats::rpois(n, exp(3 + 0.05 * d$x - 0.4 * (dow >= 6)))
  d$own <- format(d$date, "%Y-%m-%u")
  est <- function(...) suppressMessages(suppressWarnings(
    sus_mod_casecrossover(d, "n", "x", verbose = FALSE, ...)))$or_table$estimate
  expect_equal(est(), est(stratum = "own"))
  expect_lt(abs(est() - 0.05), 0.02)
  expect_gt(abs(est(stratum = "month") - 0.05), 0.05) # why it is not the default
})

test_that("swot announces that it is experimental", {
  vi <- suppressMessages(sus_mod_vulnerability_index(
    exposure = data.frame(city = c("a", "b", "c"), heat = 1:3), verbose = FALSE))
  expect_message(sus_mod_swot(vulnerability = vi, lang = "en"), "xperimental")
})
