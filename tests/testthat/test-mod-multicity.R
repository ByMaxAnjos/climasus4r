# sus_mod_pool(), sus_mod_metaregression(), sus_mod_sensitivity(), sus_mod_burden():
# checked against direct mvmeta/dlnm calls and simulated cities with a known curve.

skip_if_not_installed("dlnm")
skip_if_not_installed("mvmeta")
skip_if_not_installed("MASS")

true_logrr <- function(x) 0.003 * (x - 22)^2 # cumulative, spread evenly over the lags
knots <- list(fun = "ns", knots = c(18, 22, 27), Boundary.knots = c(4, 42))

city_fit <- function(mu, seed, slope = 0, argvar = knots, n = 900, lag = 3) {
  set.seed(seed)
  x <- mu + 3.5 * sin(2 * pi * seq(-lag, n - 1) / 365) + stats::rnorm(n + lag, 0, 2.5)
  m <- sapply(0:lag, function(l) x[(lag + 1:n) - l])
  colnames(m) <- paste0("tair_dry_bulb_c_lag", 0:lag)
  y <- stats::rpois(n, 60 * exp(rowMeans(true_logrr(m) + slope * (m - 22))))
  df <- structure(
    tibble::as_tibble(data.frame(date = as.Date("2015-01-01") + seq_len(n) - 1, n_casos = y, m)),
    sus_meta = list(system = "SIM", stage = "climate", type = "distributed_lag", history = character()),
    class = c("climasus_df", "tbl_df", "tbl", "data.frame"))
  suppressWarnings(suppressMessages(sus_mod_dlnm(
    df, "n_casos", "tair_dry_bulb_c", lag_max = lag, argvar = argvar,
    arglag = list(fun = "ns", df = 2), verbose = FALSE)))
}

quiet <- function(expr) suppressWarnings(suppressMessages(expr))

mus   <- c(a = 18, b = 21, c = 23, d = 26, e = 28)
z     <- as.numeric(scale(mus))
fits  <- Map(city_fit, mus, 1:5)
fits_cov <- Map(city_fit, mus, 11:15, slope = 0.03 * z)
covar <- data.frame(temp = unname(mus), row.names = names(mus))

nms   <- grep("^cbv", names(stats::coef(fits$a$model)), value = TRUE)
get_b <- function(fs) t(sapply(fs, function(f) stats::coef(f$model)[nms]))
get_v <- function(fs) lapply(fs, function(f) stats::vcov(f$model)[nms, nms])
expo  <- unlist(lapply(fits, function(f) f$data_daily$tair_dry_bulb_c_lag0))
cen   <- stats::median(expo)

# log-RR and SE by hand: sum over lags of (f(x) - f(cen)) %x% lag basis
by_hand <- function(b, v, x, ref) {
  basis <- function(x) unclass(splines::ns(x, knots = knots$knots, Boundary.knots = knots$Boundary.knots))
  lag_b <- do.call(dlnm::onebasis, c(list(x = 0:3), attr(fits$a$crossbasis, "arglag")))
  d <- (basis(x) - basis(rep(ref, length(x)))) %x% t(colSums(lag_b))
  fit <- drop(d %*% b)
  se <- sqrt(rowSums((d %*% v) * d))
  data.frame(rr = exp(fit), lo = exp(fit - stats::qnorm(0.975) * se), hi = exp(fit + stats::qnorm(0.975) * se))
}

test_that("pooled, city and BLUP estimates equal a direct calculation", {
  p <- quiet(sus_mod_pool(fits, pred_at = c(0.99, 0.75, 0.9), n_grid = 7, verbose = FALSE))
  direct <- mvmeta::mvmeta(get_b(fits), S = get_v(fits), method = "reml")
  q <- stats::quantile(expo, c(0.99, 0.75, 0.9), names = FALSE)
  # exact percentiles, in the order asked, whatever the grid
  expect_equal(as.data.frame(p$exposure_response[c("rr", "lo", "hi")]),
               by_hand(as.numeric(stats::coef(direct)), stats::vcov(direct), q, cen), tolerance = 1e-6)

  # raw and BLUP columns: same exposure, same reference
  blup <- mvmeta::blup(direct, vcov = TRUE)
  for (i in seq_along(fits)) {
    raw <- by_hand(get_b(fits)[i, ], get_v(fits)[[i]], q[2], cen)
    expect_equal(as.data.frame(p$city_table[i, c("rr", "lo", "hi")]), raw, tolerance = 1e-6)
    b <- by_hand(blup[[i]]$blup, blup[[i]]$vcov, q[2], cen)
    expect_equal(unlist(p$city_table[i, c("blup_rr", "blup_lo", "blup_hi")], use.names = FALSE),
                 unlist(b, use.names = FALSE), tolerance = 1e-6)
  }

  # Cochran Q by hand, around the fixed-effects estimate
  w <- lapply(get_v(fits), solve)
  b <- get_b(fits)
  fe <- solve(Reduce(`+`, w), Reduce(`+`, Map(function(w, i) w %*% b[i, ], w, 1:5)))
  Q <- sum(mapply(function(w, i) t(b[i, ] - fe) %*% w %*% (b[i, ] - fe), w, 1:5))
  expect_equal(p$heterogeneity$Q, Q, tolerance = 1e-3)
  expect_equal(p$heterogeneity$df, length(fe) * 4L)
})

test_that("pooling recovers the curve shared by cities with different climates", {
  p <- quiet(sus_mod_pool(fits, verbose = FALSE))
  curve <- p$exposure_curve[p$exposure_curve$exposure > 14 & p$exposure_curve$exposure < 33, ]
  truth <- exp(true_logrr(curve$exposure) - true_logrr(p$meta$ref_value))
  expect_lt(max(abs(log(curve$rr / truth))), 0.06)
})

test_that("cities with different knots are refused", {
  own <- Map(city_fit, mus[1:3], 1:3, MoreArgs = list(argvar = list(fun = "ns", df = 4)))
  expect_error(quiet(sus_mod_pool(own, lang = "en", verbose = FALSE)), "Boundary.knots")
  expect_error(quiet(sus_mod_metaregression(own, covar, lang = "en", verbose = FALSE)), "knots")
})

test_that("the p75 summary does not depend on pred_at", {
  p <- quiet(sus_mod_pool(fits, verbose = FALSE))
  expect_equal(tidy(quiet(sus_mod_pool(fits, pred_at = 0.95, verbose = FALSE)))$rr_p75,
               round(p$exposure_response$rr[1], 4))
  m <- quiet(sus_mod_metaregression(fits, covar, pred_at = c(0.95, 0.75), verbose = FALSE))
  expect_equal(tidy(m)$rr_p75, round(m$exposure_response$rr[2], 4))
  # a reversed range must not reverse the results
  r <- quiet(sus_mod_pool(fits, exposure_range = rev(range(expo)), verbose = FALSE))
  expect_equal(r$lag_response, p$lag_response)
  expect_equal(prod(p$lag_response$rr_lag), p$exposure_response$rr[1])
})

test_that("bad lists of cities give a clear error", {
  expect_error(quiet(sus_mod_pool(fits[1], lang = "en", verbose = FALSE)), ">= 2 cities")
  expect_error(quiet(sus_mod_pool(list(1, fits$a), lang = "en", verbose = FALSE)), "city_1")
  expect_error(quiet(sus_mod_sensitivity(list(1, fits$a), lang = "en", verbose = FALSE)), "Stratum 1")
  twice <- stats::setNames(fits[1:3], c("a", "a", "b"))
  expect_error(quiet(sus_mod_metaregression(twice, covar, lang = "en", verbose = FALSE)), "Repeated names")
  expect_error(quiet(sus_mod_sensitivity(twice, lang = "en", verbose = FALSE)), "Repeated names")
  expect_error(quiet(sus_mod_metaregression(fits[1:2], covar, lang = "en", verbose = FALSE)),
               "more than 2")
})

test_that("meta-regression separates the intercept from the covariate", {
  m <- quiet(sus_mod_metaregression(fits_cov, covar, verbose = FALSE))
  expo_c <- unlist(lapply(fits_cov, function(f) f$data_daily$tair_dry_bulb_c_lag0))
  y <- get_b(fits_cov)
  direct <- mvmeta::mvmeta(y ~ z, S = get_v(fits_cov), method = "reml")
  pick <- function(term) grep(term, names(stats::coef(direct)), fixed = TRUE)
  b <- as.numeric(stats::coef(direct))
  v <- stats::vcov(direct)

  # average city = intercept of every coefficient
  i0 <- pick("(Intercept)")
  want <- by_hand(b[i0], v[i0, i0], stats::quantile(expo_c, 0.95, names = FALSE), stats::median(expo_c))
  expect_equal(unlist(m$exposure_response[3, c("rr", "rr_lo", "rr_hi")], use.names = FALSE),
               unlist(want, use.names = FALSE), tolerance = 1e-5)
  # and it recovers the truth
  curve <- m$pooled_curve[m$pooled_curve$exposure > 16 & m$pooled_curve$exposure < 32, ]
  truth <- exp(true_logrr(curve$exposure) - true_logrr(m$meta$ref_value))
  expect_lt(max(abs(log(curve$rr / truth))), 0.1)

  # the chi-square p-value is not reliable with so few cities
  suppressWarnings(expect_message( # mvmeta also warns about convergence
    sus_mod_metaregression(fits_cov, covar, lang = "en", verbose = FALSE), "With 5 cities"))
  i1 <- pick(".z")
  expect_equal(m$covariate_tests$wald_stat, drop(b[i1] %*% solve(v[i1, i1]) %*% b[i1]), tolerance = 1e-3)
})

test_that("a city with a missing covariate is left out, not mixed with the others", {
  gap <- covar
  gap$temp[2] <- NA
  suppressMessages(expect_message(
    sus_mod_metaregression(fits_cov, gap, lang = "en", verbose = FALSE), "missing values"))
  got  <- quiet(sus_mod_metaregression(fits_cov, gap, verbose = FALSE))
  want <- quiet(sus_mod_metaregression(fits_cov[-2], covar[-2, , drop = FALSE], verbose = FALSE))
  expect_equal(got$city_table, want$city_table)
  expect_equal(got$heterogeneity, want$heterogeneity)

  # tibble with an id column in another order, name that needs quoting
  tbl <- tibble::tibble(id = rev(names(mus)), `mean temp` = rev(unname(mus)))
  expect_equal(quiet(sus_mod_metaregression(fits_cov, tbl, city_col = "id", verbose = FALSE))$covariate_tests$wald_stat,
               quiet(sus_mod_metaregression(fits_cov, covar, verbose = FALSE))$covariate_tests$wald_stat)
})

test_that("sensitivity uses alpha and the exact percentiles", {
  s  <- quiet(sus_mod_sensitivity(fits_cov, hot_percentile = 0.999, verbose = FALSE))
  s2 <- quiet(sus_mod_sensitivity(fits_cov, hot_percentile = 0.999, alpha = 0.5, verbose = FALSE))
  for (nm in names(fits_cov)) {
    f <- fits_cov[[nm]]
    q <- stats::quantile(f$data_daily$tair_dry_bulb_c_lag0, c(0.999, 0.01), names = FALSE)
    want <- by_hand(get_b(fits_cov)[nm, ], get_v(fits_cov)[[nm]], q, f$meta$ref_value)
    expect_equal(as.data.frame(s$rr_table[s$rr_table$stratum == nm, c("rr", "rr_lo", "rr_hi")]),
                 stats::setNames(want, c("rr", "rr_lo", "rr_hi")), tolerance = 1e-6, ignore_attr = TRUE)
  }
  width <- function(t) log(t$rr_hi / t$rr_lo)
  expect_equal(width(s2$rr_table) / width(s$rr_table),
               rep(stats::qnorm(0.75) / stats::qnorm(0.975), nrow(s$rr_table)))
  curves <- width(s2$stratum_curves) / width(s$stratum_curves)
  expect_equal(range(curves, na.rm = TRUE), rep(stats::qnorm(0.75) / stats::qnorm(0.975), 2))
})

test_that("the message names the stratum with the highest hot RR", {
  msg <- paste(capture.output(
    s <- sus_mod_sensitivity(fits_cov, lang = "en"), type = "message"), collapse = " ")
  top <- s$comparison$label[which.max(s$comparison$hot_rr)]
  skip_if(top == s$comparison$label[1], "ranking by index and by hot RR agree")
  expect_match(msg, paste0("heat-sensitive stratum: ", top))
})

fake_af <- function(an, cases, heat = an / 2) {
  structure(list(
    total = tibble::tibble(
      component = c("total", "heat", "cold"), n_cases = cases, an = c(an, heat, an - heat),
      an_lo = an - 1, an_hi = an + 1, af_pct = an / cases * 100),
    meta = list(climate_col = "t", outcome_col = "n", lag_max = 10, alpha = 0.05)
  ), class = c("climasus_af", "list"))
}
afs <- list(big = fake_af(300, 10000, 200), small = fake_af(50, 500, 10), mid = fake_af(150, 2000, 90))

test_that("burden totals cover all cities, whatever is shown", {
  b <- quiet(sus_mod_burden(afs, verbose = FALSE))
  expect_equal(b$burden_table$city, c("big", "mid", "small"))
  expect_equal(b$total_burden$an_total, 500)
  expect_equal(b$total_burden$af_pct_total, 4) # 500 / 12500, not the mean of 3, 7.5 and 10
  expect_equal(quiet(sus_mod_burden(afs, top_n = 1, verbose = FALSE))$total_burden, b$total_burden)

  heat <- quiet(sus_mod_burden(afs, component = "heat", verbose = FALSE))$total_burden
  expect_equal(heat$an_total, 300)
  expect_equal(heat$top_city_an, 200)
})

test_that("pct_of_total is a share of cases, also when ranking by percentage", {
  b <- quiet(sus_mod_burden(afs, rank_by = "af_pct", verbose = FALSE))
  expect_equal(b$burden_table$city, c("small", "mid", "big"))
  expect_equal(b$burden_table$pct_of_total, c(10, 30, 60))
  expect_equal(b$concentration$cumulative_pct, c(10, 40, 100))
})

test_that("excess totals are ratios of sums", {
  ex <- function(obs, exp) structure(list(
    total = tibble::tibble(n_days = 10L, observed = obs, expected = exp, excess = obs - exp,
                           excess_lo = 0, excess_hi = 1, excess_pct = (obs / exp - 1) * 100),
    meta = list(outcome_col = "n", method = "spline")), class = c("climasus_excess", "list"))
  b <- quiet(sus_mod_burden(list(a = ex(1100, 1000), b = ex(150, 100), c = ex(300, 200)),
                            rank_by = "excess_pct", top_n = 1, verbose = FALSE))
  expect_equal(b$total_burden$excess_total, 250)
  expect_equal(b$total_burden$excess_pct_total, 19.23) # 250 / 1300
  expect_equal(b$concentration$pct_of_total, 20)
})

test_that("burden warns about negative, mixed and repeated cities", {
  neg <- c(afs, list(low = fake_af(-600, 9000)))
  expect_message(b <- sus_mod_burden(neg, lang = "en", verbose = FALSE), "Negative burden in: \"low\"")
  expect_true(all(is.na(b$burden_table$pct_of_total)))
  other <- afs
  other$mid$meta$outcome_col <- "n_births"
  expect_message(sus_mod_burden(other, lang = "en", verbose = FALSE), "outcome_col")
  expect_error(sus_mod_burden(stats::setNames(afs, c("x", "x", "y")), component = "all",
                              lang = "en", verbose = FALSE), "Repeated names")
  expect_equal(sort(quiet(sus_mod_burden(unname(afs), verbose = FALSE))$burden_table$city),
               paste0("city_", 1:3))
  names(afs)[2] <- ""
  expect_setequal(quiet(sus_mod_burden(afs, verbose = FALSE))$burden_table$city, c("big", "city_2", "mid"))
})

test_that("burden from DLNM fits equals sus_mod_af() city by city", {
  b <- quiet(sus_mod_burden(fits[1:2], verbose = FALSE))
  want <- sapply(fits[1:2], function(f) quiet(sus_mod_af(f, nsim = 0, verbose = FALSE))$total$an[1])
  expect_equal(stats::setNames(b$burden_table$an, b$burden_table$city)[names(want)], want)
})

test_that("metaregression p-values hold with few cities", {
  skip_if_not_installed("mvmeta")
  set.seed(8)
  p <- replicate(60, {
    n <- 16; k <- 4
    S <- lapply(seq_len(n), function(i) diag(stats::runif(k, 0.1, 0.3)))
    psi <- 0.5 * diag(k) + 0.5
    y <- t(sapply(S, function(s) MASS::mvrnorm(1, rep(0, k), psi + s)))
    x <- as.numeric(scale(stats::rnorm(n)))
    fit <- suppressWarnings(mvmeta::mvmeta(y ~ x, S = S, method = "reml"))
    .mr_wald_tests(fit, "x", k)$p_value
  })
  expect_lte(mean(p < 0.05), 0.12)
  expect_gt(mean(p < 0.5), 0.2) # not merely always large
})
