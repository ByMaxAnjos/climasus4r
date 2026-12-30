# Statistical checks for sus_mod_spacetime_bayes / _exceedance / _predict.
# Fits use spatial_model = "besag" (about 1.5 s each; "bym2" takes 20 s).

# -- fixtures ------------------------------------------------------------------

st_fake <- function(model = "rw1", interaction = "none", family = "poisson") {
  cov <- diag(c(0.04, 0.0001, 0.01, 0.01, 0.01))
  nm <- c("(Intercept)", "x", "psi_1", "psi_2", "psi_3")
  dimnames(cov) <- list(nm, nm)
  cov[1, 2] <- cov[2, 1] <- -0.0019   # uncentred covariate
  q <- .st_quantile_probs
  rr <- data.frame(code_muni = rep(c("A", "B"), each = 3), time_idx = rep(1:3, 2))
  eta <- log(rgamma(6e5, 3, 2)) + rep(c(0, .2, .4, .6, .8, 1), 1e5)
  eta <- matrix(eta, 6)
  qt <- t(apply(eta, 1, quantile, probs = q, names = FALSE))
  rr$rr_mean <- rowMeans(exp(eta))
  rr$rr_lower95 <- exp(qt[, q == 0.025])
  rr$rr_upper95 <- exp(qt[, q == 0.975])
  rr$p_exceed <- rowMeans(eta > 0)
  rq <- data.frame(rr[, 1:2], qt)
  names(rq) <- c("code_muni", "time_idx", paste0("q", q))
  structure(list(
    fixed = data.frame(term = c("(Intercept)", "x"), mean = c(-1, 0.1),
                       sd = c(0.2, 0.01)),
    rr = rr, rr_quantiles = rq,
    spatial_re = data.frame(code_muni = c("A", "B"), phi_mean = c(0.3, -0.3), phi_sd = 0),
    temporal_re = data.frame(time_idx = 1:3, psi_mean = c(0.1, 0.2, 0.4), psi_sd = 0.1),
    interaction_re = if (interaction != "none") data.frame(
      code_muni = rep(c("B", "A"), each = 3), time_idx = rep(3:1, 2),
      gamma_mean = c(6:4, 3:1) / 10, gamma_sd = 0),
    forecast = list(
      lincomb_cov = cov, temporal_var = 0.05, temporal_rho = 0.5,
      interaction_var = data.frame(code_muni = c("B", "A"), var = c(0.2, 0.1))),
    model_spec = list(family = family, temporal_model = model,
                      interaction_type = interaction),
    data_last_obs = data.frame(code_muni = c("B", "A"), x = c(20, 10)),
    time_keys = 2019:2021, time_unit = "year"
  ), class = c("climasus_spacetime_bayes", "list"))
}

st_sim <- function() {
  set.seed(11)
  n <- 25L; T_ <- 8L
  xy <- expand.grid(r = 1:5, c = 1:5)
  A <- (as.matrix(dist(xy, "maximum")) == 1) * 1
  codes <- as.character(2400000 + 7 * seq_len(n))
  dimnames(A) <- list(codes, codes)
  u <- 0.4 * as.numeric(scale(xy$r + xy$c))
  d <- expand.grid(a = seq_len(n), t = seq_len(T_))
  d$code_muni <- codes[d$a]
  d$date <- seq(as.Date("2020-09-15"), by = "month", length.out = T_)[d$t]
  d$x <- rnorm(nrow(d), 25, 3)
  d$pop <- exp(rnorm(n, 3, 0.8))[d$a]
  d$eta <- -1.25 + 0.05 * d$x + u[d$a]
  d$y <- rpois(nrow(d), d$pop * exp(d$eta))
  list(d = d, A = A, codes = codes)
}
st_w <- function(A) structure(list(W = A, n_regions = nrow(A)),
                              class = c("climasus_weights", "list"))
st_fit <- function(d, A, ...) {
  args <- utils::modifyList(
    list(df = d, outcome = "y", W = st_w(A), time_unit = "month", covariates = "x",
         offset = "pop", spatial_model = "besag", verbose = FALSE, lang = "en"),
    list(...), keep.null = TRUE)
  do.call(sus_mod_spacetime_bayes, args)
}
st_pos <- function(d, tab) match(paste(d$code_muni, d$t),
                                 paste(tab$code_muni, tab$time_idx))
need_inla <- function() {
  skip_on_cran()
  skip_if_not_installed("INLA")
  old <- INLA::inla.getOption("num.threads")
  INLA::inla.setOption(num.threads = "2:1")
  withr::defer(INLA::inla.setOption(num.threads = old), parent.frame())
}

# -- time index ----------------------------------------------------------------

test_that("absent periods stay on the time axis", {
  ti <- .build_time_index(as.Date(c("2021-02-10", "2020-11-03", "2020-12-30")), "month")
  expect_equal(ti$keys, c(202011L, 202012L, 202101L, 202102L))
  expect_equal(ti$index, c(4L, 1L, 2L))
  expect_equal(ti$gaps, 202101L)
  expect_equal(.build_time_index(c(2022, 2019, 2021), "year")$index, c(4L, 1L, 3L))
  expect_equal(.build_time_index(c(202012L, 202102L), "year")$index, c(1L, 3L))
  expect_equal(.build_time_index(c(2000, 2010, 2020), "year")$n, 3L)
})

test_that("weeks are not split at New Year", {
  days <- seq(as.Date("2020-12-28"), by = "day", length.out = 14)
  ti <- .build_time_index(days, "week")
  expect_equal(ti$index, rep(1:2, each = 7))
  expect_equal(ti$keys, c(202053L, 202101L))
})

# -- exceedance ----------------------------------------------------------------

test_that("exceedance comes from the posterior, not from normality", {
  fit <- st_fake()
  truth <- function(t) pgamma(t / exp(c(0, .2, .4, .6, .8, 1)), 3, 2, lower.tail = FALSE)
  fit$rr <- fit$rr[c(5, 2, 6, 1, 4, 3), ]           # keyed, not positional
  ex <- sus_mod_spacetime_exceedance(fit, c(0.5, 1, 3), verbose = FALSE)$exceedance
  o <- c(5, 2, 6, 1, 4, 3)
  expect_equal(ex$p_gt_0_5, truth(0.5)[o], tolerance = 0.005)
  expect_equal(ex$p_gt_1, truth(1)[o], tolerance = 0.005)
  expect_equal(ex$p_gt_3, truth(3)[o], tolerance = 0.02)
})

test_that("normal fallback is centred on the limits, not on log(mean RR)", {
  fit <- st_fake()
  fit$rr_quantiles <- NULL
  fit$rr$rr_mean <- exp(0.1 + 0.5^2 / 2)
  fit$rr$rr_lower95 <- exp(0.1 - qnorm(.975) * 0.5)
  fit$rr$rr_upper95 <- exp(0.1 + qnorm(.975) * 0.5)
  ex <- sus_mod_spacetime_exceedance(fit, 1, verbose = FALSE)
  expect_equal(ex$exceedance$p_gt_1, rep(pnorm(0.2), 6))
  expect_identical(ex$method, "normal")
})

test_that("ISO week 53 stays in its year; years do not become months", {
  fit <- st_fake()
  fit$time_unit <- "week"
  fit$time_keys <- c(202052L, 202053L, 202101L)
  ex <- sus_mod_spacetime_exceedance(fit, 1, aggregate_time = "year", verbose = FALSE)
  expect_equal(ex$exceedance$rr_mean[ex$exceedance$time_period == "2020"],
               c(exp(mean(log(fit$rr$rr_mean[1:2]))), exp(mean(log(fit$rr$rr_mean[4:5])))))
  expect_error(sus_mod_spacetime_exceedance(st_fake(), 1, aggregate_time = "month",
                                            verbose = FALSE, lang = "en"), "yearly")
})

test_that("thresholds on a rate scale are flagged", {
  fit <- st_fake()
  fit$model_spec$obs_offset_ratio <- 0.0004
  expect_warning(sus_mod_spacetime_exceedance(fit, verbose = FALSE, lang = "en"),
                 "rate or count")
})

# -- predict -------------------------------------------------------------------

st_sd <- function(p) log(p$pred_upper95 / p$pred_lower95) / (2 * 1.96)

test_that("in-sample prediction adds the interaction of the right cell", {
  nd <- data.frame(code_muni = c("B", "A", "A"), time_idx = c(3, 1, 3), x = c(20, 10, 30))
  p <- sus_mod_spacetime_predict(st_fake(interaction = "I"), nd, verbose = FALSE)$predictions
  expect_equal(log(p$pred_mean),
               -1 + 0.1 * nd$x + c(-.3, .3, .3) + c(.4, .1, .4) + c(.6, .1, .3))
  # intercept and covariate errors cancel: covariance is used
  expect_equal(st_sd(p)^2, 0.04 + nd$x^2 * 1e-4 - 2 * nd$x * 0.0019 + 0.01)
})

test_that("forecast mean and variance follow the temporal model", {
  nd <- data.frame(code_muni = "A", time_idx = c(4, 6), x = 0)
  h <- c(1, 3)
  run <- function(...) {
    p <- sus_mod_spacetime_predict(st_fake(...), nd, verbose = FALSE)$predictions
    list(psi = log(p$pred_mean) + 1 - 0.3, v = st_sd(p)^2 - 0.04)
  }
  expect_equal(run("rw1"), list(psi = c(.4, .4), v = 0.01 + 0.05 * h))
  expect_equal(run("rw2"), list(psi = 0.4 + 0.2 * h,
                                v = 0.01 * ((1 + h)^2 + h^2) + 0.05 * c(1, 14)))
  expect_equal(run("ar1"), list(psi = 0.4 * 0.5^h,
                                v = 0.01 * 0.25^h + 0.05 * (1 - 0.25^h)))
  expect_equal(run("iid_time"), list(psi = c(0, 0), v = c(.05, .05)))
  # interaction: I returns to zero, II and IV carry the last value of the area
  expect_equal(run("rw1", "I"), list(psi = c(.4, .4), v = 0.01 + 0.05 * h + 0.1))
  expect_equal(run("rw1", "IV"), list(psi = c(.7, .7), v = 0.01 + 0.05 * h + 0.1 * h))
})

test_that("predict refuses or flags what it cannot compute", {
  fit <- st_fake()
  nd <- data.frame(code_muni = c("A", "Z"), time_idx = 1, x = 0)
  expect_warning(expect_warning(
    p <- sus_mod_spacetime_predict(fit, nd, verbose = FALSE, lang = "en"),
    "not found"), "NA prediction")
  expect_equal(is.na(p$predictions$pred_mean), c(FALSE, TRUE))
  expect_error(sus_mod_spacetime_predict(fit, nd[1, ], covariates_new = list(temp = 2),
                                         verbose = FALSE, lang = "en"), "not in the model")
  expect_error(sus_mod_spacetime_predict(fit, horizon = 2, covariates_new = list(x = 1:4),
                                         verbose = FALSE, lang = "en"), "length 1")
  fit$data_last_obs$x <- NULL
  expect_error(sus_mod_spacetime_predict(fit, horizon = 1, verbose = FALSE, lang = "en"),
               "No future values")
  b <- sus_mod_spacetime_predict(st_fake(family = "binomial"), nd[1, ], verbose = FALSE)
  expect_equal(b$predictions$pred_mean, plogis(-1 + 0.3 + 0.1))
})

test_that("horizon grid carries each municipality's own covariate", {
  p <- sus_mod_spacetime_predict(st_fake(), horizon = 2, verbose = FALSE)$predictions
  expect_equal(log(p$pred_mean), -1 + 0.4 + ifelse(p$code_muni == "A", 1 + 0.3, 2 - 0.3))
})

# -- INLA fits -----------------------------------------------------------------

test_that("fit uses the offset and equals INLA called directly, whatever the order", {
  need_inla()
  s <- st_sim(); d <- s$d
  perm <- c(13, 2, 25, 7, 19, 1, 22, 10, 4, 16, 8, 23, 5, 14, 20, 3, 11, 17, 24, 6, 12,
            18, 9, 21, 15)
  shuffled <- d[order(d$y, d$x), ]
  shuffled$code_muni <- substr(shuffled$code_muni, 1, 7)
  m <- st_fit(shuffled, s$A[perm, perm])
  g <- INLA::inla.matrix2graph(unname(s$A))
  pc <- list(prec = list(prior = "pc.prec", param = c(0.5, 0.01)))
  ref <- INLA::inla(
    y ~ x + f(a, model = "besag", graph = g, scale.model = TRUE, hyper = pc) +
      f(t, model = "rw1", scale.model = TRUE, hyper = pc),
    family = "poisson", data = d, E = pop,
    control.predictor = list(compute = TRUE, link = 1))
  r <- m$rr[st_pos(d, m$rr), ]
  expect_equal(r$rr_mean, ref$summary.fitted.values$mean, tolerance = 1e-3)
  expect_equal(m$fixed$mean, ref$summary.fixed$mean, tolerance = 1e-2)
  expect_gt(mean(exp(d$eta) > r$rr_lower95 & exp(d$eta) < r$rr_upper95), 0.88)
  expect_equal(m$fitted[st_pos(d, m$rr)], r$rr_mean * d$pop)
  # exceedances at the fitted threshold agree between the two functions
  ex <- sus_mod_spacetime_exceedance(m, 1, verbose = FALSE)$exceedance
  expect_equal(ex$p_gt_1, m$rr$p_exceed)
  # the approximate forecast agrees with refitting on NA future outcomes
  tr <- st_fit(d[d$t <= 6, ], s$A)
  p <- sus_mod_spacetime_predict(
    tr, data.frame(code_muni = d$code_muni, time_idx = d$t, x = d$x)[d$t > 6, ],
    verbose = FALSE)$predictions
  fu <- d; fu$y[fu$t > 6] <- NA
  e <- suppressWarnings(st_fit(fu, s$A))$rr
  e <- e[match(paste(p$code_muni, p$time_idx), paste(e$code_muni, e$time_idx)), ]
  expect_equal(log(p$pred_mean), (log(e$rr_lower95) + log(e$rr_upper95)) / 2,
               tolerance = 0.03)
  ratio <- log(p$pred_upper95 / p$pred_lower95) / log(e$rr_upper95 / e$rr_lower95)
  expect_true(all(ratio > 0.85 & ratio < 1.4))
})

test_that("missing cells, periods and covariates are unobserved, not zero", {
  need_inla()
  s <- st_sim(); d <- s$d
  full <- st_fit(d, s$A)
  d2 <- d[!(d$t == 4) & !(d$a == 3 & d$t == 6), ]
  d2$x[d2$a == 5 & d2$t == 2] <- NA
  w <- capture_warnings(m <- st_fit(d2, s$A, interaction_type = "I"))
  expect_match(w, "202012", all = FALSE)
  expect_match(w, "absent from", all = FALSE)
  expect_match(w, "missing covariate", all = FALSE)
  expect_equal(m$n_times, 8L)
  expect_equal(nrow(m$rr), nrow(d2))
  expect_equal(is.na(m$rr$rr_mean[st_pos(d2, m$rr)]), is.na(d2$x))
  # every cell keeps its own interaction and the other cells barely move
  expect_equal(nrow(m$interaction_re), 25L * 8L)
  i <- st_pos(d2, m$rr); j <- st_pos(d2, full$rr)
  expect_gt(cor(log(m$rr$rr_mean[i]), log(full$rr$rr_mean[j]), use = "complete"), 0.98)
})

test_that("interactions II-IV are constrained and match the true field", {
  need_inla()
  s <- st_sim(); d <- s$d
  del <- outer(as.numeric(scale(rep(1:5, 5))), as.numeric(scale(1:8))) * 0.4
  d$pop <- d$pop * 5
  d$y <- rpois(nrow(d), d$pop * exp(d$eta + del[cbind(d$a, d$t)]))
  for (type in c("II", "III", "IV")) {
    g <- st_fit(d, s$A, interaction_type = type)$interaction_re
    M <- matrix(g$gamma_mean[st_pos(d, g)], 25)
    expect_gt(cor(as.numeric(M), as.numeric(del)), 0.93)
    if (type != "III") expect_lt(max(abs(rowSums(M))), 1e-3)
    if (type != "II") expect_lt(max(abs(colSums(M))), 1e-3)
  }
})

test_that("ar1, iid_time, binomial and CPO run and are labelled correctly", {
  need_inla()
  s <- st_sim(); d <- s$d
  m <- st_fit(d, s$A, temporal_model = "ar1", compute_cpo = TRUE)
  expect_true(is.finite(m$forecast$temporal_rho))
  expect_length(m$cpo$pit, nrow(d))
  expect_equal(st_fit(d, s$A, temporal_model = "iid_time")$n_times, 8L)
  d$pop <- 50; p <- plogis(d$eta); d$y <- rbinom(nrow(d), 50, p)
  b <- st_fit(d, s$A, family = "binomial")
  expect_gt(cor(b$fitted[st_pos(d, b$rr)], p), 0.85)
  expect_lt(abs(mean(b$fitted) - mean(p)), 0.02)
  expect_true(all(is.na(b$rr$rr_mean)))
})

test_that("invalid input errors instead of being fitted", {
  need_inla()
  s <- st_sim(); d <- s$d
  expect_error(st_fit(rbind(d, d[1, ]), s$A), "repeat")
  bad <- d; bad$pop[2] <- 0
  expect_error(st_fit(bad, s$A), "positive")
  bad <- d; bad$date[2] <- NA
  expect_error(st_fit(bad, s$A), "missing code_muni")
  A <- s$A; rownames(A)[1] <- colnames(A)[1] <- "9999999"
  expect_error(st_fit(d, A), "not the same")
  expect_error(st_fit(d, s$A, family = "gaussian"), "gaussian")
})
