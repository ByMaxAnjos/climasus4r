panel_cc <- function(beta = 0.4, n = 730, m = 6, base = 0.3) {
  set.seed(42)
  d <- tidyr::expand_grid(date = as.Date("2018-01-01") + seq_len(n) - 1, code_muni = as.character(310000 + seq_len(m)))
  d$chuva <- stats::rgamma(nrow(d), 1)
  d$temp <- stats::rnorm(nrow(d))
  lag2 <- stats::ave(d$chuva, d$code_muni, FUN = function(z) c(NA, NA, utils::head(z, -2)))
  d$n_casos <- stats::rpois(nrow(d), base * exp(beta * ifelse(is.na(lag2), 0, lag2)) * (as.integer(d$code_muni) - 309999) / 3)
  d
}

test_that("panel estimates equal the Poisson model with one term per stratum", {
  d <- panel_cc()
  r <- expect_no_warning(suppressMessages(sus_mod_casecrossover(d, "n_casos", "chuva", covariates = "temp", lag = 2L, verbose = FALSE)))
  a <- r$data
  keep <- a$stratum_id %in% names(which(tapply(a$outcome_val, a$stratum_id, sum) > 0))
  g <- summary(stats::glm(outcome_val ~ exposure_val + temp + factor(stratum_id), stats::quasipoisson(), a[keep, ]))$coefficients
  expect_equal(r$or_table$estimate, g["exposure_val", 1], tolerance = 1e-5)
  expect_equal(log(r$or_table$or_hi / r$or_table$or) / stats::qnorm(.975), g["exposure_val", 2], tolerance = 1e-3)
  expect_equal(r$or_table$estimate, 0.4, tolerance = 0.1)
})

test_that("rare events in many municipalities run, and a single series is unchanged", {
  d <- panel_cc(m = 142, n = 4018 %/% 4, base = 0.0008, beta = 0.5)
  r <- suppressMessages(sus_mod_casecrossover(d, "n_casos", "chuva", lag = 2L, verbose = FALSE))
  expect_true(is.finite(r$or_table$or) && r$or_table$or_lo < r$or_table$or)
  one <- d[d$code_muni == "310142", ]
  r1 <- suppressMessages(sus_mod_casecrossover(one, "n_casos", "chuva", lag = 2L, verbose = FALSE))
  expect_s3_class(r1$model, "glm")
})

test_that("several rows per date without a municipality are reported", {
  d <- panel_cc(m = 2); names(d)[2] <- "grupo"
  expect_warning(suppressMessages(sus_mod_casecrossover(d, "n_casos", "chuva", verbose = FALSE)), "linhas por data")
})
