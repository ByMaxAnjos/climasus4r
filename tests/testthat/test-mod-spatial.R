# Statistical contracts of the sus_mod_spatial_* functions. Reference values are
# computed here from the definitions, not copied from a previous run.

sp_grid <- function(nx = 7, ny = 7, x0 = -50, y0 = -25, dx = 0.5, dy = 0.5) {
  bb <- sf::st_bbox(
    c(xmin = x0, ymin = y0, xmax = x0 + nx * dx, ymax = y0 + ny * dy),
    crs = sf::st_crs(4674)
  )
  sf::st_sf(
    code_muni = 3100007 + 10 * seq_len(nx * ny),
    geometry  = sf::st_make_grid(bb, n = c(nx, ny))
  )
}

sp_weights <- function(...) {
  suppressWarnings(sus_mod_spatial_weights(..., verbose = FALSE))
}

# A polygon far from the grid: a region without neighbours
sp_island <- function(g) {
  rbind(g, sf::st_sf(code_muni = 2600005,
                     geometry  = sf::st_geometry(sp_grid(1, 1, x0 = -32, y0 = -4))))
}

quiet <- function(x) suppressMessages(suppressWarnings(x))

skip_sp <- function() {
  skip_if_not_installed("sf")
  skip_if_not_installed("spdep")
}

# -- weights -------------------------------------------------------------------

test_that("weights follow contiguity, styles and region labels", {
  skip_sp()
  g <- sp_grid(3, 3)
  w <- sp_weights(g, return_matrix = TRUE)
  # 3 x 3 lattice, Queen: corners 3, edges 5, centre 8 neighbours
  expect_equal(spdep::card(w$nb), c(3, 5, 3, 5, 8, 5, 3, 5, 3), ignore_attr = TRUE)
  expect_equal(unname(rowSums(w$W)), rep(1, 9))
  expect_identical(rownames(w$W), as.character(g$code_muni))
  rook <- sp_weights(g, queen = FALSE)
  expect_equal(spdep::card(rook$nb), c(2, 3, 2, 3, 4, 3, 2, 3, 2), ignore_attr = TRUE)

  total <- function(style) sum(sp_weights(g, style = style, return_matrix = TRUE)$W)
  expect_equal(total("C"), 9)
  expect_equal(total("U"), 1)

  isl <- sp_weights(sp_island(g))
  expect_identical(isl$island_ids, "2600005")
  expect_error(sp_weights(sp_island(g), zero_policy = FALSE))
  expect_error(sp_weights(g[c(1, 1, 2), ], lang = "en"), "repeated")
})

test_that("rows are aligned to W by code, never silently by position", {
  skip_sp()
  g   <- sp_grid(3, 3)
  p   <- c(4, 9, 1, 7, 2, 8, 3, 6, 5)
  w   <- sp_weights(g[p, ])
  ids <- g$code_muni
  expect_equal(ids[.align_to_weights(ids, w, "en")], ids[p])
  # DATASUS 6-digit codes against 7-digit geobr codes
  expect_equal(.align_to_weights(ids %/% 10, w, "en"), p)
  expect_error(.align_to_weights(replace(ids, 1, 9999999), w, "en"), "Cannot align")
  expect_error(.align_to_weights(replace(ids, 1, ids[2]), w, "en"), "Cannot align")
  no_code <- sp_weights(g["geometry"])
  expect_message(.align_to_weights(ids, no_code, "en"), "POSITION")
  expect_message(.align_to_weights(NULL, w, "en"), "POSITION")
})

# -- Moran ---------------------------------------------------------------------

test_that("Moran matches its definition and ignores row order", {
  skip_sp()
  g <- sp_grid()
  n <- nrow(g)
  set.seed(1)
  d <- data.frame(code_muni = g$code_muni, y = rep(1:7, 7) + stats::rnorm(n))
  w <- sp_weights(g, return_matrix = TRUE)
  set.seed(2)
  a <- sus_mod_spatial_moran(d, "y", w, permutations = 199, verbose = FALSE)

  z <- d$y - mean(d$y)
  expect_equal(a$global$I, n / sum(w$W) * sum(z * (w$W %*% z)) / sum(z^2))
  expect_equal(a$local$Ii, as.numeric(z * (w$W %*% z)) / (sum(z^2) / n))
  sig <- a$local$quadrant != "NS"
  expect_true(any(sig))
  lab <- paste0(ifelse(z > 0, "H", "L"), ifelse(as.numeric(w$W %*% z) > 0, "H", "L"))
  expect_identical(as.character(a$local$quadrant)[sig], lab[sig])

  p <- sample(n)
  set.seed(2)
  b <- sus_mod_spatial_moran(d[p, ], "y", w, permutations = 199, verbose = FALSE)
  expect_equal(b$global, a$global)
  expect_equal(b$local$code_muni, d$code_muni[p])
  expect_equal(b$local[order(p), ], a$local, ignore_attr = TRUE)

  # Shuffling the polygons only changes the Monte Carlo noise of the p-values
  s <- sus_mod_spatial_moran(d, "y", sp_weights(g[p, ]), permutations = 199,
                             verbose = FALSE)
  expect_equal(s$global$I, a$global$I)
  expect_equal(s$local$Ii, a$local$Ii)
})

test_that("Moran does not classify imputed units nor reset the session RNG", {
  skip_sp()
  g <- sp_grid()
  w <- sp_weights(g)
  set.seed(3)
  d <- data.frame(code_muni = g$code_muni, y = rep(1:7, 7) + stats::rnorm(49, sd = .1))
  d$y[28] <- NA
  expect_message(
    r <- sus_mod_spatial_moran(d, "y", w, permutations = 99, adjust_p = "none",
                               lang = "en", verbose = FALSE),
    "1 NA value"
  )
  expect_true(is.na(r$local$p_raw[28]))
  expect_identical(as.character(r$local$quadrant[28]), "NS")

  after <- function(seed) {
    set.seed(seed)
    quiet(sus_mod_spatial_moran(d, "y", w, permutations = 99, verbose = FALSE))
    stats::runif(1)
  }
  expect_false(after(1) == after(2))

  d$y <- 5
  expect_error(sus_mod_spatial_moran(d, "y", w, lang = "en", verbose = FALSE), "constant")
  d$y <- factor(rep(c("10", "9"), length.out = 49))
  expect_error(sus_mod_spatial_moran(d, "y", w, lang = "en", verbose = FALSE), "numeric")
})

# -- regression ----------------------------------------------------------------

test_that("spatial regression ignores row order and returns df order", {
  skip_sp()
  skip_if_not_installed("spatialreg")
  g <- sp_grid()
  n <- nrow(g)
  w <- sp_weights(g, return_matrix = TRUE)
  set.seed(4)
  x <- stats::rnorm(n)
  y <- as.numeric(solve(diag(n) - 0.6 * w$W, 1 + 2 * x + stats::rnorm(n, sd = 0.2)))
  d <- data.frame(code_muni = g$code_muni, y = y, x = x)
  a <- sus_mod_spatial_reg(d, y ~ x, w, verbose = FALSE)
  expect_equal(a$rho, 0.6, tolerance = 0.1)
  expect_equal(a$coefficients$estimate[2], 2, tolerance = 0.05)
  expect_identical(a$impacts$term, "x")

  p <- sample(n)
  b <- sus_mod_spatial_reg(d[p, ], y ~ x, sp_weights(g[sample(n), ]), verbose = FALSE)
  expect_equal(b$rho, a$rho, tolerance = 1e-4)
  expect_equal(b$impacts, a$impacts, tolerance = 1e-3)
  expect_equal(b$residuals, a$residuals[p], tolerance = 1e-3)
  expect_equal(a$fitted + a$residuals, d$y)

  # NA row: dropped from data and W, everything else still computed
  d$x[5] <- NA
  expect_message(
    r <- sus_mod_spatial_reg(d, y ~ x, w, lang = "en", verbose = FALSE), "1 row"
  )
  expect_identical(which(is.na(r$fitted)), 5L)
  expect_length(r$residuals, n)
  expect_false(is.null(r$impacts))
  expect_false(is.na(r$moran_residuals$p_value))

  expect_error(sus_mod_spatial_reg(d, y ~ x + offset(x), w, verbose = FALSE), "offset")
  expect_error(sus_mod_spatial_reg(d[-1, ], y ~ x, w, lang = "en", verbose = FALSE),
               "48 rows")
})

test_that("impacts follow (I - rho W)^-1 for every style and with islands", {
  skip_sp()
  skip_if_not_installed("spatialreg")
  g <- sp_island(sp_grid())
  n <- nrow(g)
  set.seed(5)
  d <- data.frame(code_muni = g$code_muni, x = stats::rnorm(n))
  d$y <- d$x + c(rep(1:7, 7) / 2, 0) + stats::rnorm(n)
  for (style in c("W", "B")) for (model in c("lag", "durbin")) {
    w  <- sp_weights(g, style = style, return_matrix = TRUE)
    r  <- quiet(sus_mod_spatial_reg(d, y ~ x, w, model = model, verbose = FALSE))
    cf <- stats::setNames(r$coefficients$estimate, r$coefficients$term)
    th <- if (model == "durbin") cf[["lag.x"]] else 0
    S  <- solve(diag(n) - r$rho * w$W, cf[["x"]] * diag(n) + th * w$W)
    expect_equal(
      unlist(r$impacts[1, c("direct", "indirect", "total")], use.names = FALSE),
      c(mean(diag(S)), mean(rowSums(S)) - mean(diag(S)), mean(rowSums(S))),
      tolerance = 1e-6, info = paste(style, model)
    )
  }
})

# -- scan ----------------------------------------------------------------------

sp_scan <- function(d, g, ..., n_simulations = 19) {
  sus_mod_spatial_scan(d, "cases", "pop", g, ..., n_simulations = n_simulations,
                       lang = "en", verbose = FALSE)
}

test_that("scan log-LR, expected and RR match Kulldorff's definitions", {
  skip_sp()
  skip_if_not_installed("SpatialEpi")
  g <- sp_grid()
  n <- nrow(g)
  set.seed(6)
  d <- data.frame(code_muni = g$code_muni, pop = round(stats::runif(n, 5e3, 5e4)))
  hot <- c(24, 25, 26, 18, 32)
  d$cases <- stats::rpois(n, d$pop * ifelse(seq_len(n) %in% hot, 6e-3, 2e-3))
  d$exp3  <- d$pop * 6e-3 * stats::runif(n, 0.9, 1.1)
  C <- sum(d$cases)

  set.seed(1)
  p <- sp_scan(d, g, expected = "exp3")
  m <- p$most_likely_cluster
  expect_setequal(m$location_ids, as.character(d$code_muni[hot]))
  i  <- d$code_muni %in% m$location_ids
  cz <- sum(d$cases[i])
  ez <- sum(d$exp3[i]) * C / sum(d$exp3)
  expect_equal(m$observed, cz)
  expect_equal(m$expected, ez, tolerance = 1e-6)
  # An external standard with 3x the rate must not turn an excess into RR < 1
  expect_equal(m$RR, cz / ez, tolerance = 1e-6)
  expect_equal(m$log_lik, cz * log(cz / ez) + (C - cz) * log((C - cz) / (C - ez)),
               tolerance = 1e-6)
  expect_equal(sum(p$data$expected), C, tolerance = 1e-6)
  expect_equal(m$p_value, 1 / 20)

  # Row order, 6-digit codes and clashing polygon columns change nothing
  s  <- sample(n)
  g2 <- g[sample(n), ]
  g2$pop <- 1
  d2 <- transform(d[s, ], code_muni = code_muni %/% 10)
  set.seed(1)
  expect_equal(sp_scan(d2, g2, expected = "exp3")$most_likely_cluster, m)
})

test_that("scan windows are circles on the ground, not in degrees", {
  skip_sp()
  skip_if_not_installed("SpatialEpi")
  # At 33 S one degree of longitude (93 km) is closer than 0.9 of latitude (100 km)
  g <- sp_grid(5, 5, y0 = -35.25, dx = 1, dy = 0.9)
  d <- data.frame(code_muni = g$code_muni, pop = 1e5, cases = 100)
  d$cases[12:14] <- 200
  m <- sp_scan(d, g)$most_likely_cluster
  expect_setequal(m$location_ids, as.character(d$code_muni[12:14]))
})

test_that("scan reports lost data and rejects invalid input", {
  skip_sp()
  skip_if_not_installed("SpatialEpi")
  g <- sp_grid(5, 5)
  d <- data.frame(code_muni = g$code_muni, pop = 1e4, cases = 10)
  d$cases[13] <- 60
  extra <- rbind(d, data.frame(code_muni = 1100015, pop = 1e4, cases = 77))
  expect_message(sp_scan(extra, g), "77 case")
  expect_message(sp_scan(d[-1, ], g), "missing is not zero")
  expect_error(sp_scan(rbind(d, d[1, ]), g), "repeated")
  expect_error(sp_scan(transform(d, pop = replace(pop, 2, 0)), g), "invalid values")
  expect_error(sp_scan(transform(d, pop = replace(pop, 2, NA)), g), "invalid values")
  expect_error(sp_scan(transform(d, cases = 0), g), "invalid values")
})

# -- Bayesian models -----------------------------------------------------------

sp_bayes_data <- function(g) {
  n <- nrow(g)
  set.seed(7)
  d <- data.frame(code_muni = g$code_muni, E = stats::runif(n, 50, 200),
                  delta_t = stats::rnorm(n))
  d$rr <- exp(0.3 * d$delta_t + as.numeric(scale(seq_len(n) %% 7)) * 0.3)
  d$y  <- stats::rpois(n, d$E * d$rr)
  d
}

test_that("CARBayes models keep every coefficient and align areas by code", {
  skip_sp()
  skip_if_not_installed("CARBayes")
  g <- sp_grid()
  d <- sp_bayes_data(g)
  s <- sample(nrow(d))
  for (model in c("bym", "leroux", "independent")) {
    r <- quiet(sus_mod_spatial_bayes(
      d[s, ], "y", sp_weights(g[rev(s), ]), covariates = "delta_t", offset = "E",
      model = model, n_iter = 6000, burnin = 2000, thin = 5, verbose = FALSE
    ))
    # "delta_t" used to be dropped as if it were a variance parameter
    expect_identical(r$fixed$term, c("(Intercept)", "delta_t"), info = model)
    expect_equal(r$fixed$mean[2], 0.3, tolerance = 0.35, info = model)
    expect_false(anyNA(r$fixed$sd))
    expect_equal(r$rr$code_muni, d$code_muni)
    expect_gt(stats::cor(r$rr$rr_mean, d$rr), 0.95)
    expect_equal(r$fitted / d$E, r$rr$rr_mean, tolerance = 0.01)
    expect_true(all(c("n_effective", "geweke_z") %in% names(r$convergence)))
  }
})

test_that("Bayesian models handle NA, islands and families explicitly", {
  skip_sp()
  skip_if_not_installed("CARBayes")
  g <- sp_grid()
  w <- sp_weights(g)
  d <- sp_bayes_data(g)
  fit <- function(d, ..., w. = w, offset = "E", model = "leroux") {
    sus_mod_spatial_bayes(d, "y", w., offset = offset, model = model, n_iter = 1000,
                          burnin = 500, thin = 1, lang = "en", verbose = FALSE, ...)
  }
  dn <- d
  dn$y[10] <- NA
  expect_no_warning(r <- suppressMessages(fit(dn)))
  expect_equal(r$rr$code_muni, d$code_muni)
  expect_true(is.finite(r$rr$rr_mean[10]))
  expect_gt(stats::cor(r$rr$rr_mean[-10], d$rr[-10]), 0.9)

  # The internal seed must not reset the session RNG
  set.seed(1)
  quiet(fit(d))
  u1 <- stats::runif(1)
  set.seed(1)
  expect_equal(u1, stats::runif(1))

  dc <- d
  dc$delta_t[3] <- NA
  expect_error(fit(dc, covariates = "delta_t"), "delta_t")
  expect_error(fit(transform(d, E = replace(E, 2, 0))), "must be numeric, > 0")
  expect_message(fit(d, offset = NULL), "NOT a relative risk")
  expect_message(fit(d), "convergence")
  expect_error(fit(d, family = "binomial", offset = NULL), "0/1")
  expect_error(fit(d, family = "gaussian"), "only applies")
  expect_error(fit(d, family = "gaussian", offset = NULL, model = "bym"), "gaussian")

  gi <- sp_island(g)
  di <- rbind(d, transform(d[1, ], code_muni = 2600005))
  expect_error(fit(di, w. = sp_weights(gi)), "2600005")
  expect_equal(nrow(quiet(fit(di, w. = sp_weights(gi), model = "independent"))$rr), 50)

  d$y <- stats::rbinom(49, 1, 0.4)
  b <- quiet(fit(d, family = "binomial", offset = NULL))
  expect_true(all(b$fitted > 0 & b$fitted < 1))
})

test_that("BYM2 aligns areas, keeps NA areas in the graph and accepts islands", {
  skip_sp()
  skip_if_not_installed("INLA")
  skip_on_cran()
  g <- sp_island(sp_grid())
  d <- sp_bayes_data(g)
  y10 <- d$y[10]
  d$y[10] <- NA
  s <- sample(nrow(d))
  r <- quiet(sus_mod_spatial_bayes(
    d[s, ], "y", sp_weights(g[rev(s), ]), covariates = "delta_t", offset = "E",
    model = "bym2", verbose = FALSE
  ))
  o <- order(d$code_muni)
  expect_equal(r$rr$code_muni, d$code_muni[o])
  expect_gt(stats::cor(r$rr$rr_mean, d$rr[o]), 0.95)
  expect_equal(r$fixed$mean[2], 0.3, tolerance = 0.25)
  expect_identical(r$hyper$term, c("Precision", "Phi"))
  i <- match(d$code_muni[10], r$rr$code_muni)
  expect_true(r$rr$rr_lower95[i] < y10 / d$E[10] && y10 / d$E[10] < r$rr$rr_upper95[i])

  d$delta_t[1] <- NA
  expect_error(sus_mod_spatial_bayes(d, "y", sp_weights(g), covariates = "delta_t",
                                     offset = "E", model = "bym2", verbose = FALSE),
               "delta_t")
})

test_that("local Moran p-values are permutation ranks, valid for skewed data", {
  skip_if_not_installed("spdep")
  g <- sf::st_make_grid(sf::st_as_sfc(sf::st_bbox(
    c(xmin = -60, ymin = -12, xmax = -54, ymax = -6), crs = 4674)), n = c(10, 10))
  mun <- sf::st_sf(code_muni = as.character(1100015 + 10 * seq_len(100)), geometry = g)
  quiet <- function(x) suppressWarnings(suppressMessages(x))
  W <- quiet(sus_mod_spatial_weights(mun, verbose = FALSE))
  local <- function(y) quiet(sus_mod_spatial_moran(
    data.frame(code_muni = mun$code_muni, y = y), "y", W, verbose = FALSE))$local

  set.seed(31)
  maps <- replicate(25, any(local(stats::rlnorm(100, 0, 1.5))$quadrant != "NS"))
  expect_lte(sum(maps), 5)

  # a real cluster is still found
  xy <- quiet(sf::st_coordinates(sf::st_centroid(g)))
  inside <- xy[, 1] < -57.5 & xy[, 2] < -9.5
  r <- local(stats::rlnorm(100, ifelse(inside, 2, 0), 0.4))
  expect_gt(mean(r$quadrant[inside] == "HH"), 0.4)
  expect_lt(mean(r$quadrant[!inside] == "HH"), 0.1)
})
