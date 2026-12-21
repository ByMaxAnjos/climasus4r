mk_sinan <- function(vals) {
  new_climasus_df(
    tibble::tibble(classificacao_final = vals),
    list(system = "SINAN-DENGUE", stage = "stand", type = "stand", lang = "pt")
  )
}

test_that("sus_data_filter_classification drops discarded across codings", {
  x <- mk_sinan(c("Dengue", "Descartado", "Dengue grave", NA, "2", "5", "8", "Discarded"))
  r <- sus_data_filter_classification(x, verbose = FALSE)
  expect_s3_class(r, "climasus_df")
  expect_equal(nrow(r), 4L)                       # Dengue, Dengue grave, NA, "8"
  expect_equal(nrow(sus_data_filter_classification(x, mode = "confirmed_only", verbose = FALSE)), 2L)
  expect_equal(nrow(sus_data_filter_classification(x, keep = "Dengue", verbose = FALSE)), 1L)
})

test_that("sus_data_filter_classification errors without a classification column", {
  x <- new_climasus_df(tibble::tibble(a = 1), list(system = "SINAN-DENGUE", stage = "stand"))
  expect_error(sus_data_filter_classification(x, verbose = FALSE), "classifica")
})

test_that("sus_mod_dlnm ref_value = 'mmt' equals the two-step workflow", {
  skip_if_not_installed("dlnm")
  set.seed(1)
  n <- 900
  t0 <- 24 + 6 * sin(2 * pi * seq_len(n) / 365) + rnorm(n, 0, 2)
  lagm <- sapply(0:5, function(l) c(rep(NA, l), t0[seq_len(n - l)]))
  colnames(lagm) <- paste0("tair_dry_bulb_c_lag", 0:5)
  df <- dplyr::bind_cols(
    tibble::tibble(date = as.Date("2015-01-01") + seq_len(n) - 1L,
                   n_obitos = rpois(n, exp(2 + 0.02 * (t0 - 24)^2 / 4))),
    tibble::as_tibble(lagm)
  )
  cd <- new_climasus_df(df, list(system = "SIM-DO", stage = "climate",
                                 type = "distributed_lag", lang = "pt"))
  f1 <- sus_mod_dlnm(cd, outcome_col = "n_obitos", climate_col = "tair_dry_bulb_c",
                     ref_value = "mmt", verbose = FALSE)
  f2 <- sus_mod_dlnm(cd, outcome_col = "n_obitos", climate_col = "tair_dry_bulb_c",
                     ref_value = f1$meta$ref_value, verbose = FALSE)
  expect_equal(f1$pred$allRRfit, f2$pred$allRRfit)
  expect_equal(min(f1$pred$allRRfit), 1)
})

test_that("sus_data_import validates cache_max_age_days", {
  expect_error(sus_data_import(uf = "SP", year = 2020, system = "SIM-DO",
                               cache_max_age_days = -1), "cache_max_age_days")
  expect_true("cache_max_age_days" %in% names(formals(sus_data_import)))
})
