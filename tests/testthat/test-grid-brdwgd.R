# Offline tests: a tiny Parquet with the layout of the Zenodo files stands in for them
fake_brdwgd <- function(dir) {
  dates <- as.Date(c("2022-12-31", "2023-01-01", "2023-01-02", "2024-03-20"))
  for (v in c("Tmax", "Tmin", "pr")) {
    d <- expand.grid(code_muni = c(3106200, 3170206, 3550308), date = dates,
                     stat = c("mean", "max"))
    d$name <- paste0(v, "_3.2.3_", d$stat)
    base <- c(Tmax = 30, Tmin = 20, pr = 5)[[v]]
    d$value <- ifelse(d$stat == "mean", base, 999) + (d$code_muni == 3170206)
    con <- DBI::dbConnect(duckdb::duckdb())
    duckdb::duckdb_register(con, "d", d[c("code_muni", "date", "name", "value")])
    DBI::dbExecute(con, sprintf("COPY d TO '%s' (FORMAT PARQUET)",
                                file.path(dir, paste0(v, ".parquet"))))
    DBI::dbDisconnect(con, shutdown = TRUE)
  }
}

local_brdwgd <- function(env = parent.frame()) {
  src <- withr::local_tempdir(.local_envir = env)
  fake_brdwgd(src)
  testthat::local_mocked_bindings(
    .brdwgd_url = function(file_var) file.path(src, paste0(file_var, ".parquet")),
    .env = env
  )
  list(src = src, cache = withr::local_tempdir(.local_envir = env))
}

get_mg <- function(p, ...) {
  sus_grid_brdwgd(years = 2023, uf = "MG", cache_dir = p$cache, verbose = FALSE, ...)
}

test_that("returns one row per municipality and day with the mean statistic", {
  p <- local_brdwgd()
  r <- get_mg(p)
  expect_s3_class(r, "climasus_df")
  expect_named(r, c("code_muni", "date", "tair_max_c", "tair_min_c", "rainfall_mm"))
  expect_equal(nrow(r), 4L)  # 2 MG municipalities x 2 days; SP and 2022 are left out
  expect_setequal(r$code_muni, c("310620", "317020"))
  expect_equal(r$tair_max_c[r$code_muni == "310620"], c(30, 30))
  expect_equal(sus_meta(r, "stage"), "climate")
  expect_equal(sus_meta(r, "type"), "brdwgd")
})

test_that("tmean is the midpoint of tmax and tmin", {
  p <- local_brdwgd()
  r <- get_mg(p, vars = "tmean")
  expect_named(r, c("code_muni", "date", "tair_dry_bulb_c"))
  expect_equal(r$tair_dry_bulb_c[r$code_muni == "310620"], c(25, 25))
})

test_that("municipality codes with 6 or 7 digits select the same rows", {
  p <- local_brdwgd()
  a <- sus_grid_brdwgd(2023, vars = "pr", municipalities = "310620",
                       cache_dir = p$cache, verbose = FALSE)
  b <- sus_grid_brdwgd(2023, vars = "pr", municipalities = 3106200,
                       cache_dir = p$cache, verbose = FALSE)
  expect_equal(a$rainfall_mm, c(5, 5))
  expect_equal(a$code_muni, b$code_muni)
})

test_that("a second call is served from the cache", {
  p <- local_brdwgd()
  first <- get_mg(p)
  unlink(p$src, recursive = TRUE)
  expect_equal(get_mg(p)$tair_max_c, first$tair_max_c)
  expect_length(list.files(p$cache, "\\.part$", recursive = TRUE), 0L)
})

test_that("years outside the coverage fail and 2024 warns", {
  p <- local_brdwgd()
  expect_error(sus_grid_brdwgd(2025, uf = "MG", cache_dir = p$cache), "2024")
  expect_warning(
    sus_grid_brdwgd(2024, uf = "MG", vars = "pr", cache_dir = p$cache, verbose = FALSE),
    "20/03/2024"
  )
})

test_that("the result joins to health data with lags", {
  p <- local_brdwgd()
  health <- new_climasus_df(
    tibble::tibble(code_muni = "310620", date = as.Date("2023-01-02"), n_obitos = 3),
    list(system = "SIM", stage = "aggregate", type = "agg", history = character(0))
  )
  r <- sus_grid_join(health, get_mg(p), lag_days = 1, verbose = FALSE)
  expect_equal(r$tair_max_c_lag1, 30)
})
