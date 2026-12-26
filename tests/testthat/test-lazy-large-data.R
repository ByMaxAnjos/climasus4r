skip_if_not_installed("arrow")

lazy <- function(d, stage = "stand", system = "SIH-RD") {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  arrow::write_parquet(d, file.path(dir, "a.parquet"))
  ds <- arrow::open_dataset(file.path(dir, "a.parquet"))
  attr(ds, "sus_meta") <- list(system = system, stage = stage, type = stage, backend = "arrow")
  class(ds) <- c("climasus_dataset", class(ds))
  ds
}

test_that("encoding is repaired on disk, keeping the data lazy", {
  bytes <- arrow::Array$create(list(
    charToRaw(enc2utf8("S\u00e3o")),
    as.raw(c(0x41, 0xE7, 0xE3, 0x6F)),             # latin1
    as.raw(c(0x53, 0x4F, 0x4C, 0x80, 0x41, 0x4F))  # CP850
  ), type = arrow::binary())
  d <- lazy(arrow::arrow_table(ok = c("a", "b", "c"), txt = bytes$View(arrow::string())), stage = "import")
  r <- sus_data_clean_encoding(d, verbose = FALSE)
  expect_false(is.data.frame(r) || inherits(r, "Table"))
  expect_equal(dplyr::collect(dplyr::select(r, txt))$txt, c("S\u00e3o", "A\u00e7\u00e3o", "SOL\u00c7AO"))
})

test_that("DATASUS age codes are decoded lazily, as in memory", {
  codes <- c("4025", "3011", "2005", "1003", "5101", "4", "4120", "9999")
  d <- lazy(data.frame(codigo_idade = codes, data_notificacao = as.Date("2020-01-01") + seq_along(codes)),
            system = "SINAN-DENGUE")
  r <- sus_data_create_variables(d, verbose = FALSE)
  expect_false(is.data.frame(r) || inherits(r, "Table"))
  expect_equal(dplyr::collect(r)$age_years, decode_datasus_age_vectorized(codes))
})

test_that("a lazy table is exported with its metadata and read back", {
  d <- lazy(data.frame(x = 1:3))
  f <- withr::local_tempfile(fileext = ".parquet")
  sus_data_export(dplyr::filter(d, x > 1), f, verbose = FALSE)
  r <- sus_data_read(f, verbose = FALSE)
  expect_equal(r$x, 2:3)
  expect_equal(sus_meta(r, "stage"), "stand")
})

test_that("time-series plots have one point per date, with the total", {
  a <- new_climasus_df(
    tibble::tibble(date = rep(as.Date("2020-01-01") + 0:29, each = 4), sexo = rep(c("F", "M"), 60), n_obitos = 1:120),
    list(system = "SIM", stage = "aggregate", type = "agg", backend = "tibble"))
  p <- sus_data_plot_aggregate_ts(a, smooth_method = "none", verbose = FALSE)
  expect_equal(nrow(p$data), 30L)
  expect_equal(sum(p$data$n_obitos), sum(1:120))
  p <- sus_data_plot_aggregate_ts(a, group_col = "sexo", smooth_method = "none", verbose = FALSE)
  expect_equal(nrow(p$data), 60L)
})

test_that("the geometry join matches dplyr's", {
  skip_if_not_installed("sf")
  m <- sf::st_sf(code_muni = c("1", "2"), nome = c("A", "B"), geom = sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(1, 2)), crs = 4674))
  d <- tibble::tibble(mun = c("2", "1", "2", "9"), n = 1:4)
  a <- .join_munic_geometry(d, m, "mun", "code_muni")
  b <- dplyr::inner_join(d, m, by = c(mun = "code_muni"))
  expect_equal(a$n, b$n)
  expect_equal(sf::st_as_text(a$geom), sf::st_as_text(b$geom))
  expect_equal(sf::st_bbox(a$geom), sf::st_bbox(b$geom))
})
