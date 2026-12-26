agg <- function(..., muni = c("310620", "313670", "313940"), requested = .requested_months(2020)) {
  d <- tibble::tibble(
    data_internacao = as.Date(c("2020-03-10", "2020-03-10", "2020-05-02")),
    codigo_municipio_residencia = c("310620", "310620", "313670"),
    sexo = c("F", "M", "F"), identificador_aih = "Principal", valor = 5)
  m <- list(system = "SIH-RD", stage = "stand", type = "stand", backend = "tibble")
  m$requested <- requested; m$municipalities <- muni
  suppressWarnings(suppressMessages(sus_data_aggregate(new_climasus_df(d, m), ..., complete_dates = TRUE, verbose = FALSE)))
}

test_that("zeros cover the whole period and municipalities without cases", {
  for (b in c("arrow", "tibble")) {
    r <- agg(backend = b)
    expect_equal(range(r$date), as.Date(c("2020-01-01", "2020-12-31")))
    expect_equal(nrow(r), 366 * 3)
    expect_equal(sum(r$n_internacoes), 3)
    expect_equal(sum(r$n_internacoes[r$codigo_municipio_residencia == "313940"]), 0)
    expect_false(anyNA(r))
    expect_equal(sus_meta(r, "stage"), "aggregate")
  }
})

test_that("other groups are crossed with every municipality, and time units work", {
  r <- agg(time_unit = "month", group_by = "sexo")
  expect_equal(nrow(r), 12 * 3 * 2)
  expect_equal(sum(r$n_internacoes), 3)
})

test_that("months that were not downloaded are not zero cases", {
  r <- agg(requested = setdiff(.requested_months(2020), 202007L))
  expect_false(any(format(r$date, "%m") == "07"))
  r <- agg(period = c("2020-02-01", "2020-06-30"))
  expect_equal(range(r$date), as.Date(c("2020-02-01", "2020-06-30")))
})

test_that("only counts are filled with zero", {
  r <- agg(fun = "sum", value_col = "valor")
  expect_equal(sum(!is.na(r$sum_valor)), 2)
})

test_that("without period or municipalities it says what is missing", {
  w <- character()
  d <- new_climasus_df(tibble::tibble(data_obito = as.Date(c("2020-01-05", "2020-01-08")), codigo_municipio_residencia = "310620"),
                       list(system = "SIM-DO", stage = "stand", type = "stand", backend = "tibble"))
  r <- withCallingHandlers(suppressMessages(sus_data_aggregate(d, complete_dates = TRUE, verbose = FALSE)),
                           warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  expect_equal(nrow(r), 4)
  expect_match(w, "pelo menos um caso", all = FALSE)
  expect_match(w, "primeira \u00e0 \u00faltima", all = FALSE)
})

test_that("the demographic filter records the municipalities of the study", {
  d <- new_climasus_df(tibble::tibble(data_internacao = as.Date("2020-01-05"), codigo_municipio_residencia = c("310620", "330455")),
                       list(system = "SIH-RD", stage = "stand", type = "stand", backend = "tibble"))
  for (b in c("arrow", "tibble")) {
    r <- suppressWarnings(suppressMessages(sus_data_filter_demographics(d, municipality_code = c("3106200", "3136702"), backend = b, verbose = FALSE)))
    expect_setequal(sus_meta(r)$municipalities, c("310620", "313670"))
  }
  expect_equal(.study_municipalities(c("310620", "330455"), "MG", NULL, tempdir(), "pt"), "310620")
})

test_that("a table with polygons is exported without them", {
  skip_if_not_installed("sf")
  d <- tibble::tibble(date = as.Date("2020-01-01") + 0:1, code_muni = "310620", n = 1:2)
  d$geom <- sf::st_sfc(sf::st_point(c(0, 0)), sf::st_point(c(0, 0)))
  d <- new_climasus_df(d, list(system = "SIH-RD", stage = "spatial", type = "munic", backend = "tibble"))
  f <- withr::local_tempfile(fileext = ".parquet")
  sus_data_export(d, f, verbose = FALSE)
  r <- sus_data_read(f, verbose = FALSE)
  expect_equal(names(r), c("date", "code_muni", "n"))
  expect_equal(sus_meta(r, "stage"), "spatial")
})

test_that("incomplete months outside the period are not reported", {
  w <- character()
  d <- new_climasus_df(tibble::tibble(data_internacao = as.Date("2015-03-05"), codigo_municipio_residencia = "310620", identificador_aih = "Principal"),
                       list(system = "SIH-RD", stage = "stand", type = "stand", backend = "tibble", requested = .requested_months(2015:2016)))
  withCallingHandlers(suppressMessages(sus_data_aggregate(d, period = c("2015-01-01", "2015-12-31"), verbose = FALSE)),
                      warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  expect_length(w, 0)
})
