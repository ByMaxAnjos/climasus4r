counts <- function(stage, ...) {
  d <- tibble::tibble(
    date = as.Date(c("2020-01-01", "2020-01-03", "2020-02-01")),
    codigo_municipio_residencia = "310620",
    n_internacoes = c(0L, 40L, 2L)
  )
  new_climasus_df(d, list(system = "SIH", stage = stage, type = "stand", backend = "tibble"))
}
agg <- function(df, ...) suppressMessages(sus_data_aggregate(df, ..., verbose = FALSE))

test_that("existing counts are summed, not recounted", {
  for (stage in c("stand", "aggregate")) for (b in c("arrow", "tibble")) {
    expect_warning(out <- agg(counts(stage), backend = b), "n_internacoes")
    expect_equal(out$n_internacoes, c(0L, 40L, 2L))
    expect_s3_class(out, "climasus_df")
    expect_equal(sus_meta(out, "stage"), "aggregate")
    out <- suppressWarnings(agg(counts(stage), time_unit = "month", backend = b))
    expect_equal(out$n_internacoes, c(40L, 2L))
  }
})

test_that("periods filled by complete_dates are 0", {
  for (b in c("arrow", "tibble")) {
    out <- suppressWarnings(agg(counts("stand"), complete_dates = TRUE, backend = b))
    expect_false(anyNA(out$n_internacoes))
    expect_equal(sum(out$n_internacoes), 42L)
    expect_equal(out$n_internacoes[out$date == as.Date("2020-01-02")], 0L)
  }
})

test_that("an explicit sum keeps its usual column name", {
  out <- agg(counts("stand"), fun = "sum", value_col = "n_internacoes")
  expect_equal(sum(out$sum_n_internacoes), 42L)
})
