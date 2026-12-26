sih <- function(system = "SIH-RD") {
  d <- tibble::tibble(
    data_internacao = as.Date(c("2008-01-01", "2008-01-01", "2015-03-01", "2015-03-01", "2014-12-20", NA, "2015-04-01")),
    data_saida = data_internacao + 3,
    data_nascimento = as.Date(c(rep("1960-01-01", 6), "2015-05-01")),
    identificador_aih = c("Longa permanencia", "5", "Principal", "1", "Principal", "Principal", "Principal"),
    codigo_municipio_residencia = c(rep("310620", 6), "310000"),
    valor = 10
  )
  new_climasus_df(d, list(system = system, stage = "stand", type = "stand", backend = "tibble",
                          requested = .requested_months(2015)))
}
run <- function(...) {
  w <- character()
  out <- withCallingHandlers(
    suppressMessages(sus_data_aggregate(..., time_unit = "month", verbose = FALSE)),
    warning = function(x) { w <<- c(w, conditionMessage(x)); invokeRestart("muffleWarning") })
  list(out = out, w = w)
}

test_that("long-stay bills and other periods are not counted, and this is reported", {
  for (b in c("arrow", "tibble")) {
    r <- run(sih(), backend = b)
    expect_equal(sum(r$out$n_internacoes), 3)
    expect_true(all(r$out$date >= as.Date("2015-01-01")))
    expect_match(r$w, "2 (28,6%) registros s\u00e3o cobran\u00e7as", fixed = TRUE, all = FALSE)
    expect_match(r$w, "1 (14,3%) registros t\u00eam data fora", fixed = TRUE, all = FALSE)
    expect_match(r$w, "11/2015, 12/2015", all = FALSE)
    expect_match(sus_meta(r$out, "history"), "continuation", all = FALSE)
  }
})

test_that("the previous behaviour is available, and sums keep every bill", {
  expect_equal(sum(run(sih(), period = "all", count_continuations = TRUE)$out$n_internacoes), 6)
  expect_equal(sum(run(sih(), fun = "sum", value_col = "valor", period = "all")$out$sum_valor), 60)
  expect_equal(sum(run(sih(), period = c("2014-12-01", "2015-03-31"))$out$n_internacoes), 3)
})

test_that("sus_data_check() finds each problem and changes nothing", {
  for (d in list(sih(), sus_as_arrow(sih()))) {
    if (!is.data.frame(d)) attr(d, "sus_meta") <- attr(sih(), "sus_meta")
    k <- sus_data_check(d, lang = "en", verbose = FALSE)
    expect_equal(stats::setNames(k$n, k$status)[k$check == "Repeated bills of long stays (continuation AIH)"], c(corrected = 2))
    expect_equal(k$n[k$check == "Missing or unreadable date"], 1)
    expect_equal(k$n[k$check == "Birth after the event"], 1)
    expect_equal(k$n[k$check == "Unknown or invalid municipality"], 1)
  }
})

test_that("other systems are not affected by the SIH rules", {
  d <- tibble::tibble(data_obito = as.Date("2015-01-01") + 0:9, codigo_municipio_residencia = "310620")
  d <- new_climasus_df(d, list(system = "SIM-DO", stage = "stand", type = "stand", backend = "tibble", requested = .requested_months(2015)))
  r <- run(d)
  expect_equal(sum(r$out$n_obitos), 10)
  expect_length(r$w, 0)
})

test_that("a day far above its neighbours is reported", {
  a <- tibble::tibble(date = as.Date("2015-01-01") + 0:99, n_obitos = c(rep(10, 50), 900, rep(10, 49)))
  expect_warning(.warn_spikes(a, "day", "n_obitos", "pt"), "20/02/2015")
  a$n_obitos[51] <- 30
  expect_no_warning(.warn_spikes(a, "day", "n_obitos", "pt"))
})

test_that("AIH type labels follow the DATASUS dictionary", {
  tr <- .std_load_translations("SIH", "pt")$values$IDENT
  expect_equal(unname(tr[c("1", "3", "5")]), c("Principal", "Continuacao", "Longa permanencia"))
})
