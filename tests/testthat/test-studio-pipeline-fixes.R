test_that("gap filling keeps stations it cannot impute", {
  skip_if_not_installed("xgboost")
  df <- tibble::tibble(
    date = rep(seq(as.POSIXct("2022-01-01", tz = "UTC"), by = "hour", length.out = 200), 2),
    station_code = rep(c("A", "B"), each = 200),
    tair_dry_bulb_c = 20 + sin(seq_len(400))
  )
  df$tair_dry_bulb_c[201:350] <- NA # B: 75% missing, above quality_threshold
  df$tair_dry_bulb_c[5] <- NA
  out <- sus_climate_fill_inmet(df, target_var = "tair_dry_bulb_c", verbose = FALSE)
  expect_equal(nrow(out), 400)
  expect_equal(sum(is.na(out$tair_dry_bulb_c[out$station_code == "B"])), 150)
})

test_that("cold and heat waves with no events return typed empty tables", {
  daily <- data.frame(station_code = "A", date_day = as.Date("2022-01-01") + 0:9,
                      cw_who = FALSE, hw_who = FALSE)
  for (ev in list(climasus4r:::.cw_extract_events(daily, "WHO"),
                  climasus4r:::.hw_extract_events(daily, "WHO"))) {
    expect_equal(nrow(ev), 0)
    expect_true(all(c("station_code", "method", "start_date") %in% names(ev)))
  }
})

test_that("ts quality reports missing columns and accepts the aggregated municipality name", {
  df <- data.frame(codigo_municipio_residencia = "3550308",
                   date = as.Date("2022-01-01") + 0:59, n_obitos = 1:60)
  expect_equal(nrow(sus_data_ts_quality(df, verbose = FALSE)$flags), 1)
  expect_error(sus_data_ts_quality(data.frame(x = 1), verbose = FALSE), "code_muni")
})

test_that("INPE yearly file is filtered by month, state and reference schema", {
  dir <- withr::local_tempdir()
  raw <- file.path(dir, "raw")
  dir.create(raw)
  csv <- file.path(raw, "focos_br_ref_2022.csv")
  writeLines(c("lat,lon,data_pas,estado,bioma",
               " -23.5 , -46.6 ,2022-01-31 23:50:00,SÃO PAULO,Mata Atlântica",
               " -23.5 , -46.6 ,2022-02-01 00:10:00,SÃO PAULO,Mata Atlântica",
               " -3.0 , -60.0 ,2022-01-10 12:00:00,AMAZONAS,Amazônia"), csv)
  withr::with_dir(raw, utils::zip("focos_br_ref_2022.zip", basename(csv), flags = "-q"))
  out <- climasus4r:::.fires_fetch_inpe("2022-01-01", "2022-01-31", "SP", "Mata Atlantica", dir)
  expect_equal(nrow(out), 1)
  expect_equal(out$lat, -23.5)
})

test_that("stations mostly missing the joined variable are not matched", {
  df <- data.frame(station_code = rep(c("A", "B"), each = 10), t = c(1:10, rep(NA, 8), 1:2))
  expect_equal(unique(climasus4r:::.usable_stations(df, "t")$station_code), "A")
  expect_equal(nrow(climasus4r:::.usable_stations(df[11:20, ], "t")), 10)
})

test_that("temperature methods refuse data without air temperature", {
  df <- data.frame(date = as.Date("2022-01-01"), station_code = "A", utci_c = 1)
  expect_error(climasus4r:::.cw_validate(df, "WHO", "en"), "keep_source_vars")
  expect_error(climasus4r:::.hw_validate(df, "WHO", "en"), "keep_source_vars")
})

test_that("a station is left out only when every joined variable is missing", {
  df <- data.frame(station_code = rep(c("A", "B", "C"), each = 10),
                   t = c(1:10, rep(NA, 10), rep(NA, 10)),
                   r = c(rep(NA, 10), 1:10, rep(NA, 10)))
  expect_setequal(climasus4r:::.usable_stations(df, c("t", "r"))$station_code, c("A", "B"))
})

test_that("station metadata join keeps one land row per station", {
  meta <- data.frame(station_code = c("A", "A"), zona_climatica = c("Massa d'\u00e1gua", "Equatorial"))
  expect_equal(climasus4r:::.one_row_per_station(meta)$zona_climatica, "Equatorial")
})

test_that("a fire file downloaded before the month ended is not complete", {
  f <- withr::local_tempfile(lines = "x")
  Sys.setFileTime(f, as.POSIXct("2022-12-27 12:00"))
  expect_false(climasus4r:::.fires_complete(f, "2022-12-31"))
  expect_true(climasus4r:::.fires_complete(f, "2022-11-30"))
})

test_that("air temperature is required when it is joined", {
  df <- data.frame(station_code = rep(c("A", "B"), each = 10),
                   tair_dry_bulb_c = c(1:10, rep(NA, 10)), rainfall_mm = 1:20)
  out <- climasus4r:::.usable_stations(df, c("tair_dry_bulb_c", "rainfall_mm"))
  expect_equal(unique(out$station_code), "A")
})
