# Axes of sus_data_plot_aggregate_ts() and shared axis helpers

ts_data <- function(unit = "month", col = "n_casos") {
  d <- tibble::tibble(date = seq(as.Date("2020-01-01"), as.Date("2025-12-01"), "month"))
  d[[col]] <- rep(c(0, 3, 40, 1200), 18)
  structure(d, class = c("climasus_df", class(d)),
            sus_meta = list(system = "SINAN", stage = "aggregate", temporal = list(unit = unit)))
}
ts_plot <- function(...) suppressWarnings(suppressMessages(
  sus_data_plot_aggregate_ts(..., verbose = FALSE)))
y_axis <- function(p) ggplot2::ggplot_build(p)$layout$panel_params[[1]]$y

test_that("the y title says what is counted and per which unit", {
  skip_if_not_installed("ggplot2")
  expect_identical(.ts_y_label("n_casos", "month", "pt"), "Casos por m\u00eas")
  expect_identical(.ts_y_label("n_deaths", "day", "en"), "Deaths per day")
  expect_identical(.ts_y_label("n_casos", "week", "es", log = TRUE), "Casos por semana\n(escala log)")
  expect_identical(.ts_y_label("n_casos", NULL, "pt"), "Casos")
  expect_identical(.ts_y_label("n_casos", "14 days", "pt"), "Casos")
  expect_identical(.ts_y_label("mean_temp", "month", "en"), "Mean Temp")
})

test_that("log axes have round labels and counts have no decimals", {
  skip_if_not_installed("ggplot2")
  for (type in c("epidemic", "seasonal")) {
    y <- y_axis(ts_plot(ts_data(), plot_type = type, log_transform = TRUE, smooth_method = "none"))
    lab <- y$get_labels()
    expect_true(all(lab[!is.na(lab)] %in% c("0", "1", "10", "100", "1.000")))
  }
  expect_true(all(.plot_count_breaks(c(0, 3)) %% 1 == 0))
  expect_identical(.plot_num("en")(1234), "1,234")
  expect_identical(.plot_num("pt")(1234), "1.234")
})

test_that("the subtitle gives the total of cases, not the number of rows", {
  skip_if_not_installed("ggplot2")
  expect_match(ts_plot(ts_data())$labels$subtitle, "Total: 22.374 casos | jan 2020 a dez 2025", fixed = TRUE)
})

test_that("the annual trend of a mean is not a sum", {
  skip_if_not_installed("ggplot2")
  p <- ts_plot(ts_data(col = "mean_temp"), value_col = "mean_temp", plot_type = "trend")
  expect_equal(unique(p$data$.annual_total), mean(c(0, 3, 40, 1200)))
})

test_that("all plot types draw, alone and together, in the three languages", {
  skip_if_not_installed("patchwork")
  types <- c("epidemic", "seasonal", "heatmap", "trend")
  grDevices::pdf(NULL); on.exit(grDevices::dev.off())
  for (lang in c("pt", "en", "es")) {
    expect_no_error(suppressWarnings(print(ts_plot(ts_data(), plot_type = types, lang = lang))))
  }
  for (type in types) expect_no_error(suppressWarnings(print(ts_plot(ts_data(), plot_type = type))))
})

test_that("strategy columns have readable labels", {
  expect_identical(.plot_var_label("rainfall_mm_sum_w14", "en"), "Rainfall (mm), 14-day total")
  expect_identical(.plot_var_label("lag7_rainfall_mm", "en"), "Rainfall (mm), 7 days before")
  expect_identical(.plot_var_label("rainfall_mm", "en"), "Rainfall (mm)")
})
