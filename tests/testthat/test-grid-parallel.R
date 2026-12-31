# Shared behaviour of the sus_grid_*() downloaders: health data as
# `municipalities`, and validation of `parallel` / `workers`
test_that("grid functions validate `parallel` and `workers`", {
  for (f in list(sus_grid_chirps, sus_grid_fires, sus_grid_pdsi,
                 sus_grid_pollution_cams, sus_grid_pollution_merra2, sus_grid_prodes)) {
    expect_error(f(parallel = NA, lang = "en"), "parallel")
    expect_error(f(workers = 0, lang = "en"), "workers")
  }
})

test_that("a data.frame reaches the shared municipality helper", {
  skip_if_not_installed("sf")
  skip_if_not_installed("terra")
  skip_if_not_installed("exactextractr")
  local_mocked_bindings(.sus_grid_units = function(x, ...) stop("helper reached"))
  health <- data.frame(codigo_municipio_residencia = "110020")
  for (f in list(sus_grid_chirps, sus_grid_era5, sus_grid_fires, sus_grid_pdsi,
                 sus_grid_pollution_merra2, sus_grid_prodes, sus_grid_smvi)) {
    expect_error(f(municipalities = health, years = 2020), "helper reached")
  }
})
