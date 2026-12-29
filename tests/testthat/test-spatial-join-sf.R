test_that("sus_spatial_join returns sf only when asked, without warnings", {
  skip_if_not_installed("sf")
  local_mocked_bindings(get_spatial_munic_cache = function(...) sf::st_sf(
    code_muni = "3146107",
    geom = sf::st_as_sfc(sf::st_bbox(
      c(xmin = -44, ymin = -20.5, xmax = -43.5, ymax = -20), crs = 4674))
  ))
  d <- climasus4r:::new_climasus_df(
    data.frame(codigo_municipio_residencia = "314610", date = as.Date("2020-01-01")),
    list(system = "SINAN", stage = "stand"))
  join <- function(...) sus_spatial_join(d, use_cache = FALSE, verbose = FALSE, ...)

  expect_no_warning(plain <- join())
  expect_false(inherits(plain, "sf"))
  expect_no_warning(geo <- join(sf_object = TRUE))
  expect_s3_class(geo, c("sf", "climasus_df"), exact = FALSE)
  expect_true(sus_meta(geo, "spatial"))
  expect_equal(sus_meta(dplyr::filter(geo, !is.na(date)), "stage"), "spatial")
  expect_equal(nrow(sf::st_drop_geometry(geo)), 1)
})
