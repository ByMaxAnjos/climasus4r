test_that("space-time plots date ISO weeks by their Monday", {
  days <- as.Date("2018-12-31") + 7 * (0:120) # Mondays, through a week 53
  keys <- as.integer(format(days, "%G%V"))
  info <- .st_time_info(list(time_keys = keys, time_unit = "week"))
  expect_equal(info$date(seq_along(keys)), days)
})

test_that("the Gini of the burden plot is the Gini index", {
  an <- c(50, 30, 15, 5)
  x <- list(meta = list(n_cities = 4, rank_by = "an"),
            concentration = data.frame(rank = 1:4, cumulative_pct = cumsum(an)))
  p <- .bplot_lorenz(x, "en", 12)
  label <- unlist(lapply(p$layers, function(l) as.character(l$aes_params$label)))
  gini <- sum(abs(outer(an, an, "-"))) / (2 * 4^2 * mean(an))
  expect_equal(unname(label), paste("Gini =", round(gini, 3)))
})

test_that("maps join 6-digit results to 7-digit polygons", {
  skip_if_not_installed("sf")
  skip_if_not_installed("spdep")
  skip_if_not_installed("SpatialEpi")
  grid <- sf::st_make_grid(sf::st_as_sfc(sf::st_bbox(
    c(xmin = -60, ymin = -12, xmax = -54, ymax = -6), crs = 4674)), n = c(6, 6))
  code7 <- as.character(1100010 + 10 * seq_len(36) + 5)
  mun <- sf::st_sf(code_muni = code7, geometry = grid)
  set.seed(4)
  d <- data.frame(code_muni = substr(code7, 1, 6), pop = 1e4)
  d$cases <- stats::rpois(36, rep(c(40, 10), each = 18))
  quiet <- function(x) suppressWarnings(suppressMessages(x))

  m <- quiet(sus_mod_spatial_moran(d, "cases", quiet(sus_mod_spatial_weights(mun, verbose = FALSE)),
                                   verbose = FALSE))
  p <- quiet(sus_mod_plot_spatial_moran(m, mun, type = "map"))
  expect_false(anyNA(p$data$quadrant))
  map <- sf::st_drop_geometry(p$data)
  expect_equal(as.character(map$quadrant),
               as.character(m$local$quadrant[match(map$code_muni, m$local$code_muni)]))

  s <- quiet(sus_mod_spatial_scan(d, cases = "cases", population = "pop",
                                  municipalities = mun, verbose = FALSE))
  q <- quiet(sus_mod_plot_spatial_scan(s, mun))
  expect_setequal(q$data$code_muni[q$data$cluster_id == 1],
                  substr(s$most_likely_cluster$location_ids, 1, 6))
})
