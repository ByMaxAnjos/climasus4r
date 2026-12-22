# =============================================================================
# Example workflow: air temperature and respiratory mortality in people aged
# 65 years and older, Sao Paulo city, Brazil, 2010-2019
# =============================================================================
library(climasus4r)

# -----------------------------------------------------------------------------
# 1. Health data: import, clean and standardise
# -----------------------------------------------------------------------------
health_df <- sus_data_import(
  uf       = "SP",
  year     = 2010:2019,
  system   = "SIM-DO",                  # mortality records (SIM)
  parallel = TRUE,
  workers  = 4
) |>
  sus_data_clean_encoding(lang = "en") |>      # repair encoding problems
  sus_data_standardize(lang = "en") |>         # harmonise names and labels
  sus_data_filter_cid(
    disease_group = "respiratory",             # ICD-10 chapter J
    lang          = "en"
  ) |>
  sus_data_create_variables(lang = "en") |>    # adds age_years, etc.
  sus_data_filter_demographics(
    age_range = c(65, Inf),                    # 65 years and older (no upper limit)
    lang      = "en"
  )

# State-wide deaths by municipality (used only for the incidence map; the rate
# uses the total resident population of each municipality as denominator)
health_sp <- sus_data_aggregate(health_df, time_unit = "day", lang="en")

# Panel A: deaths per 100,000 inhabitants, log-scaled bubble map
fig_A <- sus_data_plot_aggregate_map(
  health_sp,
  map_type      = "bubble",
  rate_per_100k = TRUE,
  log_scale     = TRUE,
  lang          = "en"
)

# Daily series for the municipality of Sao Paulo. complete_dates = TRUE adds the
# days without deaths (count = 0): a count model needs them, otherwise only
health_city <- health_df |>
  sus_data_filter_demographics(city = "Sao Paulo", lang = "en") |>
  sus_data_aggregate(time_unit = "day", complete_dates = TRUE, lang = "en")

# -----------------------------------------------------------------------------
# 2. Climate exposure: one representative station, then lagged exposures
# -----------------------------------------------------------------------------
# INMET station A701 (Mirante de Santana) is the reference station of the city
health_city <- sus_spatial_join(health_city, level = "munic")

clima_sp <- sus_climate_inmet(years = 2010:2019, station_code = "A701")
clima_sp_filled <- sus_climate_fill_inmet(clima_sp, target_var = "tair_dry_bulb_c")

# Daily mean air temperature at lags 0-21 days for each day. Days without a
# complete 21-day history (first weeks of 2010) are dropped by the model.
exposure_dl <- sus_climate_aggregate(
  health_data       = health_city,
  climate_data      = clima_sp_filled,
  climate_var       = "tair_dry_bulb_c",
  temporal_strategy = "distributed_lag",
  lag_days          = 21
)

# -----------------------------------------------------------------------------
# 3. Distributed lag non-linear model (DLNM)
# -----------------------------------------------------------------------------
# Quasi-Poisson GLM on the daily series, with:
#   - a cross-basis of natural splines for exposure (df = 4) and lag (df = 3);
#   - a natural spline of calendar time for trend and seasonality
#     (7 df per year, following Bhaskaran et al., 2013);
#   - RR = 1 at the minimum-mortality temperature (MMT).
fit_dlnm <- sus_mod_dlnm(
  df           = exposure_dl,
  lag_max      = 21,
  argvar       = list(fun = "ns", df = 4),   # exposure-response (U/J shape)
  arglag       = list(fun = "ns", df = 3),   # lag-response (smooth decay)
  dof_per_year = 7,                          # time-trend / seasonality control
  ref_value    = "mmt",                      # centre on minimum-mortality temperature
  family       = "quasipoisson",
  lang         = "en"
)

# Model checks: dispersion ratio and residual autocorrelation (Ljung-Box)
fit_dlnm$diagnostics
fit_dlnm$exposure_response     # cumulative RR at selected temperature percentiles

# -----------------------------------------------------------------------------
# 4. Model plots (screen size; the composite figure below rebuilds them at
#    print size)
# -----------------------------------------------------------------------------
fig_BC <- sus_mod_plot_dlnm(fit_dlnm, type = "overall", lang = "en")  # panels B, C
fig_D  <- sus_mod_plot_dlnm(fit_dlnm, type = "surface", lang = "en")  # 3-D surface (plotly)
fig_E  <- sus_mod_plot_dlnm(fit_dlnm, type = "contour",   lang = "en")  # lag-specific curves


# ---------------------------------------------------------------------------
# Composite figure (panels A-D) for publication (Nature style) ---------------
# ---------------------------------------------------------------------------
# A: incidence map | B: overall exposure-response
# C: lag-exposure-response 3-D surface | D: lag-response slice
#
# Why a separate build: the plots above use the default (screen) font size.
# On a print-size canvas the panels are rebuilt here with print-size fonts
# (Nature: 5-8 pt at final size).
library(patchwork)
library(ggplot2)
rlang::check_installed(c("webshot2", "htmlwidgets", "png", "ragg"))

fig_w_mm <- 230            # widened so titles/legends are not cut (Nature double column = 180 mm: scale down at submission)
fig_h_mm <- 175
base_pt  <- 8              # font size (pt) at final print size

c_map <- sus_data_plot_aggregate_map(
  health_sp, map_type = "choropleth", rate_per_100k = TRUE, log_scale = TRUE,
  lang = "en", base_size = base_pt
)
c_overall <- sus_mod_plot_dlnm(fit_dlnm, type = "overall", lang = "en", base_size = base_pt)
c_slice   <- sus_mod_plot_dlnm(fit_dlnm, type = "slice",   lang = "en", base_size = base_pt)

# 3-D surface (fig_D): plotly widget -> static PNG (headless Chrome) -> raster panel.
# The PNG is rendered with the SAME aspect ratio as its grid cell; otherwise the
# raster is stretched to fill the cell and the panel looks distorted.
surface_to_panel <- function(widget, cell_w_mm, cell_h_mm, px_per_mm = 10, zoom = 3,
                             font_px = 20, tick_px = 16) {
  w_px <- round(cell_w_mm * px_per_mm)
  h_px <- round(cell_h_mm * px_per_mm)
  # font sizes in css px: ~7 pt at print size when the widget is 10 px per mm
  ax <- list(tickfont = list(size = tick_px), titlefont = list(size = font_px))
  widget <- plotly::layout(
    widget,
    font   = list(size = font_px),
    margin = list(l = 0, r = 0, t = 0, b = 0),
    scene  = list(xaxis = ax, yaxis = ax, zaxis = ax,
                  camera = list(eye = list(x = 1.7, y = 1.7, z = 1.2)))  # zoom out: avoid cropping
  )
  html  <- tempfile(fileext = ".html")
  png_f <- tempfile(fileext = ".png")
  widget <- plotly::config(widget, displayModeBar = FALSE)   # hide hover toolbar
  htmlwidgets::saveWidget(widget, html, selfcontained = FALSE)
  webshot2::webshot(html, png_f, vwidth = w_px, vheight = h_px, zoom = zoom, delay = 2)
  img <- png::readPNG(png_f)
  patchwork::wrap_elements(full = grid::rasterGrob(img, interpolate = TRUE))
}

cell_w <- fig_w_mm / 2
cell_h <- fig_h_mm / 2
c_surface <- surface_to_panel(fig_D, cell_w, cell_h)

fig_composite <- (c_map | c_overall) / (c_surface | c_slice) +
  plot_layout(heights = c(1, 1)) +
  plot_annotation(tag_levels = "A") &
  # panel letters replace in-plot titles; put descriptions in the figure legend text
  theme(
    #plot.title        = element_blank(),
    #plot.subtitle     = element_blank(),
    #plot.caption      = element_blank(),
    legend.title      = element_text(size = base_pt),
    legend.text       = element_text(size = base_pt - 1),
    plot.tag          = element_text(face = "bold", size = 12),
    plot.tag.position = c(0, 1)
  )

grDevices::pdf("inst/paper/figures/figure_composite.pdf",
               width = fig_w_mm / 25.4, height = fig_h_mm / 25.4,
               useDingbats = FALSE)
print(fig_composite)
grDevices::dev.off()

ggsave("inst/paper/figures/figure_composite.tiff", fig_composite,
       width = fig_w_mm, height = fig_h_mm, units = "mm",
       dpi = 600, device = ragg::agg_tiff, compression = "lzw")

ggsave("inst/paper/figures/figure_composite.png", fig_composite,
       width = fig_w_mm, height = fig_h_mm, units = "mm",
       dpi = 300, device = ragg::agg_png)
