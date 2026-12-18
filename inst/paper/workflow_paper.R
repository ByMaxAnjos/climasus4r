# ---------------------------------------------------------------------------
# 1. Data preparation --------------------------------------------------------
# ---------------------------------------------------------------------------
health_clean <- sus_data_import(
   uf     = "SP",
   year   = 2010:2019,
   system = "SIM-DO",
  parallel= TRUE, workers = 4
 ) |>
 sus_data_clean_encoding(lang = "en") |>
 sus_data_standardize(lang= "en") |> 
 sus_data_filter_cid(disease_group = "respiratory", lang= "en") |>
 sus_data_create_variables(
   create_age_groups    = TRUE,
   age_breaks           = c(0, 5, 15, 60, Inf),
   create_calendar_vars  = TRUE,
   lang = "en"
 )

health_df <- health_clean |>
 # Restricts the cohort to children under 5, the age group of interest.
 sus_data_filter_demographics(age_range = c(0, 5), lang="en")|>
 sus_data_aggregate(
   time_unit = "week",
   lang = "en",
 )
# Municipality-highlighted heatmap of daily respiratory deaths (fig. 1).
fig_1 <- sus_data_plot_aggregate_ts(
 health_df,
 plot_type = c("trend"),
 log_transform = FALSE,
 lang="en", base_size = 18
)

# Bubble map of the 20 municipalities with the highest counts (fig. 2).
fig_2 <- sus_data_plot_aggregate_map(
 health_df,
 map_type     = "bubble",
rate_per_100k = TRUE,
log_scale = TRUE,
lang="en", base_size = 20
)

sp_daily <- health_clean |>
  #sus_data_filter_demographics(city = "São Paulo") |>
  sus_data_aggregate(time_unit = "day",
    group_by  = "residence_municipality_code") |> 
  sus_spatial_join(level = "munic")

clima_sp <- sus_climate_inmet(years = 2010:2019, uf = "SP", parallel = TRUE)
clima_sp_filled <- sus_climate_fill_inmet(clima_sp, target_var = "tair_dry_bulb_c", parallel = TRUE)

exposicao_dl <- sus_climate_aggregate(
  health_data       = sp_daily,
  climate_data      = clima_sp_filled,
  climate_var       = "tair_dry_bulb_c",
  temporal_strategy = "distributed_lag",
  lag_days          = 21
)

fit_dlnm <- sus_mod_dlnm(
  df      = exposicao_dl,
  lag_max = 21,
  argvar  = list(fun = "ns", df = 4),  # exposure-response spline (U/J shape)
  arglag  = list(fun = "ns", df = 3)   # lag-response spline (smooth decay)
)

fig_3 <- sus_mod_plot_dlnm(fit_dlnm, type = "overall", lang="en", base_size = 20)

# type = "surface" returns a plotly 3-D widget (interactive; not a ggplot).
fig_4 <- sus_mod_plot_dlnm(fit_dlnm, type = "surface", lang="en", base_size = 20)

fig_5 <- sus_mod_plot_dlnm(fit_dlnm, type = "slice", lang="en", base_size = 20)



# ---------------------------------------------------------------------------
# Composite figure (panels A-D) for publication (Nature style) ---------------
# ---------------------------------------------------------------------------
# A: incidence map | B: overall exposure-response
# C: lag-exposure-response 3-D surface | D: lag-response slice
#
# Why a separate build: fig_2..fig_5 above use base_size = 20 (tutorial/screen size).
# On a 180 mm wide canvas that makes the text enormous and squeezes the plots, so the
# panels are rebuilt here with print-size fonts (Nature: 5-8 pt at final size).
library(patchwork)
library(ggplot2)
rlang::check_installed(c("webshot2", "htmlwidgets", "png", "ragg"))

fig_w_mm <- 230            # widened so titles/legends are not cut (Nature double column = 180 mm: scale down at submission)
fig_h_mm <- 175
base_pt  <- 8              # font size (pt) at final print size

c_map <- sus_data_plot_aggregate_map(
  health_df, map_type = "bubble", rate_per_100k = TRUE, log_scale = TRUE,
  lang = "en", base_size = base_pt
)
c_overall <- sus_mod_plot_dlnm(fit_dlnm, type = "overall", lang = "en", base_size = base_pt)
c_slice   <- sus_mod_plot_dlnm(fit_dlnm, type = "slice",   lang = "en", base_size = base_pt)

# 3-D surface: plotly widget -> static PNG (headless Chrome) -> raster panel.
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
c_surface <- surface_to_panel(fig_4, cell_w, cell_h)

fig_composite <- (c_map | c_overall) / (c_surface | c_slice) +
  plot_layout(heights = c(1, 1)) +
  plot_annotation(tag_levels = "A") &
  # panel letters replace in-plot titles; put descriptions in the figure legend text
  theme(
    plot.title        = element_blank(),
    plot.subtitle     = element_blank(),
    plot.caption      = element_blank(),
    legend.title      = element_text(size = base_pt),
    legend.text       = element_text(size = base_pt - 1),
    plot.tag          = element_text(face = "bold", size = 12),
    plot.tag.position = c(0, 1)
  )

grDevices::pdf("figures/figure_composite.pdf",
               width = fig_w_mm / 25.4, height = fig_h_mm / 25.4,
               useDingbats = FALSE)
print(fig_composite)
grDevices::dev.off()

ggsave("figures/figure_composite.tiff", fig_composite,
       width = fig_w_mm, height = fig_h_mm, units = "mm",
       dpi = 600, device = ragg::agg_tiff, compression = "lzw")

ggsave("figures/figure_composite.png", fig_composite,
       width = fig_w_mm, height = fig_h_mm, units = "mm",
       dpi = 300, device = ragg::agg_png)
