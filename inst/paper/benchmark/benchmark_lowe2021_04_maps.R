# ---------------------------------------------------------------------------
# Benchmark 3 -- step 4: maps comparing the authors' inputs (Lowe et al. 2021)
# with the inputs rebuilt by climasus4r, per microregion, 2001-2019.
# Rows: dengue incidence, Tmin, extreme-drought frequency (PDSI <= -4).
# Columns: Lowe et al. | climasus4r (shared colour scale per row) |
# Pearson r between the two monthly series of each microregion.
# Needs step 3 run once (panel_climasus4r.rds).
# ---------------------------------------------------------------------------
library(dplyr)
library(ggplot2)
library(sf)

out_dir <- "inst/paper/benchmark/data/lowe2021"
sf::sf_use_s2(FALSE)
micro <- readRDS(file.path(out_dir, "micro_558.rds")) |>
  sf::st_simplify(dTolerance = 0.02, preserveTopology = TRUE) |>
  dplyr::select(code_micro)
panel <- readRDS(file.path(out_dir, "panel_climasus4r.rds")) |>
  dplyr::filter(year > 2000)

safe_r <- function(x, y) {
  ok <- is.finite(x) & is.finite(y)
  if (sum(ok) < 3 || sd(x[ok]) == 0 || sd(y[ok]) == 0) NA_real_ else cor(x[ok], y[ok])
}
n_years <- dplyr::n_distinct(panel$year)

stats <- panel |>
  dplyr::summarise(
    # correlations first: later names (tmin_lowe) mask the raw columns
    r_inc     = safe_r(dengue_cases, cases_c4r),
    r_tmin    = safe_r(tmin_lowe, tmin),
    r_drought = safe_r(pdsi_lowe, pdsi),
    inc_lowe   = sum(dengue_cases) / mean(population) / n_years * 1e5,
    inc_c4r    = sum(cases_c4r)    / mean(population) / n_years * 1e5,
    tmin_lowe  = mean(tmin_lowe, na.rm = TRUE),
    tmin_c4r   = mean(tmin, na.rm = TRUE),
    drought_lowe = 100 * mean(pdsi_lowe <= -4, na.rm = TRUE),
    drought_c4r  = 100 * mean(pdsi <= -4, na.rm = TRUE),
    .by = micro_code
  )
stats[] <- lapply(stats, function(v) if (is.numeric(v)) replace(v, !is.finite(v), NA) else v)
map_df <- dplyr::inner_join(micro, stats, by = c("code_micro" = "micro_code"))

# palette: magnitude = one-hue orange ramp (shared by both sources in a row);
# agreement = one-hue blue ramp (shared by all rows); NA = neutral grey
orange <- c("#fde5d6", "#f6b08c", "#eb6834", "#b8461b", "#7a2c0f")
blue   <- c("#cde2fb", "#86b6ef", "#3987e5", "#1c5cab", "#0d366b")
na_col <- "#d9d8d4"

base_theme <- theme_void(base_size = 9) +
  theme(strip.text = element_text(face = "bold", size = 9, margin = margin(b = 3)),
        legend.position = "bottom", legend.title = element_text(size = 8),
        legend.text = element_text(size = 7), legend.key.height = unit(6, "pt"),
        legend.key.width = unit(38, "pt"),
        plot.title = element_text(size = 10, face = "bold", margin = margin(b = 4)),
        plot.margin = margin(2, 12, 2, 2))

pair_map <- function(lowe_col, c4r_col, title, legend, trans = "identity", labels = waiver()) {
  d <- dplyr::bind_rows(
    dplyr::transmute(map_df, source = "Lowe et al. (2021)", value = .data[[lowe_col]]),
    dplyr::transmute(map_df, source = "climasus4r", value = .data[[c4r_col]])
  ) |>
    dplyr::mutate(source = factor(source, c("Lowe et al. (2021)", "climasus4r")))
  ggplot(d) +
    geom_sf(aes(fill = value), colour = NA) +
    facet_wrap(~source) +
    scale_fill_gradientn(colours = orange, trans = trans, labels = labels,
                         na.value = na_col, name = legend,
                         guide = guide_colourbar(title.position = "top")) +
    labs(title = title) + base_theme
}

r_map <- function(col) {
  ggplot(map_df) +
    geom_sf(aes(fill = .data[[col]]), colour = NA) +
    scale_fill_gradientn(colours = blue, limits = c(0, 1), breaks = c(0, 0.5, 1), oob = scales::squish,
                         na.value = na_col, name = "Pearson r (monthly series)",
                         guide = guide_colourbar(title.position = "top")) +
    labs(title = sprintf("Agreement (median r = %.2f)", median(map_df[[col]], na.rm = TRUE))) +
    base_theme
}

rows <- list(
  pair_map("inc_lowe", "inc_c4r", "Dengue incidence, mean per year",
           "Cases per 100,000 (log scale)", trans = "log10",
           labels = scales::label_number(accuracy = 1, big.mark = ",")),
  r_map("r_inc"),
  pair_map("tmin_lowe", "tmin_c4r", "Minimum temperature, mean",
           "Tmin (°C): CRU TS vs ERA5-Land"),
  r_map("r_tmin"),
  pair_map("drought_lowe", "drought_c4r", "Extreme drought (PDSI <= -4)",
           "% of months: CRU scPDSI vs TerraClimate PDSI"),
  r_map("r_drought")
)

fig <- patchwork::wrap_plots(rows, ncol = 2, widths = c(2, 1)) +
  patchwork::plot_annotation(
    caption = "558 microregions, monthly data 2001-2019. Grey: no data (Fernando de Noronha, outside the ERA5-Land and CRU land grids).",
    theme = theme(plot.caption = element_text(size = 7, colour = "#5f5e5a", hjust = 0)))

ggsave("inst/paper/figures/benchmark_lowe2021_maps.png", fig,
       width = 7.5, height = 9, dpi = 300, bg = "#fcfcfb")
