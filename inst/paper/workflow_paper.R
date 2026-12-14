# ---------------------------------------------------------------------------
# 1. Data preparation --------------------------------------------------------
# ---------------------------------------------------------------------------
health_clean <- sus_data_import(
   uf     = "SP",
   year   = 2010:2019,
   system = "SIM-DO",
  parallel= TRUE, workers = 7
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
 plot_type = c("trend", "seasonal"),
 city      = "São Paulo",
 log_transform = FALSE,
 lang="en", base_size = 18
)

# Bubble map of the 20 municipalities with the highest counts (fig. 2).
fig_2 <- sus_data_plot_aggregate_map(
 health_df,
 map_type     = "bubble",
rate_per_100k = TRUE,
log_scale = TRUE,
lang="pt", base_size = 20
)

sp_daily <- health_clean |>
  sus_data_filter_demographics(city = "São Paulo") |>
  sus_data_aggregate(time_unit = "day",
    group_by  = "residence_municipality_code") |> 
  sus_spatial_join(level = "munic")

clima_sp <- sus_climate_inmet(years = 2010:2019, uf = "SP", parallel = TRUE)
clima_sp_filled <- sus_climate_fill_inmet(clima_sp, target_var = "all", parallel = TRUE)

exposicao_dl <- sus_climate_aggregate(
  health_data       = sp_daily,
  climate_data      = clima_sp,
  climate_var       = "tair_dry_bulb_c",
  temporal_strategy = "distributed_lag",
  lag_days          = 21
)
View(exposicao_dl)
plot1 <- sus_climate_plot_aggregate(exposicao_dl, plot_type = c("distribution"), max_lag = 5L, alpha = 0.01)

fit_dlnm <- sus_mod_dlnm(
  df      = exposicao_dl,
  lag_max = 21,
  argvar  = list(fun = "ns", df = 4),  # exposure-response spline (U/J shape)
  arglag  = list(fun = "ns", df = 3)   # lag-response spline (smooth decay)
)

fig_3 <- sus_mod_plot_dlnm(fit_dlnm, type = "overall", lang="pt", base_size = 20)
fig_3




