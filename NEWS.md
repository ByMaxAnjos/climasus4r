# climasus4r (development version)

* `sus_mod_dlnm()` accepts the output of every `temporal_strategy` of
  `sus_climate_aggregate()`, not only `"distributed_lag"`. Strategies that give a single
  exposure (e.g. `"moving_window"`) are fitted as an exposure-response curve without a lag
  dimension; `lag_max` is then ignored with a warning.
* `sus_data_plot_aggregate_ts()`: short y-axis titles with the outcome and the time unit
  ("Casos por mês"), round breaks on the log scale (0, 1, 10, 100), whole numbers for counts,
  months that no longer overlap, and the total of cases in the subtitle (it showed the number of
  rows). Three or more plots use two columns. Annual trend of a mean or rate is its mean, not its sum.
* Plots of maps, demographics and time series: numbers follow the language (1.000 in Portuguese and
  Spanish). Maps have a white background. `sus_mod_plot_dlnm()` names the exposure of each
  temporal strategy (e.g. "Precipitação (mm), total de 14 dias").

# climasus4r 1.1.0

## Modelling functions: results change

All `sus_mod_*` functions were compared with independent calculations and simulated data.
Most could return wrong numbers without any message. **Run again any analysis made with an
earlier version.** The main changes:

* `sus_mod_af()`: each day was given the RR of another day. It now uses the backward
  attributable risk of Gasparrini & Leone (2014) and takes seconds instead of hours.
* `sus_mod_excess()`: `"spline"` could not predict outside the control period; intervals of
  totals and z-scores corrected.
* `sus_mod_dlnm()`: missing counts are no longer zeros; absent dates and residual
  autocorrelation are always announced.
* `sus_mod_spacetime_bayes()`: `offset` was ignored in every fit; interactions II-IV and
  `"ar1"` now work. `sus_mod_spacetime_predict()` uses the interaction and the right forecast.
* `sus_mod_spatial_moran()`, `sus_mod_spatial_reg()`, `sus_mod_spatial_bayes()`: data are matched
  to `W` by municipality code, not by position.
* `sus_mod_spatial_moran()`: local p-values are permutation ranks, valid for skewed outcomes.
* `sus_mod_spatial_reg()`: total and indirect impacts corrected for styles other than `"W"`.
* `sus_mod_spatial_scan()`: distances in metres instead of degrees.
* `sus_mod_spatial_bayes()`: 100,000 iterations by default (was 10,000).
* `sus_mod_pool()`, `sus_mod_metaregression()`: cities must share the same basis (`knots`);
  otherwise an error suggests one. The metaregression p-value is a small-sample F test.
* `sus_mod_casecrossover()`: the default `stratum` is `"month_dow"` (same weekday, month and
  year; was `"month"`). Lags follow the calendar.
* `sus_mod_burden()`, `sus_mod_sensitivity()`, `sus_mod_its()`, `sus_mod_ml()`,
  `sus_mod_vulnerability_index()`: several corrections, see the help pages.
* `sus_mod_swot()` is now marked as experimental.
* `sus_climate_aggregate()`: accepts municipality grids (`sus_grid_*()`); missing days are `NA`,
  not 0 mm; periods with less than `min_obs` of the days are `NA`; `"moving_window"` adds up
  rainfall; `"seasonal"` is the last complete season before the event.

## Other changes

* `sus_spatial_join()` gains `sf_object`: `TRUE` returns an `sf` object. The default returns a
  `climasus_df` with the geometry column, for every `level`. Also fixes the warning
  "spatial = FALSE but object has geometry data".
* `sus_grid_brdwgd()` now reaches 2025: the default `source = "auto"` keeps the fast
  Zenodo v3.2.3 Parquet path for years through 2023 and uses the complete BR-DWGD
  v3.2.4 annual NetCDF grid (2024-2025, and any earlier year requested with them)
  for 2024+. New `source = "zenodo"` / `"grid"` force either path.
* New `time_unit` in `sus_grid_brdwgd()`, `sus_grid_era5()`, `sus_grid_chirps()`,
  `sus_grid_fires()`, `sus_grid_pdsi()`, `sus_grid_pollution_cams()`,
  `sus_grid_pollution_ghap()`, `sus_grid_pollution_merra2()` and `sus_climate_inmet()`:
  `"week"`, `"epiweek"`, `"month"`, `"quarter"`, `"season"`, `"year"`, `"5 days"`, etc.,
  as in `sus_data_aggregate()`. `sus_climate_uniplu(aggregate_to =)` takes the same values.
* Fixed in `sus_climate_aggregate()`: `time_unit = "season"` split December from January
  and lost the `date` column, and `"quarter"`, `"bimonth"` or `"halfyear"` silently
  returned daily values.
* `sus_grid_chirps()`, `sus_grid_fires()`, `sus_grid_pdsi()`, `sus_grid_pollution_cams()`,
  `sus_grid_pollution_merra2()` and `sus_grid_prodes()` gain `parallel` and `workers`
  (default sequential).
* `municipalities` in `sus_grid_chirps()`, `era5()`, `fires()`, `pdsi()`, `pollution_merra2()`,
  `prodes()` and `smvi()` also accepts the health data itself (data.frame, `climasus_df`, lazy
  Arrow/DuckDB table or the output of `sus_spatial_join()`), so `geobr` is not needed.
* Fix: `sus_grid_pollution_ghap()` could take a non-municipality column (e.g. the notification
  week) from SINAN data as the municipality code.
* `sus_climate_uniplu()` resolves the Zenodo file link from record metadata and tries public
  download endpoints after 403/404 responses. It extracts on the cache filesystem and filters
  station/year rows in Arrow before collecting, reducing extra I/O and peak R memory. Years after
  the published 2025 release now error instead of silently returning an incomplete request.
* Fix: `sus_grid_chirps()` could not download anything, as CHC moved CHIRPS to
  `products/CHIRPS/v2.0/`. Failed downloads are now retried and reported in one warning (also in
  `sus_meta(x, "user")$missing_dates`), and incomplete months are no longer kept in the Parquet cache
  (issue #4).
* `sus_grid_chirps()` reads only the window of the municipalities (or `raster_area`) from the
  server, instead of downloading global files.
* `sus_grid_chirps()` gains `version = "3.0"` (daily and monthly), as CHC produces CHIRPS 2.0
  through 2026 only. The default is still `"2.0"`.

# climasus4r 1.0.1

* Documentation: English `CONTRIBUTING.md` and `CODE_OF_CONDUCT.md`, code comments of the English
  tutorials translated, and corrected descriptions of the supported environmental data.
* `sus_welcome()` now lists all pipeline functions.
* Fix: `sus_climate_fill_inmet()` removed every row of a station that failed the quality
  threshold for any one variable. Those stations are now kept, with their gaps. To compensate,
  `sus_climate_aggregate()` only matches stations with at most 40% missing in `climate_var`.
  Results of analyses built on filled INMET data may change.
* Fix: heat/cold waves found no event, silently, on indicator output without air temperature.
  WHO, WMO, INMET and EHF now stop and ask for `keep_source_vars = TRUE`; runs with no event
  return an empty table instead of failing.
* Fix: `sus_grid_fires(source = "inpe")` reads INPE's CSV files (the old API is gone), from 2003,
  and reports download errors instead of "no fire data".
* Fix: `sus_data_ts_quality()` shows readable errors, accepts `codigo_municipio_residencia` and
  no longer computes unused breakpoints (much faster on large tables).
* `sus_grid_meta_tree()`: stalled connections time out, and an interrupted run no longer leaves
  a partial raster in the cache.

* Fix: `sus_grid_era5()` kept partially downloaded files as valid cache, so months could be missing.
  Downloads now go to a temporary file and cached files are checked against the size on Zenodo;
  incomplete ones are downloaded again.
* New `sus_grid_brdwgd()`: daily municipal temperature, rainfall, humidity, wind, radiation and ETo
  from BR-DWGD 3.2.3 (zonal statistics by R. Saldanha, Zenodo), 1961 to 20 March 2024. Reads only the
  requested states and years, without downloading rasters.
* Fix: aggregating data that was already aggregated counted its rows, turning every value
  into 1. `sus_data_aggregate()` now sums the existing count column (`n_obitos`,
  `n_internacoes`, ...) and warns.

* Counting rules (**results change for SIH**):
    * `sus_data_aggregate()` no longer counts the monthly bills that continue a long stay (AIH
      types 3 and 5) as new admissions. They repeat the original admission date, which inflated
      counts (31% of ICD-10 chapter F in Minas Gerais, 2015-2018) and created false peaks in old
      dates. Use `count_continuations = TRUE` for the previous behaviour. Sums are not affected.
    * `sus_data_aggregate()` keeps only the months requested in `sus_data_import()`; see `period`.
    * Every record left out is reported with its number, and written to the history. Incomplete
      final months of SIH, impossible dates and ages, invalid municipalities and days far above
      their neighbours are reported, never removed.
    * `sus_data_aggregate(complete_dates = TRUE)` now covers the whole period imported (or `period`)
      and every municipality chosen in the filter, including those with no case. It used to go only
      from the first to the last case, in municipalities with at least one, which biased rates of
      rare diseases. Months whose download failed are reported and never filled with zero.
    * New `sus_data_check()` lists these checks at any point of the pipeline.
    * The labels of the AIH type were swapped: 3 is "Continuacao" and 5 is "Longa permanencia".

* `sus_grid_join()` gains `lag_days`: adds the `<variable>_lag<N>` columns that `sus_mod_dlnm()`
  requires, which until now only existed for station data.
* `sus_climate_plot_aggregate(plot_type = "ccf")` uses one value per date. With several
  municipalities, lags used to run across municipalities instead of days.
* `sus_mod_casecrossover()` accepts several municipalities: lags are taken within each one and each is
  compared with itself in the same month (conditional Poisson). It used to shift rows across
  municipalities. `sus_mod_its()` warns when there are several rows per date.
* Performance with large data (tested with SIH):
    * `sus_data_clean_encoding()` no longer loads the whole dataset when one column has invalid
      accents: only the affected files are repaired, on disk, and the result stays lazy. The check
      runs once per downloaded file (kept in `<cache_dir>/raw_utf8`; the originals are untouched).
    * `sus_data_create_variables()` computes the age once per row in lazy mode, and decodes DATASUS
      age codes (SINAN, SIM) without loading the data.
    * `sus_data_plot_aggregate_ts()` adds up the rows of each date (and group/panel) before
      plotting. **The epidemic, seasonal and heatmap plots now show the total per date; they used
      to show the individual rows (one per municipality/group).** `mean_*`, `q95_*` and rates are
      averaged. Data that already had one row per date gives the same plot. The plot is
      no longer printed inside the function in non-interactive sessions.
    * `sus_spatial_join()` and `sus_data_export()` accept lazy tables, and the municipality join
      computes the bounding box once per municipality.
* Fixes: `sus_spatial_join()` levels `"health_region"`, `"biomes"`, `"amazon"`,
  `"conservation_units"` and `"semiarid"` failed; accents in the DOS code page (CP850) are now
  recognised; valid UTF-8 values are no longer re-encoded when another value of the column is
  invalid; grouped areas of the epidemic curve were stacked over each other's lines.

* New `sus_data_filter_classification()`: drops discarded (and optionally inconclusive) SINAN
  notifications by final classification (`CLASSI_FIN`), handling pre- and post-2007 codings and the
  standardised labels in pt/en/es.
* `sus_mod_dlnm(ref_value = "mmt")` centres the cross-prediction on the minimum-mortality
  temperature in a single call (previously required fitting twice).
* `sus_data_import()` gains `cache_max_age_days` (default `30`, behaviour unchanged); use `Inf` to
  never expire cached DATASUS files.

# climasus4r 1.0.1

* Pinned `geobr::read_municipality()`'s `year` argument in `get_spatial_munic_cache()` — geobr
  >= 2.0.1 made it a required first argument with no default, which broke `sus_spatial_join()`
  for the "munic" level (and everything downstream of it) with "argument \"year\" is missing,
  with no default" on any fresh geobr install.

# climasus4r 1.0.0

First stable release. The package now covers the full health–climate–environment data pipeline
for Brazil, from raw DATASUS import through epidemiological modelling.

## Pipeline de Dados de Saúde

* `sus_data_import()` — importa dados do DATASUS (SIM, SIH, SINAN, SIA, CNES, SINASC) com
  suporte a múltiplos estados e anos, cache automático e processamento paralelo via `future`/`furrr`
* `sus_data_read()` — lê arquivos `.dbc` locais sem depender de download
* `sus_data_clean_encoding()` — detecta e corrige problemas de codificação Latin1/UTF-8 em campos
  de texto brasileiros
* `sus_data_standardize()` — padroniza nomes de colunas (80+ variáveis) e valores categóricos
  (sexo, raça, estado civil, escolaridade) com saída multilíngue (pt/en/es)
* `sus_data_filter_cid()` — filtragem flexível por CID-10: código exato, prefixo, intervalo ou
  capítulo completo
* `sus_data_filter_demographics()` — filtragem por variáveis demográficas (faixa etária, sexo,
  raça, município de residência)
* `sus_data_create_variables()` — criação de variáveis derivadas (idade em anos, faixa etária,
  sazonalidade, indicadores de completitude)
* `sus_data_aggregate()` — agrega registros individuais em contagens temporais por município,
  estado ou região, com múltiplas estratégias (semanal, mensal, anual)
* `sus_data_export()` — exporta `climasus_df` para CSV, Parquet ou DuckDB preservando metadados
* `sus_data_quality_report()` — gera relatório de completitude, duplicatas e inconsistências
* `sus_data_cid_select()` — ferramenta interativa para explorar a tabela CID-10

## Visualização de Dados

* `sus_data_plot_aggregate_ts()` — série temporal de eventos agregados com bandas de confiança
* `sus_data_plot_aggregate_map()` — mapa coroplético municipal/estadual de contagens ou taxas
* `sus_data_plot_demographics()` — pirâmide etária e distribuições demográficas

## Dados Climáticos de Estações (INMET)

* `sus_climate_inmet()` — importa dados horáros e diários de estações meteorológicas INMET,
  com 4.600+ estações e metadados embutidos em `inst/data_4r/station_meta.parquet`
* `sus_climate_fill_inmet()` — preenche lacunas de dados com interpolação temporal, média histórica
  ou krigagem espacial entre estações vizinhas
* `sus_climate_aggregate()` — vincula dados climáticos de estações aos registros de saúde por
  município usando 10 estratégias de agregação temporal (exact, moving_window, distributed_lag,
  degree_days, threshold_exceedance, cold_wave_exceedance e outras)
* `sus_climate_anomaly()` — calcula anomalias em relação às normais climatológicas
* `sus_climate_normals()` — recupera normais climatológicas WMO 1991–2020
* `sus_climate_compute_heatwaves()` — detecta ondas de calor com critérios configuráveis
  (Excalibur, HeatWatch, Perkins, EHF)
* `sus_climate_compute_indicators()` — computa índices de extremos climáticos (ETCCDIs)
* `sus_climate_compute_spei()` — índice padronizado de precipitação-evapotranspiração (SPEI)
* `sus_climate_compute_spi()` — índice padronizado de precipitação (SPI)
* `sus_climate_uniplu()` — unifica séries pluviométricas de múltiplas estações por município
* `sus_climate_plot_aggregate()` — visualiza distribuição climática vinculada aos dados de saúde
* `sus_climate_plot_fill()` — diagnóstico visual do preenchimento de lacunas
* `sus_climate_plot_heatwaves()` — visualiza ondas de calor detectadas

## Dados Climáticos em Grade

* `sus_grid_era5()` — extrai variáveis ERA5 (temperatura, vento, umidade, precipitação) para
  municípios brasileiros via `exactextractr`
* `sus_grid_chirps()` — precipitação diária CHIRPS v2.0
* `sus_grid_fires()` — focos de incêndio FIRMS/INPE
* `sus_grid_pdsi()` — índice de seca Palmer (PDSI)
* `sus_grid_pollution_cams()` — qualidade do ar CAMS (PM2.5, PM10, NO2, O3, SO2)
* `sus_grid_pollution_ghap()` — PM2.5 global GHAP (anual V2, 2000–2022; os arquivos mensais/diários foram removidos do Zenodo)
* `sus_grid_pollution_merra2()` — PM2.5 MERRA-2 NASA
* `sus_grid_prodes()` — desmatamento PRODES/INPE
* `sus_grid_smvi()` — Soil Moisture Volatility Index (flash drought)
* `sus_grid_join()` — integra múltiplas grades à tabela de saúde em um único passo

## Junção Espacial

* `sus_spatial_join()` — vincula registros de saúde a polígonos municipais/estaduais via `geobr`,
  com suporte a joins por código IBGE ou coordenadas

## Dados Socioeconômicos

* `sus_socio_add_census()` — integra indicadores do Censo IBGE 2010/2022 via `censobr`
* `sus_socio_compute_indicators()` — calcula índices compostos de vulnerabilidade socioeconômica
  (IDH-M, Gini, renda per capita, cobertura de saneamento)
* `sus_census_select()` — ferramenta exploratória para navegar variáveis censitárias disponíveis

## Modelagem Epidemiológica

* `sus_mod_dlnm()` — modelos de defasagem distribuída não-linear (DLNM) com bases de splines
  naturais, suporte a múltiplos poluentes/variáveis e seleção de defasagem automática
* `sus_mod_af()` — fração e número atribuível (AF/AN) com intervalos de confiança por bootstrap
* `sus_mod_burden.R()` — carga de doença atribuível ao clima com decomposição por temperatura
  (frio, moderado, calor) e incerteza propagada
* `sus_mod_casecrossover()` — design de caso-cruzado para exposições agudas com estratificação
  temporal customizável
* `sus_mod_excess()` — mortalidade em excesso por método quasi-Poisson ou ARIMA
* `sus_mod_its()` — análise de séries temporais interrompidas (ITS) para avaliação de intervenções
* `sus_mod_pool()` — pooling de estimativas multi-cidade via meta-análise de efeitos fixos/aleatórios
* `sus_mod_metaregression()` — meta-regressão para modificação de efeito por covariáveis municipais
* `sus_mod_sensitivity()` — análise de sensibilidade de escolhas metodológicas (defasagem, nós,
  referência de temperatura)
* `sus_mod_ml()` — modelos de machine learning (XGBoost, Random Forest) para predição de desfechos
* `sus_mod_swot()` — análise de risco por quintis de exposição (SWOT epidemiológico)
* `sus_mod_vulnerability_index()` — índice de vulnerabilidade climático-epidemiológica composto

## Análise Espacial

* `sus_mod_spatial_bayes()` — suavização Bayesiana espacial (BYM2) via `CARBayes`
* `sus_mod_spatial_moran()` — autocorrelação espacial global e local de Moran
* `sus_mod_spatial_reg()` — regressão espacial (SLM, SEM, SDM) via `spatialreg`
* `sus_mod_spatial_scan()` — detecção de clusters espaciais via scan statistics (`SpatialEpi`)
* `sus_mod_spatial_weights()` — construção de matrizes de pesos espaciais (contiguidade, distância,
  k-vizinhos) com verificação de conectividade
* `sus_mod_spacetime_bayes()` — modelos espaço-temporais Bayesianos com estrutura AR(1)
* `sus_mod_spacetime_exceedance()` — probabilidade de excedência espaço-temporal com mapa de risco
* `sus_mod_spacetime_predict()` — predição espaço-temporal com intervalos de predição

## Visualização de Modelos

* `sus_mod_plot_dlnm()` — superfície 3D e curvas de resposta-defasagem do DLNM
* `sus_mod_plot_af()` — gráficos de fração atribuível por faixa de temperatura
* `sus_mod_plot_burden()` — decomposição da carga de doença em barras empilhadas
* `sus_mod_plot_pool()` — forest plot de estimativas multi-cidade
* `sus_mod_plot_sensitivity()` — heatmap de sensibilidade metodológica
* `sus_mod_plot_ml()` — importância de variáveis e curvas de aprendizado (ML)
* `sus_mod_plot_spacetime()` — mapas animados e facetados de risco espaço-temporal
* `sus_mod_plot_spatial_bayes()` — mapas de risco relativo e incerteza Bayesiana
* `sus_mod_plot_spatial_moran()` — LISA cluster map e Moran scatterplot
* `sus_mod_plot_spatial_scan()` — mapa de clusters significativos
* `sus_mod_plot_swot()` — gráfico de quartis de risco SWOT
* `sus_mod_plot_vulnerability()` — mapa coroplético do índice de vulnerabilidade

## Infraestrutura

* Classe S3 `climasus_df` com atributo `sus_meta` para rastreabilidade de metadados ao longo
  do pipeline (sistema, estágio, backend, histórico de processamento)
* Persistência de metadados em Parquet (schema Arrow) e DuckDB (tabela companion `__meta`)
* Suporte a backends tibble, Parquet e DuckDB com conversão transparente
* Sistema i18n completo (português, inglês, espanhol) para nomes de colunas e mensagens
* Processamento paralelo via `future`/`furrr` respeitando o plano do usuário
