---
title: 'climasus4r: An R Package for Reproducible Climate-Health Data Integration and Epidemiological Analysis'
tags:
  - R
  - climate change
  - epidemiology
  - environmental health
  - DATASUS
  - distributed lag non-linear models
  - reproducibility
authors:
  - name: Max Anjos
    orcid: 0000-0001-6394-1324
    corresponding: true
    affiliation: "1, 2, 3"
  - name: Thauã Pereira de Menezes
    orcid: 0000-0002-3015-2270
    affiliation: 4
  - name: Marlon Faria
    orcid: 0000-0002-9485-4079
    affiliation: 5
  - name: Andrey da Silva Araujo
    orcid: 0009-0001-1562-2852
    affiliation: 6
  - name: Cecília Cassab
    orcid: 0009-0001-4319-0022
    affiliation: 7
  - name: Sergio Lins de Carvalho
    orcid: 0009-0007-5437-2036
    affiliation: 8
  - name: Eucilene Alves Santana
    orcid: 0000-0002-8745-6216
    affiliation: 9
  - name: Nathalia de Albuquerque Franqlin
    orcid: 0009-0007-0466-222X
    affiliation: 4
  - name: João Paulo Assis Gobo
    orcid: 0000-0003-4461-2570
    affiliation: 10
  - name: Adriana Polachini do Valle
    orcid: 0000-0002-0090-8524
    affiliation: 11

affiliations:
  - name: Department of Geosciences, Federal University of Juiz de Fora (UFJF), Brazil
    index: 1
  - name: Oswaldo Cruz Foundation (FIOCRUZ), Fiocruz Rondônia, Porto Velho, Rondônia, Brazil
    index: 2
  - name: National Institute of Science and Technology for Research and Knowledge of Excellence of the Western and Eastern Amazon (INCT-CONEXAO), Brazil
    index: 3
  - name: São Paulo State University (UNESP), Brazil
    index: 4
  - name: University of São Paulo (USP), Brazil
    index: 5
  - name: Fiotec (Foundation for Scientific and Technological Development in Health), Brazil
    index: 6
  - name: Federal University of Viçosa, Brazil
    index: 7
  - name: Rio de Janeiro State University (UERJ), Rio de Janeiro, Brazil
    index: 8
  - name: Leônidas & Maria Deane Institute-Oswaldo Cruz Foundation-Amazon, Brazil
    index: 9
  - name: Department of Geography, Federal University of Rondônia (UNIR), Brazil
    index: 10
  - name: Department of Journalism, Faculty of Architecture, Arts, Communication and Design (FAAC), São Paulo State University (UNESP), Bauru, São Paulo, Brazil
    index: 11

date: 1 January 2027
bibliography: paper.bib
---

# Summary

`climasus4r` (v.1.1.0) is an R package for reproducible climate-health data integration and epidemiological analysis in Brazil. It combines health records with weather, satellite and socioeconomic data that are otherwise scattered across incompatible government sources. The resulting datasets support designs such as distributed lag non-linear models (DLNMs), case-crossover and interrupted time-series, attributable-fraction and burden estimation, multi-city meta-analysis and spatiotemporal modelling. Its 80+ functions share a `climasus_df` metadata object and report in Portuguese, Spanish and English.

# Statement of Need

Climate change is increasing the burden of climate-sensitive diseases [@romanello2021], including dengue risk from hydrometeorological hazards and urbanisation in Brazil [@lowe2021] and temperature-related mortality now [@gasparrini2015; @zhao2021] and under future climate scenarios [@gasparrini2017].

Brazil has rich public data for climate-health research: health records from the Department of Health Informatics of the Unified Health System (DATASUS), weather-station data from the National Institute of Meteorology (INMET), census indicators from the Brazilian Institute of Geography and Statistics (IBGE), and gridded products such as ERA5-Land [@munozsabater2021], MERRA-2 [@gelaro2017], CAMS [@inness2019] and CHIRPS [@funk2026]. These datasets differ in file formats, spatial and temporal resolution, terminology and access conventions. DATASUS distributes microdata in a proprietary compressed format (.dbc), INMET provides point observations, and ERA5-Land provides gridded fields at about 9 km. Research teams often write project-specific scripts to combine them, making analyses harder to reproduce and compare.

The problem is acute in environmental epidemiology, where records must be harmonised across systems, outcomes linked to municipalities and socioeconomic indicators, and exposures aligned with health events under explicit lag assumptions. `climasus4r` takes users from raw multi-source records to model-ready datasets. It targets Brazilian infrastructure, but its structure is relevant to other settings where such data are public but fragmented.

# State of the field

Several R packages address parts of the climate-health workflow. `microdatasus` automates the download and preprocessing of DATASUS microdata but does not provide climate integration or epidemiological modelling [@saldanha2019]. `datasus` focuses on pre-aggregated TABNET data [@pradosiqueira_datasus]. `geobr` and `censobr` offer Brazilian geographic and census data, but do not link these data to climate-health exposures [@pereira2022geobr; @pereira2023censobr]. On the epidemiological side, `dlnm` and `mvmeta` provide functionality for distributed-lag modelling and pooling, but assume that exposure and outcome data have already been prepared and linked [@gasparrini2011; @gasparrini2012]. Recent global pipelines, such as the Python framework of @dasgupta2025, support broad multi-country data integration, but do not provide a workflow tailored to Brazilian health system data or DATASUS-based distributed-lag analyses.

We built a separate package rather than extending one of these because the gap lies between them: record linkage, exposure alignment and provenance span data acquisition and statistical modelling, which is outside the scope of any single tool. `climasus4r` therefore builds on established software, such as `microdatasus` for retrieval and `dlnm` for cross-bases, and adds the connecting layer: harmonisation, spatial and census joins, temporal exposure construction and recorded processing history.

# Software design

## Architecture and Key functions

\autoref{fig:pipeline} summarises the architecture. The `sus_*` functions form three layers, supported by diagnostic and visualisation routines and an optional reproducible analytical pipeline.

![climasus4r climate-health workflow.\label{fig:pipeline}](figures/pipeline_overview.png)

The data preparation layer imports records from the Mortality (SIM), Hospital (SIH/SUS), Outpatient (SIA/SUS), Notifiable Diseases (SINAN), Health Establishments (CNES) and Live Births (SINASC) systems, harmonises encodings and codes, applies ICD-10 and demographic filters, derives variables and aggregates health time series. The integration layer links outcomes to geographic units and census indicators, gap-fills INMET observations, integrates gridded climate, pollution, drought and fire data, and builds aligned exposures. The modelling layer covers the designs listed above and spatial risk analysis, with diagnostic plots.

Three design choices involve trade-offs. First, established methods are wrapped rather than reimplemented, which adds dependencies but keeps results comparable with the literature. Spatial and modelling packages are optional, keeping the core installation lighter at the cost of installing extras when needed. Second, provenance is stored in a `climasus_df` tibble subclass instead of a new container. Outputs work with standard R workflows, although external functions that rebuild the object may drop its metadata. Third, Arrow lazy evaluation handles larger datasets and falls back to in-memory tibbles when an operation fails, favouring completion over predictable memory use. Metadata is accessed with `sus_meta()`, and `sus_rap_export()` turns a workflow into a reproducible analytical pipeline.

## Temporal exposure-alignment strategies

`sus_climate_aggregate()` converts raw climate series into lagged, windowed or threshold-based exposures through ten named strategies, each encoding a specific exposure-lag assumption (\autoref{fig:strategies}). The selected strategy is stored in the metadata, so exposure construction can be audited alongside the model that uses it.

Each strategy is anchored to a published design. `exact` and `distributed_lag` follow mortality designs used in Brazilian cities [@bell2008; @gasparrini2010; @son2016]; `moving_window` and `offset_window` match incubation-period assumptions for dengue [@lee2021]; `degree_days` uses thermal-development thresholds for *Aedes aegypti* [@grech2015]; `seasonal` supports ecological associations such as leishmaniasis and biome-level climate variation [@kersul2025]; `threshold_exceedance` and `cold_wave_exceedance` implement heat-wave and cold-spell definitions from São Paulo [@geirinhas2021; @moraes2022]; and `weighted_window` follows harvesting-resistant distributed-lag approaches [@bhaskaran2013; @zeger1999]. Users can override the default thresholds.

![Temporal exposure-alignment strategies in `sus_climate_aggregate()`. Each panel shows the relative exposure weight by lag day before a health event (`t = 0`, dashed red line), for the ten strategies (A–J). Weights are schematic, not fitted exposure-response functions.\label{fig:strategies}](figures/temporal_strategies.png)

# Example workflow

The pipeline below goes from mortality records to a DLNM of respiratory deaths among people aged 65 years and older and daily air temperature in São Paulo, Brazil, 2010–2019 (\autoref{fig:example}). State-wide data feed the map and the city's daily series feeds the model. Results are illustrative; users should adapt the period, scale, strata and model to their questions.

```r
library(climasus4r)

# 1. Health data: respiratory deaths (ICD-10 J), people aged 65+
health_df <- sus_data_import(uf = "SP", year = 2010:2019, system = "SIM-DO",
                            parallel = TRUE, workers = 4, lang = "en") |>
  sus_data_clean_encoding(lang = "en") |>
  sus_data_standardize(lang = "en") |>
  sus_data_filter_cid(disease_group = "respiratory", lang = "en") |>
  sus_data_create_variables(lang = "en") |>
  sus_data_filter_demographics(age_range = c(65, Inf), lang = "en")

# Map: annual rate by municipality
fig_A <- sus_data_aggregate(health_df, time_unit = "day", lang = "en") |>
  sus_data_plot_aggregate_map(map_type = "choropleth", rate_per_100k = TRUE,
                             age_range = c(65, Inf), n_years = 10, lang = "en")

# Daily city series, including zero-death days
health_city <- health_df |>
  sus_data_filter_demographics(city = "Sao Paulo", lang = "en") |>
  sus_data_aggregate(time_unit = "day", complete_dates = TRUE, lang = "en") |>
  sus_spatial_join(level = "munic", lang = "en")

# 2. Exposure: INMET station A701 (Mirante de Santana), lags 0-21 days
clima <- sus_climate_inmet(years = 2010:2019, station_code = "A701", lang = "en") |>
  sus_climate_fill_inmet(target_var = "tair_dry_bulb_c", lang = "en")

exposure_dl <- sus_climate_aggregate(
 health_data = health_city, climate_data = clima,
 climate_var = "tair_dry_bulb_c", temporal_strategy = "distributed_lag",
 lag_days = 21, lang = "en"
)

# 3. Quasi-Poisson DLNM; 7 df/year for trend; reference = minimum mortality
fit_dlnm <- sus_mod_dlnm(exposure_dl, dof_per_year = 7, ref_value = "mmt", lang = "en")
fit_dlnm$diagnostics

# 4. Plots
fig_BC <- sus_mod_plot_dlnm(fit_dlnm, type = "overall", lang = "en")
fig_D  <- sus_mod_plot_dlnm(fit_dlnm, type = "surface", lang = "en")
fig_E  <- sus_mod_plot_dlnm(fit_dlnm, type = "slice",   lang = "en")
```

![Respiratory mortality among people aged 65 years and older and air temperature, São Paulo, Brazil, 2010–2019. (A) Mean annual mortality rate per 100,000 people aged 65+ by municipality (log scale). (B) Cumulative exposure–response curve (DLNM, lags 0–21 days) for São Paulo city: relative risk (RR) with 95% CI by daily mean temperature at INMET station A701; the dotted line marks the minimum-mortality temperature. (C) Distribution of daily mean temperature. (D) Lag–exposure–response surface. (E) Exposure–response curves at lags 0, 3, 7, 14 and 21 days, with 95% CIs.\label{fig:example}](figures/figure_composite.png)

# Research Impact Statement

The development of climasus4r reflects the expertise of a transdisciplinary team and addresses practical challenges in climate-health research through an integrated set of tools for reproducible data processing and epidemiological analysis. The package is part of the climaSUS platform (<https://climasus.github.io/>), a Brazilian multi-institutional initiative that integrates climate, environment and health data to support research and inform climate-health policy.

The package has already been applied in scientific studies investigating the effects of temperature and extreme heat on kidney-related health outcomes among older adults in Brazil. In two studies presented at the 2026 Brazilian Congress of Nephrology, climasus4r was used to extract, clean, decode, and standardize DATASUS microdata from the Hospital Information System (SIH/SUS) and the Mortality Information System (SIM), apply ICD-10 and demographic filters, retrieve and organize meteorological data from the Brazilian National Institute of Meteorology (INMET), and integrate epidemiological and climate datasets. The studies investigated hospitalizations for chronic kidney disease during heat waves in São Paulo State [@menezes2026a] and the association between ambient temperature and mortality from chronic and acute kidney disease in older adults in São Paulo city [@menezes2026b]. Statistical analyses (a case-crossover design for hospitalizations and an ecological time-series analysis for mortality) were performed with complementary R packages. These applications demonstrate the package's contribution to automating data-processing workflows and improving reproducibility in climate-health research.

At the Climate and Health Center of Rondônia (CCSRO) of the Oswaldo Cruz Foundation (<https://ccsro.dev.br/>), climasus4r is used for data processing in the development of the Amazon Heat and Health Alert System (SACS-Amazônia, <https://sacs.climasus.app.br/?lang=en>) and the Air Quality and Health Alert System (SAQS - Amazônia, <https://spics-poluicao.climasus.app.br/?pagina=home&lang=en>). It supports data processing for SACS-Amazônia, which is designed to model historical associations between heat exposure, morbidity, and mortality. For SAQS, the package is used to fit DLNMs to hospitalization and mortality records from the SUS; these models are combined with PM2.5 forecasts from Copernicus.

The package also supports research and student training in climate-health modelling. At the Federal University of Juiz de Fora (UFJF), the package is the subject of the research project climasus4r: Development of an Integrated Computational Platform for Climate–Health–Environment Analysis with Brazilian Unified Health System (SUS) Data, approved under the 2026–2027 institutional undergraduate research programmes in technological development and innovation (PIBITI and VIC-DT; see the results, in Portuguese, at <https://www2.ufjf.br/propp/wp-content/uploads/sites/20/2026/08/PROPP-Resultado-Final-Edital-PIBITI-VICDT-2026.pdf>).

The functions of climasus4r have been extended beyond R through climasus4py, a complementary Python package (<https://github.com/climasus>), and climasus+ Studio (<https://github.com/ByMaxAnjos/climasus-plus>), a no-code desktop application designed to make these workflows accessible to researchers and public health professionals without programming experience. Together with tutorials in Portuguese, English, and Spanish, these tools help overcome technical and linguistic barriers to the broader adoption of climate-health research projects.

# Acknowledgements

We thank the INCT-CONEXAO BIO3TOX project (CNPq Process 408474/2024-6) for supporting the development of this package. This support is provided by the Brazilian Federal Government through the National Council for Scientific and Technological Development (CNPq/MCTI), the National Fund for Scientific and Technological Development (FNDCT) and the Coordination for the Improvement of Higher Education Personnel (CAPES/MEC). We also acknowledge the maintainers and contributors of all R packages, whose work provides an important base for `climasus4r`. João Gobo thanks CNPq for the Research Productivity Fellowship (Process 302900/2026-8) and the PRÓ-AMAZÔNIA project (Process 442500/2025-4) for research funding.

# AI usage disclosure

Generative AI was used in software development and in preparing this paper. Claude Code (Anthropic; models Claude Sonnet 4.6, 5, 5.5 and 5.6 and Claude Opus 5.5) assisted with writing, reviewing and optimising R code, preparing documentation, translating tutorials, and drafting, condensing and formatting text in this manuscript. Manus AI assisted with the package website. The authors reviewed, edited and verified all AI-assisted outputs, made the core design decisions, and take full responsibility for the work.

# Conflict of Interest

The authors declare no conflicts of interest.

# References
