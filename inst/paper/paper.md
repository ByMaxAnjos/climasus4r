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
    affiliation: 1
  - name: Thauã Pereira de Menezes
    orcid: 0000-0002-3015-2270
    affiliation: 2
  - name: Marlon Faria
    orcid: 0000-0002-9485-4079
    affiliation: 3
  - name: Andrey da Silva Araujo
    orcid: 0009-0001-1562-2852
    affiliation: 4
  - name: Cecília Cassab
    orcid: 0009-0001-4319-0022
    affiliation: 5
  - name: Sergio Lins de Carvalho
    orcid: 0009-0007-5437-2036
    affiliation: 6
  - name: Eucilene Alves Santana
    orcid: 0000-0002-8745-6216
    affiliation: 7
  - name: Nathalia de Albuquerque Franqlin
    orcid: 0009-0007-0466-222X
    affiliation: 2
  - name: João Paulo Assis Gobo
    orcid: 0000-0003-4461-2570
    affiliation: 8
affiliations:
  - name: Department of Geosciences, Federal University of Juiz de Fora (UFJF), Brazil
    index: 1
  - name: São Paulo State University (UNESP), Brazil
    index: 2
  - name: University of São Paulo (USP), Brazil
    index: 3
  - name: Fiotec (Foundation for Scientific and Technological Development in Health), Brazil
    index: 4
  - name: Federal University of Viçosa, Brazil
    index: 5
  - name: Rio de Janeiro State University (UERJ), Rio de Janeiro, Brazil
    index: 6
  - name: Leônidas & Maria Deane Institute-Oswaldo Cruz Foundation-Amazon, Brazil
    index: 7
  - name: Department of Geography, Federal University of Rondônia (UNIR), Brazil
    index: 8
date: 16 August 2026
bibliography: paper.bib
---

# Summary

`climasus4r` (v.1.0.0) is an R package for reproducible climate-health data integration and epidemiological analysis in Brazil. It enables researchers to combine health records with weather, satellite, and socioeconomic data that are otherwise scattered across incompatible government sources. The package provides workflows for importing, cleaning and linking Brazilian public health data with meteorological observations, gridded climate, air pollution, land-cover information and census data. The resulting datasets support a range of epidemiological designs and analytical strategies, including distributed lag non-linear models (DLNMs), case-crossover and interrupted time-series designs, as well as attributable-fraction and burden estimation, multi-city meta-analysis, and spatiotemporal modelling. Its 80+ functions operate on data structures enriched with a `climasus_df` S3 metadata object, with messages and outputs in Portuguese, Spanish and English for multilingual teams and public health practitioners.

# Statement of Need

The need for tools that facilitate climate-health research is increasing as climate change affects the burden of climate-sensitive diseases worldwide [@romanello2021], including dengue risk from hydrometeorological hazards and urbanisation in Brazil [@lowe2021], heat-related mortality [@zhao2021], and projected temperature-related mortality under future climate scenarios [@gasparrini2017].

Brazil has a rich set of public national and international datasets for climate-health research, including health records from the Brazilian Department of Health Informatics of the Unified Health System (DATASUS), weather-station data from the National Institute of Meteorology (INMET), census indicators from the Brazilian Institute of Geography and Statistics (IBGE), and gridded products such as ERA5-Land, MERRA-2, CAMS and CHIRPS. In practice, however, these datasets are difficult to integrate because they differ in file formats, spatial and temporal resolution, terminology, and data-access conventions. For example, DATASUS distributes microdata in a proprietary compressed format (.dbc), INMET provides point-based observations at hourly, daily and monthly resolutions, and ERA5-Land provides gridded fields at an approximately spatial resolution of 9 km. To combine such sources, research teams often develop specfic project method and scripts for extraction, cleaning, and harmonisation, making analyses more difficult to reproduce and compare across studies.

The data-integration problem is particularly acute in environmental epidemiology, where records must be harmonised across systems, health outcomes linked to municipalities and socioeconomic indicators, and climate exposures aligned with health events under explicit lag assumptions. `climasus4r` addresses this gap through a unified R workflow that takes users from raw multi-source records to model-ready climate-health outcomes. It targets Brazilian data infrastructure, but its overall structure is relevant to other settings in which health, climate and socioeconomic data are public but technically fragmented.

# State of the field

Several R packages address parts of the climate-health workflow. `microdatasus` automates the download and preprocessing of DATASUS microdata but does not provide climate integration or epidemiological modelling [@saldanha2019]. `datasus` focuses on pre-aggregated TABNET data [@pradosiqueira_datasus]. `geobr` and `censobr` offer Brazilian geographic and census data, but do not link these data to climate-health exposures [@pereira2022geobr; @pereira2023censobr]. On the epidemological side, `dlnm` and `mvmeta` have functionalities for distributed-lag modelling and pooling, but assume that exposure and outcome data have already been prepared and linked [@gasparrini2011; @gasparrini2012]. Recent global pipelines, such as the Python framework of Dasgupta et al. (2025), support broad multi-country data integration, but do not perform a workflow tailored to Brazilian health system data or DATASUS-based distributed-lag analyses [@dasgupta2025].

`climasus4r` links these climate-heatlh layers within a single workflow: importing DATASUS records, standardising categorical variables, filtering by ICD-10 diagnosis and demographic profile, joining geographic and territory units, integrating enviromment and socioeconomic indicators, constructing aligned temporal climate exposures; and passing the result to modelling functions. Each step is recorded in `climasus_df` metadata to support inspection, auditing and reproduction. Native Parquet/DuckDB support handles larger datasets, and Portuguese, Spanish and English output improves accessibility for multilingual teams.

# Software design

## Architecture and Key functions

\autoref{fig:pipeline} summarises the architecture of `climasus4r`. Its 80+ `sus_*` functions are organized into three layers: data preparation, exposure and covariate integration, and epidemiological analysis and modelling. These layers are supported by diagnostic and visualisation routines and by an optional reproducible analytical pipeline for fully automated workflows.

![climasus4r climate-health workflow.\label{fig:pipeline}](figures/pipeline_overview.png)

The data preparation layer ingests records from DATASUS systems, Mortality (SIM), Hospital (SIH/SUS), Outpatient (SIA/SUS), Notifiable Diseases (SINAN), Health Establishments (CNES) and Live Births (SINASC) (\autoref{fig:prep}), importing (`sus_data_import()`), harmonising encodings/codes, defining case groups by ICD-10 and demographic filters, deriving variables, and aggregating into health time series (`sus_data*`).

![Package's data preparation layer.\label{fig:prep}](figures/data_preparation_layer.png)

The exposure and covariate integration layer links outcomes to geographic units and census indicators (`sus_spatial_join()`, `sus_census_join()`), gap-fills INMET station observations, integrates gridded products such as ERA5, CHIRPS, air pollution, drought and fire data (`sus_grid*`), and builds aligned exposure records for modelling (\autoref{fig:exposure}).

![Package's exposure and covariant integration layer.\label{fig:exposure}](figures/exposure_integration_layer.png)

The epidemiological analysis and modelling layer supports non-linear models (`sus_mod_dlnm()`), case-crossover and interrupted time-series designs, attributable-fraction and burden estimation, multi-city pooling, and spatial risk analysis (`sus_mod*`), with plotting functions for model diagnostics (\autoref{fig:modelling}).

![Package's epidemiological analysis and modelling layer.\label{fig:modelling}](figures/modelling_layer.png)

Across all layers, `climasus4r` records data provenance in a `climasus_df` metadata object, accessed with `sus_meta()`, tracking sources, stages and transformation history in outputs compatible with standard R workflows (\autoref{fig:meta}). The developed workflow can be exported via `sus_rap_recipe()`, `sus_rap_targets()` and `sus_rap_export()` as a reproducible analytical pipeline.

![Package's metadata and reproducible analytical pipeline layer.\label{fig:meta}](figures/metadata_rap_layer.png)

## Temporal exposure-alignment strategies

The main exposure-construction function, `sus_climate_aggregate()`, converts raw climate series into lagged, windowed or threshold-based exposure variables required by statistical models used in epidemiological analyses. It exposes ten named strategies, each corresponding to a specific exposure-lag assumption (\autoref{fig:strategies}). The selected strategy is stored in `climasus_df` metadata, allowing exposure construction to be audited alongside the model that uses it.

Each strategy is anchored to a published design rather than a generic smoothing choice. For instance, `exact` and `distributed_lag` follow same-day and distributed-lag mortality designs used in Brazilian cities [@bell2008; @son2016; @gasparrini2010]; `moving_window` and `offset_window` match incubation-period assumptions in dengue climate-suitability models [@lee2021]; `degree_days` operationalises thermal-development thresholds for *Aedes aegypti* [@grech2015]; `seasonal` supports ecological associations such as leishmaniasis and biome-level climate variation [@kersul2025]; `threshold_exceedance` and `cold_wave_exceedance` implement heat-wave and cold-spell definitions for cause-specific mortality in São Paulo [@geirinhas2021; @moraes2022]; and `weighted_window` follows the harvesting-resistant weighted distributed-lag approach from air-pollution research [@bhaskaran2013; @zeger1999]. Default thresholds reflect Brazilian tropical, subtropical and temperate regions and can be overridden by the user.

![Temporal exposure-alignment strategies in `sus_climate_aggregate()`. Each panel shows the relative exposure weight by lag day before a health event (`t = 0`, dashed red line), spanning (A) Exact, (B) Discrete lag, (C) Moving window, (D) Offset window, (E) Distributed lag, F (F) Degree days, (G) Seasonal, (H) Hot days, (I) Cold days, and (J) Weighted window. Weights are schematic, not fitted exposure-response functions.\label{fig:strategies}](figures/temporal_strategies.png)


# Example 
The following section illustrates a complete `climasus4r` workflow as a reproducible, runnable example, from importing mortality records to fitting a distributed lag non-linear model, using respiratory deaths (ICD-10 chapter J) among people aged 65 years and older in the municipality of São Paulo, Brazil (2010-2019). Daily death counts, including days with no deaths, are linked to the daily mean air temperature of the INMET station A701 (Mirante de Santana), the reference station of the city, and modelled with a quasi-Poisson distributed lag non-linear model [@gasparrini2010] with 21 lag days, natural splines for the exposure and lag dimensions, a natural spline of calendar time (7 degrees of freedom per year) to control trend and seasonality [@bhaskaran2013], and the minimum-mortality temperature as the reference value. The ten-year period is chosen only to give the DLNM enough data to fit without error near the tails of the temperature distribution [@gasparrini2015]. Users should adapt the study period, scale, strata and model specification to their own research question; \autoref{fig:example} illustrates what the package produces and should not be read as a finding about the temperature-mortality relationship. A single station represents the whole city, as in previous studies of temperature and mortality in São Paulo [@moraes2022], which used a station of the Institute of Astronomy, Geophysics and Atmospheric Sciences (IAG-USP) rather than an INMET station; exposure misclassification across the city is therefore expected, and results are not directly comparable with studies that used other stations.

![**Respiratory mortality and air temperature in São Paulo, Brazil, 2010-2019.** **(A)** Mean annual respiratory mortality rate among people aged 65 years and older, 2010-2019, per 100,000 people aged 65 years and older, by municipality in São Paulo state (log-scaled choropleth). The denominator is the population aged 65 years and older of each municipality, linearly interpolated between the 2010 and 2022 Brazilian Censuses [@ibge_census], so that municipalities with older populations are not artificially shown at higher risk. **(B)** Cumulative exposure-response curve for people aged 65 years and older in São Paulo city, from the distributed lag non-linear model (`sus_mod_dlnm()`; 21-day lag window): relative risk (RR; solid line) and 95% confidence interval (shaded band) of death across daily mean air temperature (°C) at station A701; the dashed horizontal line marks RR = 1 and the dotted vertical line marks the minimum-mortality temperature (MMT, the reference value). **(C)** Distribution of daily mean air temperature over the study period. **(D)** Three-dimensional lag-exposure-response surface (RR by temperature and lag in days). **(E)** Lag-specific exposure-response curves at selected lags (0, 3, 7, 14 and 21 days) with 95% confidence intervals. The plot confirms that the `climasus_df` object from `sus_climate_aggregate(temporal_strategy = "distributed_lag")` passes directly to `sus_mod_dlnm()` and `sus_mod_plot_dlnm()`; given the scope of the example, the curves illustrate software output only.\label{fig:example}](figures/figure_composite.png)

# Research Impact Statement

`climasus4r` is developed as the analytical core of the climaSUS ecosystem, and its impact is evidenced by open availability, a growing multi-institutional user base, and its use as the processing engine of downstream tools and research projects.

The package is open source (MIT) at https://github.com/ByMaxAnjos/climasus4r, with 109 exported functions and 421 commits by 4 contributors since the repository was created (December 2025), and active development through December 2026. As of 13 December 2026, the repository has 16 stars, 2 forks and 3 open issues (GitHub API). Trilingual tutorials (Portuguese, English, Spanish) at https://bymaxanjos.github.io/climasus4r/ cover the full import-to-model pipeline, climate indicators, heat and cold events, applied climate-epidemiology examples and reproducible analytical pipelines. [ADD: site visits / unique users per month from the site analytics, and CRAN/r-universe downloads once available.]

The author team spans eight Brazilian institutions (UFJF, UNESP, USP, Fiotec, UFV, UERJ, Fiocruz Amazônia and UNIR) in geography, climatology, epidemiology and public-health data science, and the package is being built with the needs of the Brazilian Unified Health System (SUS) research community in mind. [ADD: research groups and projects currently using the package, with names and one line each.]

**Ecosystem built on `climasus4r`.**

- *climasusDB* (https://github.com/ByMaxAnjos/climasusdb, since September 2026): an open database of integrated climate, environment and One Health data for Brazil. All processing runs through `climasus4r`; the public portal is local-first (static Parquet served over HTTP range requests, queried in the browser with DuckDB-WASM), so no backend is needed to explore it.
- *SACS dashboards*: [ADD: 2–3 sentences on the SACS panels: purpose, users/health services, data feeding them, and how `climasus4r` produces them.]
- *climasus4py* (https://github.com/climasus): a Python interface that mirrors the `climasus4r` function names, so Python-based groups can run the same workflows.
- *climasus+ Studio* (https://github.com/ByMaxAnjos/climasus-plus, since November 2026): a no-code desktop interface to the pipeline for users without programming experience, aimed at health-service analysts and students.

 `climasus4r` is the data and modelling backbone of analyses in progress, including a PIBITI/CNPq project proposal on climate variability and dengue in the Zona da Mata Mineira, using SINAN, INMET and ERA5-Land data with distributed lag non-linear models. [ADD: other ongoing studies, e.g. heat-related mortality, respiratory admissions, Amazon / Rondônia case studies, with status (in preparation / under review).]

# Acknowledgements

We thank the INCT-CONEXAO BIO3TOX project (CNPq Process 408474/2024-6) for supporting the development of this package. We also acknowledge the maintainers and contributors of all R packages, whose work provides an important base for `climasus4r`. João Gobo thanks CNPq for the Research Productivity Fellowship (Process 302900/2026-8) and the PRÓ-AMAZÔNIA project (Process 442500/2025-4) for research funding.

# AI usage disclosure

The authors used Claude Code (Anthropic), a large language model-based coding assistant, to support review and optimisation of selected R scripts, with attention to coding style, reproducibility and maintainability. All AI-assisted outputs were reviewed, edited and verified by the authors for technical accuracy and consistency with the aims of the manuscript and software. The authors take full responsibility for the final content, analyses and code reported in this publication.

# Conflict of Interest

The authors declare no conflicts of interest.

# References