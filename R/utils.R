#' Utilities functions for climasus4r
#'
#' @keywords internal
#' @name utils
NULL

#' Launch the INMET Station Map
#' @noRd
sus_climate_inmet_select <- function() {
  # Isso exibe o prompt: "The package 'rstudioapi' is required. Would you like to install it?"
  rlang::check_installed("rstudioapi", reason = "para abrir a interface dentro do RStudio/Positron.")
  
  url <- "https://mapas.inmet.gov.br/"
  
  if (rstudioapi::isAvailable()) {
    rstudioapi::viewer(url)
  } else {
    utils::browseURL(url)
  }
}

#' Launch the climasus4r AI Assistant
#'
#' Opens the climasus4r web assistant (<https://climasus4r.manus.space/>) in
#' the RStudio/Positron viewer when available, otherwise in the default web
#' browser. Requires an internet connection and the `rstudioapi` package
#' (you are prompted to install it if missing).
#'
#' @return Called for its side effect of opening the page; the return value is not meaningful.
#' @examples
#' \dontrun{
#' sus_chat()
#' }
#' @export
sus_chat <- function() {
  # Isso exibe o prompt: "The package 'rstudioapi' is required. Would you like to install it?"
  rlang::check_installed("rstudioapi", reason = "para abrir a interface dentro do RStudio/Positron.")
  
  url <- "https://climasus4r.manus.space/"
  
  if (rstudioapi::isAvailable()) {
    rstudioapi::viewer(url)
  } else {
    utils::browseURL(url)
  }
}


#' @title Enable Spatial Features in climasus4r
#' @description Checks for required spatial packages and attempts a robust installation if missing.
#' This function guides the user through system dependencies and automatically installs R packages.
#' @param lang Language for messages: "pt", "en", or "es".
#' @param verbose Logical. Should detailed messages be printed?
#' @noRd
enable_spatial <- function(lang = "pt", verbose = TRUE) {

  # --- 1. Multilingual Messages ---
  lang <- match.arg(lang, c("pt", "en", "es"))

  msg <- switch(
    lang,
    pt = list(
      title = "Ativando suporte espacial do climasus4r",
      missing = "Os seguintes pacotes espaciais nao estao instalados:",
      sys_deps = "Passo 1: Instalar dependencias de sistema (GDAL, GEOS, PROJ)",
      linux_apt = "Para Debian/Ubuntu, execute no terminal:",
      mac_brew = "Para macOS, use Homebrew no terminal:",
      r_pkgs = "Passo 2: Instalando pacotes R faltantes...",
      ok = "Todos os pacotes espaciais estao instalados e prontos para uso.",
      fail = "Falha ao instalar pacotes R. Verifique se as dependencias de sistema foram instaladas corretamente.",
      restart = "Apos a instalacao, reinicie o R e execute novamente sua funcao."
    ),
    en = list(
      title = "Enabling spatial support for climasus4r",
      missing = "The following spatial packages are missing:",
      sys_deps = "Step 1: Install system dependencies (GDAL, GEOS, PROJ)",
      linux_apt = "For Debian/Ubuntu, run in the terminal:",
      mac_brew = "For macOS, use Homebrew in the terminal:",
      r_pkgs = "Step 2: Installing missing R packages...",
      ok = "All spatial packages are installed and ready for use.",
      fail = "Failed to install R packages. Check if system dependencies were installed correctly.",
      restart = "After installation, restart R and rerun your spatial function."
    ),
    es = list(
      title = "Habilitando soporte espacial de climasus4r",
      missing = "Los siguientes paquetes espaciales no estan instalados:",
      sys_deps = "Paso 1: Instalar dependencias del sistema (GDAL, GEOS, PROJ)",
      linux_apt = "Para Debian/Ubuntu, ejecute en la terminal:",
      mac_brew = "Para macOS, use Homebrew en la terminal:",
      r_pkgs = "Paso 2: Instalando paquetes R faltantes...",
      ok = "Todos los paquetes espaciales estan instalados y listos para usar.",
      fail = "Fallo al instalar paquetes R. Verifique si las dependencias del sistema se instalaron correctamente.",
      restart = "Despues de la instalacion, reinicie R y ejecute nuevamente su funcion."
    )
  )

  spatial_pkgs <- c("sf", "geobr", "geocodebr", "sfarrow")

  # --- 2. Initial Check ---
  missing <- spatial_pkgs[
    !vapply(spatial_pkgs, requireNamespace, logical(1), quietly = TRUE)
  ]

  if (length(missing) == 0) {
    if (verbose) cli::cli_alert_success(msg$ok)
    return(invisible(TRUE))
  }

  # --- 3. Guide User for System Dependencies ---
  if (verbose) {
    cli::cli_h1(msg$title)
    cli::cli_alert_info(msg$missing)
    cli::cli_bullets(missing)
    cli::cli_h2(msg$sys_deps)
  }

  sys <- Sys.info()[["sysname"]]

  if (sys == "Linux") {
    if (verbose) cli::cli_alert_info(msg$linux_apt)
    cli::cli_code(
      "sudo apt update && sudo apt install -y libudunits2-dev libgdal-dev libgeos-dev libproj-dev libsqlite3-dev"
    )
  } else if (sys == "Darwin") {
    if (verbose) cli::cli_alert_info(msg$mac_brew)
    cli::cli_code("brew install gdal geos proj")
  } else {
    if (verbose) cli::cli_alert_info("Para seu sistema operacional, verifique a documentacao do pacote 'sf' para dependencias de sistema.")
  }

  # --- 4. Attempt R Package Installation ---
  if (verbose) cli::cli_h2(msg$r_pkgs)

  # Set Posit Package Manager (PPM) as primary repo for robust binary installation
  old_repos <- getOption("repos")
  options(repos = c(PPM = "https://packagemanager.posit.co/cran/latest", CRAN = "https://cloud.r-project.org"))

  tryCatch({
    utils::install.packages(missing, dependencies = TRUE)
  }, error = function(e) {
    if (verbose) cli::cli_alert_danger(c(msg$fail, "i" = e$message))
  })

  # Restore original repos
  options(repos = old_repos)

  # --- 5. Final Check ---
  missing_after_install <- spatial_pkgs[
    !vapply(spatial_pkgs, requireNamespace, logical(1), quietly = TRUE)
  ]

  if (length(missing_after_install) == 0) {
    if (verbose) cli::cli_alert_success(msg$ok)
    return(invisible(TRUE))
  } else {
    if (verbose) {
      cli::cli_alert_warning(msg$restart)
      cli::cli_alert_info(msg$missing)
      cli::cli_bullets(missing_after_install)
    }
    return(invisible(FALSE))
  }
}

#' @title Check Spatial Engine Status
#' @description Checks if required spatial packages are installed and attempts to enable them if missing.
#' @param lang Language for messages: "pt", "en", or "es".
#' @noRd
check_spatial <- function(lang = "pt") {

  required <- c("sf", "geobr", "geocodebr", "sfarrow")

  missing <- required[
    !vapply(required, requireNamespace, logical(1), quietly = TRUE)
  ]

  if (length(missing) > 0) {

    msg <- switch(
      lang,
      pt = "Recursos espaciais nao estao habilitados. Tentando ativar automaticamente...",
      en = "Spatial features are not enabled. Trying to enable automatically...",
      es = "Las funciones espaciales no estan habilitadas. Intentando activarlas automaticamente..."
    )

    cli::cli_alert_info(msg)

    # Call enable_spatial to guide user and attempt installation
    success <- enable_spatial(lang = lang, verbose = FALSE)

    if (!success) {
      cli::cli_alert_warning(
        switch(
          lang,
          pt = "Falha ao habilitar recursos espaciais. Siga as instrucoes acima para instalar as dependencias de sistema.",
          en = "Failed to enable spatial features. Follow the instructions above to install system dependencies.",
          es = "Fallo al habilitar las funciones espaciales. Siga las instrucciones anteriores para instalar las dependencias del sistema."
        )
      )
    }
  }

  invisible(TRUE)
}


#' @title Enable Arrow Engine for climasus4r
#' @description Checks for the 'arrow' package and attempts a robust installation if missing.
#' This function implements multiple installation strategies to handle the complexity of
#' the Arrow C++ library dependencies, especially on Linux systems.
#' @param lang Language for messages: "pt", "en", or "es".
#' @param verbose Logical. Should detailed messages be printed?
#' @importFrom utils capture.output
#' @noRd
enable_arrow <- function(
  lang = "pt",
  verbose = TRUE
) {
  # --- 1. Multilingual Messages ---
  if (!lang %in% c("pt", "en", "es")) {
    cli::cli_alert_warning("lang must be one of: 'pt', 'en', or 'es'")
  }

  msg <- switch(
    lang,
    pt = list(
      title = "Ativando motor Arrow do climasus4r",
      install_start = "Tentando instalar o pacote 'arrow' (infraestrutura de dados de alto desempenho)...",
      install_cran = "Tentativa 1: Instalacao padrao via CRAN...",
      install_not_cran = "Tentativa 2: Instalacao via binarios Apache (NOT_CRAN)...",
      install_rspm = "Tentativa 3: Instalacao via RStudio Package Manager (RSPM)...",
      install_manual = "Tentativa 4: Instalacao manual forcada (pode levar tempo)...",
      ok = "Arrow instalado e pronto para uso.",
      fail = "Falha critica ao instalar o pacote 'arrow'.",
      how = "Tente instalar manualmente com: install.packages('arrow'). Se o erro persistir, verifique as dependencias de sistema (libcurl, openssl)."
    ),
    en = list(
      title = "Enabling climasus4r Arrow engine",
      install_start = "Attempting to install 'arrow' package (high-performance data infrastructure)...",
      install_cran = "Attempt 1: Standard installation via CRAN...",
      install_not_cran = "Attempt 2: Installation via Apache binaries (NOT_CRAN)...",
      install_rspm = "Attempt 3: Installation via RStudio Package Manager (RSPM)...",
      install_manual = "Attempt 4: Forced manual installation (may take time)...",
      ok = "Arrow successfully installed and ready for use.",
      fail = "Critical failure to install 'arrow' package.",
      how = "Try installing manually with: install.packages('arrow'). If the error persists, check system dependencies (libcurl, openssl)."
    ),
    es = list(
      title = "Activando el motor Arrow de climasus4r",
      install_start = "Intentando instalar el paquete 'arrow' (infraestructura de datos de alto rendimiento)...",
      install_cran = "Intento 1: Instalacion estandar a traves de CRAN...",
      install_not_cran = "Intento 2: Instalacion a traves de binarios de Apache (NOT_CRAN)...",
      install_rspm = "Intento 3: Instalacion a traves de RStudio Package Manager (RSPM)...",
      install_manual = "Intento 4: Instalacion manual forzada (puede llevar tiempo)...",
      ok = "Arrow instalado correctamente y listo para usar.",
      fail = "Fallo critico al instalar el paquete 'arrow'.",
      how = "Intente instalarlo manualmente con: install.packages('arrow'). Si el error persiste, verifique las dependencias del sistema (libcurl, openssl)."
    )
  )

  if (verbose) {
    cli::cli_h1(msg$title)
  }

  # --- 2. Check if already installed ---
  if (requireNamespace("arrow", quietly = TRUE)) {
    if (verbose) {
      cli::cli_alert_success(msg$ok)
    }
    return(invisible(TRUE))
  }

  if (verbose) {
    cli::cli_alert_info(msg$install_start)
  }

  # --- 3. Installation Strategy (Try/Catch Block) ---

  # Helper function to check if installation was successful
  check_success <- function() requireNamespace("arrow", quietly = TRUE)

  # Wrapper: suppress all R-level output and warnings from install.packages().
  # Note: output from compiled sub-processes (R CMD INSTALL) cannot be redirected
  # from R; only suppressable via system-level redirects outside R's control.
  .quiet_install <- function(expr) {
    tmp <- tempfile()
    on.exit(unlink(tmp), add = TRUE)
    tryCatch(
      suppressWarnings(
        capture.output(force(expr), file = tmp, type = "output")
      ),
      error   = function(e) invisible(NULL),
      warning = function(w) invisible(NULL)
    )
  }

  # Attempt 1: Standard CRAN install (works on Windows/Mac, sometimes Linux)
  if (verbose) {
    cli::cli_alert_info(msg$install_cran)
  }
  .quiet_install(utils::install.packages("arrow"))
  if (check_success()) {
    if (verbose) {
      cli::cli_alert_success(msg$ok)
    }
    return(invisible(TRUE))
  }

  # Attempt 2: NOT_CRAN (Apache Binaries) - Best for many Linux distros
  if (verbose) {
    cli::cli_alert_info(msg$install_not_cran)
  }
  .quiet_install({
    Sys.setenv("NOT_CRAN" = "true")
    utils::install.packages("arrow")
    Sys.unsetenv("NOT_CRAN")
  })
  if (check_success()) {
    if (verbose) {
      cli::cli_alert_success(msg$ok)
    }
    return(invisible(TRUE))
  }

  # Attempt 3: RStudio Package Manager / R-Universe (pre-compiled binaries for Linux)
  if (verbose) {
    cli::cli_alert_info(msg$install_rspm)
  }
  .quiet_install(
    utils::install.packages(
      "arrow",
      repos = c("https://apache.r-universe.dev", "https://cloud.r-project.org")
    )
  )
  if (check_success()) {
    if (verbose) {
      cli::cli_alert_success(msg$ok)
    }
    return(invisible(TRUE))
  }

  # Attempt 4: Forced Source Build (Slowest, but most robust if system dependencies are met)
  if (verbose) {
    cli::cli_alert_info(msg$install_manual)
  }
  .quiet_install({
    Sys.setenv("LIBARROW_BINARY" = "false", "LIBARROW_MINIMAL" = "false")
    utils::install.packages("arrow")
    Sys.unsetenv("LIBARROW_BINARY")
    Sys.unsetenv("LIBARROW_MINIMAL")
  })
  if (check_success()) {
    if (verbose) {
      cli::cli_alert_success(msg$ok)
    }
    return(invisible(TRUE))
  }

  # --- 4. Final Failure ---
  cli::cli_alert_warning(c(msg$fail, "i" = msg$how))
}

#' @title Check Arrow Engine Status
#' @description Checks if the 'arrow' package is installed. Emits one quiet
#'   informational message when arrow is absent; does NOT attempt auto-install.
#'   Call `sus_install_deps()` or `enable_arrow()` explicitly to install arrow.
#' @param lang Language for messages: "pt", "en", or "es".
#' @noRd
check_arrow <- function(lang = "pt") {
  if (!requireNamespace("arrow", quietly = TRUE)) {
    msg <- switch(
      lang,
      pt = "Pacote 'arrow' nao disponivel. Usando backend tibble (compativel com todos os ambientes).",
      en = "Package 'arrow' not available. Using tibble backend (compatible with all environments).",
      es = "Paquete 'arrow' no disponible. Usando backend tibble (compatible con todos los entornos)."
    )
    cli::cli_alert_info(msg)
  }
  invisible(requireNamespace("arrow", quietly = TRUE))
}


#' Get UI messages in specified language
#'
#' Returns user interface messages in the specified language.
#'
#' @param lang Character. Language code: "pt", "es", or "en".
#'
#' @return A list of translated UI messages.
#' @keywords internal
#' @noRd
get_ui_messages <- function(lang = "en") {
  
  messages <- list(
    en = list(
      data_import_header = "Climasus4r Data Import",
      system = "System",
      states = "States",
      years = "Years",
      total_downloads = "Total downloads",
      parallel_enabled = "Parallel processing: ENABLED",
      workers = "workers",
      download_completed = "Download and combination completed successfully!",
      total_records = "Total records",
      total_columns = "Total columns",
      encoding_header = "Climasus4r Encoding Cleanup",
      checking_columns = "Checking text columns for encoding issues...",
      corrected_columns = "Corrected column(s)",
      affected_columns = "Affected columns",
      no_correction_needed = "All text columns have correct encoding. No corrections needed.",
      standardization_header = "Climasus4r Data Standardization",
      original_columns = "Original columns",
      original_records = "Original records",
      translated_columns = "Translated column names to",
      standardized_values = "Standardized values in categorical variable(s)",
      standardization_completed = "Standardization completed!",
      final_columns = "Final columns",
      filtering_header = "Climasus4r ICD-10 Filtering",
      icd_column = "ICD column",
      filter_codes = "Filter codes",
      match_type = "Match type",
      filtering_completed = "Filtering completed!",
      records_kept = "Records kept",
      records_removed = "Records removed",
      detected_system = "Detected health system"
    ),
    pt = list(
      data_import_header = "climasus4r Importa\u00e7\u00e3o de Dados",
      system = "Sistema",
      states = "Estados",
      years = "Anos",
      total_downloads = "Total de downloads",
      parallel_enabled = "Processamento paralelo: ATIVADO",
      workers = "trabalhadores",
      download_completed = "Download e combina\u00e7\u00e3o conclu\u00eddos com sucesso!",
      total_records = "Total de registros",
      total_columns = "Total de colunas",
      encoding_header = "climasus4r Limpeza de Codifica\u00e7\u00e3o",
      checking_columns = "Verificando colunas de texto para problemas de codifica\u00e7\u00e3o...",
      corrected_columns = "Coluna(s) corrigida(s)",
      affected_columns = "Colunas afetadas",
      no_correction_needed = "Todas as colunas de texto t\u00eam codifica\u00e7\u00e3o correta. Nenhuma corre\u00e7\u00e3o necess\u00e1ria.",
      standardization_header = "climasus4r Padroniza\u00e7\u00e3o de Dados",
      original_columns = "Colunas originais",
      original_records = "Registros originais",
      translated_columns = "Nomes de colunas traduzidos para",
      standardized_values = "Valores padronizados em vari\u00e1vel(is) categ\u00f3rica(s)",
      standardization_completed = "Padroniza\u00e7\u00e3o conclu\u00edda!",
      final_columns = "Colunas finais",
      filtering_header = "climasus4r Filtragem por CID-10",
      icd_column = "Coluna CID",
      filter_codes = "C\u00f3digos de filtro",
      match_type = "Tipo de correspond\u00eancia",
      filtering_completed = "Filtragem conclu\u00edda!",
      records_kept = "Registros mantidos",
      records_removed = "Registros removidos",
      detected_system = "Sistema de sau\u00eddde detectado"
    ),
    es = list(
      data_import_header = "climasus4r Importaci\u00f3n de Datos",
      system = "Sistema",
      states = "Estados",
      years = "A\u00f1os",
      total_downloads = "Total de descargas",
      parallel_enabled = "Procesamiento paralelo: ACTIVADO",
      workers = "trabajadores",
      download_completed = "\u00a1Descarga y combinaci\u00f3n completadas con \u00e9xito!",
      total_records = "Total de registros",
      total_columns = "Total de columnas",
      encoding_header = "climasus4r Limpieza de Codificaci\u00f3n",
      checking_columns = "Verificando columnas de texto para problemas de codificaci\u00f3n...",
      corrected_columns = "Columna(s) corregida(s)",
      affected_columns = "Columnas afectadas",
      no_correction_needed = "Todas las columnas de texto tienen codificaci\u00f3n correcta. No se necesitan correcciones.",
      standardization_header = "climasus4r Estandarizaci\u00f3n de Datos",
      original_columns = "Columnas originales",
      original_records = "Registros originales",
      translated_columns = "Nombres de columnas traducidos a",
      standardized_values = "Valores estandarizados en variable(s) categ\u00f3rica(s)",
      standardization_completed = "\u00a1Estandarizaci\u00f3n completada!",
      final_columns = "Columnas finales",
      filtering_header = "climasus4r Filtrado por CIE-10",
      icd_column = "Columna CIE",
      filter_codes = "C\u00f3digos de filtro",
      match_type = "Tipo de coincidencia",
      filtering_completed = "\u00a1Filtrado completado!",
      records_kept = "Registros mantenidos",
      records_removed = "Registros eliminados",
      detected_system = "Sistema de salud detectado"
    )
  )
  
  if (!lang %in% names(messages)) {
    warning(sprintf("Language '%s' not supported for UI messages. Defaulting to English.", lang))
    lang <- "en"
  }
  
  return(messages[[lang]])
}


#' Detect Health System from Data Frame
#'
#' Automatically detects which Brazilian health system (SIM, SINASC, SINAN, SIH, SIA, CNES)
#' the data frame belongs to based on characteristic columns. Works with both original
#' DATASUS column names and translated names (EN/PT/ES) from sus_data_standardize().
#'
#' @param df A data.frame containing SUS health data
#'
#' @return Character string with system name: "SIM", "SINASC", "SINAN", "SIH", "SIA", "CNES", or "UNKNOWN"
#'
#' @details
#' The function checks for characteristic columns in three languages:
#' - Original DATASUS names (uppercase, Portuguese)
#' - English translations (lowercase with underscores)
#' - Portuguese translations (lowercase with underscores)
#' - Spanish translations (lowercase with underscores)
#'
#' This ensures compatibility whether data has been processed through
#' sus_data_standardize() or not.
#'
#' @examples
#' \dontrun{
#' # With original DATASUS names
#' system <- detect_health_system(raw_sim_data)  # Returns "SIM"
#'
#' # With translated names (after sus_data_standardize)
#' standardized_data <- sus_data_standardize(raw_sim_data, lang = "en")
#' system <- detect_health_system(standardized_data)  # Still returns "SIM"
#' }
#' @keywords internal
#' @noRd
detect_health_system <- function(df) {
  cols <- names(df)
  
  # ============================================================================
  # SIM (Mortality System)
  # ============================================================================
  # Original: CAUSABAS, TIPOBITO, DTOBITO, LINHAA, LINHAB, etc.
  # EN: underlying_cause, death_type, death_date, cause_line_a, etc.
  # PT: causa_basica, tipo_obito, data_obito, linha_causa_a, etc.
  # ES: causa_basica, tipo_muerte, fecha_muerte, linea_causa_a, etc.
  
  sim_indicators <- c(
    # Original DATASUS
    "CAUSABAS", "TIPOBITO", "DTOBITO", "LINHAA", "LINHAB",
    # English
    "underlying_cause", "death_type", "death_date", "cause_line_a", "cause_line_b",
    # Portuguese
    "causa_basica", "tipo_obito", "data_obito", "linha_causa_a", "linha_causa_b",
    # Spanish
    "causa_basica", "tipo_muerte", "fecha_muerte", "linea_causa_a", "linea_causa_b"
  )
  
  if (sum(sim_indicators %in% cols) >= 2) {
    return("SIM")
  }
  
  # ============================================================================
  # SINASC (Live Births System)
  # ============================================================================
  # Original: LOCNASC, APGAR1, APGAR5, DTNASC, IDADEMAE
  # EN: birth_place, apgar_1min, apgar_5min, birth_date, mother_age
  # PT: local_nascimento, apgar_1min, apgar_5min, data_nascimento, idade_mae
  # ES: lugar_nacimiento, apgar_1min, apgar_5min, fecha_nacimiento, edad_madre
  
  sinasc_indicators <- c(
    # Original DATASUS
    "LOCNASC", "APGAR1", "APGAR5", "DTNASC", "IDADEMAE",
    # English
    "birth_place", "apgar_1min", "apgar_5min", "birth_date", "mother_age",
    # Portuguese
    "local_nascimento", "apgar_1min", "apgar_5min", "data_nascimento", "idade_mae",
    # Spanish
    "lugar_nacimiento", "apgar_1min", "apgar_5min", "fecha_nacimiento", "edad_madre"
  )
  
  if (sum(sinasc_indicators %in% cols) >= 2) {
    return("SINASC")
  }
  
  # ============================================================================
  # SINAN (Notifiable Diseases System)
  # ============================================================================
  # Original: DT_NOTIFIC, ID_AGRAVO, TP_NOT, DT_SIN_PRI
  # EN: notification_date, disease_code, notification_type, symptom_date
  # PT: data_notificacao, codigo_agravo, tipo_notificacao, data_sintomas
  # ES: fecha_notificacion, codigo_enfermedad, tipo_notificacion, fecha_sintomas
  
  sinan_indicators <- c(
    # Original DATASUS
    "DT_NOTIFIC", "ID_AGRAVO", "TP_NOT", "DT_SIN_PRI",
    # English
    "notification_date", "disease_code", "notification_type", "symptom_date",
    # Portuguese
    "data_notificacao", "codigo_agravo", "tipo_notificacao", "data_sintomas",
    # Spanish
    "fecha_notificacion", "codigo_enfermedad", "tipo_notificacion", "fecha_sintomas"
  )
  
  if (sum(sinan_indicators %in% cols) >= 2) {
    return("SINAN")
  }
  
  # ============================================================================
  # SIH (Hospital Admissions System)
  # ============================================================================
  # Original: N_AIH, DIAG_PRINC, QT_DIARIAS, DT_INTER, DT_SAIDA
  # EN: aih_number, primary_diagnosis, length_of_stay, admission_date, discharge_date
  # PT: numero_aih, diagnostico_principal, dias_internacao, data_internacao, data_saida
  # ES: numero_aih, diagnostico_principal, dias_internacion, fecha_internacion, fecha_alta
  
  sih_indicators <- c(
    # Original DATASUS
    "N_AIH", "DIAG_PRINC", "QT_DIARIAS", "DT_INTER", "DT_SAIDA", "SP_DTINTER", "SP_DTSAIDA",
    # English
    "aih_number", "primary_diagnosis", "length_of_stay", "admission_date", "discharge_date",
    # Portuguese
    "numero_aih", "diagnostico_principal", "dias_internacao", "data_internacao", "data_saida", "data_internacao_sp", "data_saida_sp",
    # Spanish
    "numero_aih", "diagnostico_principal", "dias_internacion", "fecha_internacion", "fecha_alta"
  )
  
  if (sum(sih_indicators %in% cols) >= 2) {
    return("SIH")
  }
  
  # ============================================================================
  # SIA (Outpatient System)
  # ============================================================================
  # Original: PA_PROC_ID, PA_CIDPRI, PA_AUTORIZ, PA_CBOCOD
  # EN: procedure_id, primary_icd, authorization_number, occupation_code
  # PT: codigo_procedimento, cid_principal, numero_autorizacao, codigo_ocupacao
  # ES: codigo_procedimiento, cie_principal, numero_autorizacion, codigo_ocupacion
  
  # APAC sub-types (AM = saude mental/autismo, AQ = quimioterapia, AR = radioterapia, AD = dialise)
  apac_indicators <- c("AP_PRIPAL", "AP_CODUNI", "AP_AUTORIZ", "AP_CIDPRI")
  if (sum(apac_indicators %in% cols) >= 2) {
    if (any(c("AM_PESO", "AM_ALTURA", "AM_GESTANT") %in% cols)) return("SIA-AM")
    if (any(c("AQ_CID10", "AQ_ESTADI", "AQ_MED01") %in% cols))  return("SIA-AQ")
    if (any(c("AR_CID10", "AR_ESTADI", "AR_SMRD") %in% cols))   return("SIA-AR")
    return("SIA-AD")
  }

  # RAAS Psicossocial
  ps_indicators <- c("SIT_RUA", "DESTINOPAC", "CNES_EXEC", "TP_DROGA")
  if (sum(ps_indicators %in% cols) >= 2) return("SIA-PS")

  sia_indicators <- c(
    # Original DATASUS
    "PA_PROC_ID", "PA_CIDPRI", "PA_AUTORIZ", "PA_CBOCOD",
    # English
    "procedure_id", "primary_icd", "authorization_number", "occupation_code",
    # Portuguese
    "codigo_procedimento", "cid_principal", "numero_autorizacao", "codigo_ocupacao",
    # Spanish
    "codigo_procedimiento", "cie_principal", "numero_autorizacion", "codigo_ocupacion"
  )

  if (sum(sia_indicators %in% cols) >= 2) {
    return("SIA")
  }
  
  # ============================================================================
  # CNES (Health Establishments Registry)
  # ============================================================================
  # Original: CNES, TP_UNID, NATUREZA, ESFERA_A
  # EN: cnes_code, facility_type, legal_nature, administrative_sphere
  # PT: codigo_cnes, tipo_unidade, natureza_juridica, esfera_administrativa
  # ES: codigo_cnes, tipo_unidad, naturaleza_juridica, esfera_administrativa
  
  cnes_indicators <- c(
    # Original DATASUS
    "CNES", "TP_UNID", "NATUREZA", "ESFERA_A",
    # English
    "cnes_code", "facility_type", "legal_nature", "administrative_sphere",
    # Portuguese
    "codigo_cnes", "tipo_unidade", "natureza_juridica", "esfera_administrativa",
    # Spanish
    "codigo_cnes", "tipo_unidad", "naturaleza_juridica", "esfera_administrativa"
  )
  
  if (sum(cnes_indicators %in% cols) >= 2) {
    return("CNES")
  }
  
  # ============================================================================
  # If no system detected
  # ============================================================================
  return("UNKNOWN")
}

# ============================================================================
# Helper function to get system description
# ============================================================================

#' Get Health System Description
#'
#' Returns a human-readable description of the health system in the specified language.
#'
#' @param system Character. System code ("SIM", "SINASC", "SINAN", "SIH", "SIA", "CNES")
#' @param lang Character. Language ("en", "pt", "es"). Default "en".
#'
#' @return Character string with system description
#'
#' @keywords internal
#' @noRd
get_system_description <- function(system, lang = "en") {
  
  descriptions <- list(
    SIM = list(
      en = "Mortality Information System (SIM)",
      pt = "Sistema de Informacoes sobre Mortalidade (SIM)",
      es = "Sistema de Informacion sobre Mortalidad (SIM)"
    ),
    SINASC = list(
      en = "Live Birth Information System (SINASC)",
      pt = "Sistema de Informacoes sobre Nascidos Vivos (SINASC)",
      es = "Sistema de Informacion sobre Nacidos Vivos (SINASC)"
    ),
    SINAN = list(
      en = "Notifiable Diseases Information System (SINAN)",
      pt = "Sistema de Informacao de Agravos de Notificacao (SINAN)",
      es = "Sistema de Informacion de Enfermedades de Notificacion (SINAN)"
    ),
    SIH = list(
      en = "Hospital Information System (SIH)",
      pt = "Sistema de Informacoes Hospitalares (SIH)",
      es = "Sistema de Informacion Hospitalaria (SIH)"
    ),
    SIA = list(
      en = "Outpatient Information System (SIA)",
      pt = "Sistema de Informacoes Ambulatoriais (SIA)",
      es = "Sistema de Informacion Ambulatoria (SIA)"
    ),
    CNES = list(
      en = "National Registry of Health Establishments (CNES)",
      pt = "Cadastro Nacional de Estabelecimentos de Saude (CNES)",
      es = "Registro Nacional de Establecimientos de Salud (CNES)"
    ),
    UNKNOWN = list(
      en = "Unknown system",
      pt = "Sistema desconhecido",
      es = "Sistema desconocido"
    )
  )
  
  if (system %in% names(descriptions)) {
    return(descriptions[[system]][[lang]])
  } else {
    return(descriptions[["UNKNOWN"]][[lang]])
  }
}
# Additional helper functions for cache management

#' Clear the Climasus4r cache
#'
#' Deletes cached data files (`.parquet`, `.rds`, `.dbf`, `.shp`, `.gpkg`,
#' `.geojson`, `.csv`, `.txt`) found in `cache_dir` and its sub-folders (the search is
#' recursive), including the downloads of [sus_data_import()] stored in
#' `~/.climasus4r_cache/data` (Parquet files of the arrow backend in its `raw`
#' sub-folder).
#'
#' @param cache_dir Character scalar, cache directory to clear. Default
#'   `"~/.climasus4r_cache"`. A non-existent directory is reported and nothing
#'   is done.
#' @param older_than_days Numeric scalar, e.g. `30`. Only files whose age in days
#'   exceeds this value are deleted. `NULL` (default) clears all matching files.
#' @param verbose Logical scalar, default `TRUE`. Print what will be deleted;
#'   in an interactive session (and only when `verbose = TRUE`) you are asked
#'   to confirm.
#'
#' @return Invisibly, the number of files deleted, or `NULL` if nothing was
#'   deleted (missing directory, no files or none matching, or cancelled).
#'
#' @seealso [sus_cache_info()], [sus_data_import()]
#'
#' @importFrom stats median sd quantile
#' @export
#'
#' @examples
#' \dontrun{
#' # Clear all cache
#' sus_cache_clear()
#'
#' # Clear only files older than 90 days
#' sus_cache_clear(older_than_days = 90)
#' }
sus_cache_clear <- function(cache_dir = "~/.climasus4r_cache", 
                                 older_than_days = NULL,
                                 verbose = TRUE) {
  
  cache_dir <- path.expand(cache_dir)
  
  if (!fs::dir_exists(cache_dir)) {
    if (verbose) cli::cli_alert_info("Cache directory does not exist: {cache_dir}")
    return(invisible(NULL))
  }
 
  cache_files <- list.files(cache_dir, pattern =  "\\.(parquet|rds|dbf|shp|gpkg|geojson|csv|txt)$", full.names = TRUE, ignore.case = TRUE, recursive = TRUE)
  
  if (length(cache_files) == 0) {
    if (verbose) cli::cli_alert_info("No cache files found in {cache_dir}")
    return(invisible(NULL))
  }
  
  if (!is.null(older_than_days)) {
    file_info <- fs::file_info(cache_files)
    file_age <- difftime(Sys.time(), file_info$modification_time, units = "days")
    files_to_delete <- cache_files[file_age > older_than_days]
  } else {
    files_to_delete <- cache_files
  }
  
  if (length(files_to_delete) == 0) {
    if (verbose) cli::cli_alert_info("No files match the criteria for deletion.")
    return(invisible(NULL))
  }
  
  total_size <- sum(file.info(files_to_delete)$size, na.rm = TRUE)
  
  if (verbose) {
    cli::cli_alert_info("Clearing cache: {cache_dir}")
    cli::cli_alert_info("Files to delete: {length(files_to_delete)}")
    cli::cli_alert_info("Total size: {format(total_size, big.mark = ',')} bytes")
    
    if (interactive()) {
      proceed <- utils::menu(
        c("Yes", "No"),
        title = paste("Are you sure you want to delete", length(files_to_delete), "files?")
      )
      if (proceed != 1) {
        cli::cli_alert_info("Cache clearing cancelled.")
        return(invisible(NULL))
      }
    }
  }
  
  unlink(files_to_delete)
  
  if (verbose) {
    cli::cli_alert_success("Successfully cleared {length(files_to_delete)} cache files.")
  }
  
  return(invisible(length(files_to_delete)))
}

#' Get cache information
#'
#' Summarises the cached data files inside `cache_dir` and its sub-folders
#' (same file types as [sus_cache_clear()]; recursive).
#'
#' @param cache_dir Character scalar, cache directory to inspect. Default
#'   `"~/.climasus4r_cache"`. The import cache lives in the `data` (and
#'   `data/raw`) sub-folders, which are searched recursively.
#' @param verbose Logical scalar, default `TRUE`. Print the summary.
#'
#' @return A list with `exists` (logical), `cache_dir`, `file_count`,
#'   `total_size` (bytes), and, when files exist, `newest_file`, `oldest_file`
#'   (modification times), `avg_file_size` and `median_file_size`. For a missing
#'   directory only `exists = FALSE`, `cache_dir`, `file_count = 0` and
#'   `total_size = 0` are returned.
#'
#' @seealso [sus_cache_clear()]
#' @export
#'
#' @examples
#' \dontrun{
#' cache_info <- sus_cache_info()
#' }
sus_cache_info <- function(cache_dir = "~/.climasus4r_cache", 
                                    verbose = TRUE) {
  
  cache_dir <- path.expand(cache_dir)
  
  if (!fs::dir_exists(cache_dir)) {
    if (verbose) cli::cli_alert_info("Cache directory does not exist: {cache_dir}")
    return(list(
      exists = FALSE,
      cache_dir = cache_dir,
      file_count = 0,
      total_size = 0
    ))
  }
  
  cache_files <- list.files(cache_dir, pattern =  "\\.(parquet|rds|dbf|shp|gpkg|geojson|csv|txt)$", full.names = TRUE, ignore.case = TRUE, recursive = TRUE)
  
  if (length(cache_files) == 0) {
    cache_stats <- list(
      exists = TRUE,
      cache_dir = cache_dir,
      file_count = 0,
      total_size = 0,
      newest_file = NA,
      oldest_file = NA
    )
  } else {
    file_info <- fs::file_info(cache_files)
    
    cache_stats <- list(
      exists = TRUE,
      cache_dir = cache_dir,
      file_count = length(cache_files),
      total_size = sum(file_info$size, na.rm = TRUE),
      newest_file = max(file_info$modification_time, na.rm = TRUE),
      oldest_file = min(file_info$modification_time, na.rm = TRUE),
      avg_file_size = mean(file_info$size, na.rm = TRUE),
      median_file_size = median(file_info$size, na.rm = TRUE)
    )
    
    # Parse file names to get system distribution
    file_names <- basename(cache_files)
    if (verbose) {
      cli::cli_h2("Cache Information")
      cli::cli_alert_info("Cache directory: {cache_dir}")
      cli::cli_alert_info("Total files: {cache_stats$file_count}")
      cli::cli_alert_info("Total size: {format(cache_stats$total_size, big.mark = ',')} bytes")
      cli::cli_alert_info("Oldest file: {cache_stats$oldest_file}")
      cli::cli_alert_info("Newest file: {cache_stats$newest_file}")
    }
  }
  
  return(cache_stats)
}


#' Internal ICD-10 Disease Groups Dictionary
#' 
#' This internal object contains comprehensive disease group classifications
#' organized by epidemiological relevance and climate sensitivity.
#' 
#' @keywords internal
#' @noRd

.icd_disease_groups <- list(

  # ============================================================================
  # CHAPTER I: INFECTIOUS AND PARASITIC DISEASES (A00-B99)
  # ============================================================================

  # --- Climate-Sensitive Infectious Diseases ---

  diarrheal = list(
    codes = c("A00-A09"),
    label = list(
      pt = "Doencas diarreicas",
      en = "Diarrheal diseases",
      es = "Enfermedades diarreicas"
    ),
    description = list(
      pt = "Doencas infecciosas intestinais incluindo colera, febre tifoide, shigelose",
      en = "Intestinal infectious diseases including cholera, typhoid, shigellosis",
      es = "Enfermedades infecciosas intestinales incluyendo colera, fiebre tifoidea, shigelosis"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation", "flooding")
  ),

  tuberculosis = list(
    codes = c("A15-A19"),
    label = list(
      pt = "Tuberculose",
      en = "Tuberculosis",
      es = "Tuberculosis"
    ),
    description = list(
      pt = "Tuberculose respiratoria e outras formas",
      en = "Respiratory and other forms of tuberculosis",
      es = "Tuberculosis respiratoria y otras formas"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "humidity", "seasonality")
  ),

  zoonotic_bacterial = list(
    codes = c("A20-A28"),
    label = list(
      pt = "Zoonoses bacterianas",
      en = "Bacterial zoonoses",
      es = "Zoonosis bacterianas"
    ),
    description = list(
      pt = "Peste, tularemia, antraz, leptospirose",
      en = "Plague, tularemia, anthrax, leptospirosis",
      es = "Peste, tularemia, antrax, leptospirosis"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("precipitation", "flooding", "temperature")
  ),

  leptospirosis = list(
    codes = c("A27"),
    label = list(
      pt = "Leptospirose",
      en = "Leptospirosis",
      es = "Leptospirosis"
    ),
    description = list(
      pt = "Leptospirose (doenca de Weil)",
      en = "Leptospirosis (Weil's disease)",
      es = "Leptospirosis (enfermedad de Weil)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("precipitation", "flooding")
  ),

  hansen = list(
    codes = c("A30"),
    label = list(
      pt = "Hanseniase",
      en = "Leprosy",
      es = "Lepra"
    ),
    description = list(
      pt = "Hanseniase (lepra)",
      en = "Leprosy (Hansen's disease)",
      es = "Lepra (enfermedad de Hansen)"
    ),
    climate_sensitive = FALSE,
    climate_factors = NULL
  ),

  vector_borne = list(
    codes = c("A75-A79", "A90-A99"),
    label = list(
      pt = "Doencas transmitidas por vetores",
      en = "Vector-borne diseases",
      es = "Enfermedades transmitidas por vectores"
    ),
    description = list(
      pt = "Dengue, febre amarela, zika, chikungunya, malaria",
      en = "Dengue, yellow fever, zika, chikungunya, malaria",
      es = "Dengue, fiebre amarilla, zika, chikungunya, malaria"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation", "humidity")
  ),

  dengue = list(
    codes = c("A90", "A91"),
    label = list(
      pt = "Dengue",
      en = "Dengue",
      es = "Dengue"
    ),
    description = list(
      pt = "Dengue classica e hemorragica",
      en = "Classic and hemorrhagic dengue",
      es = "Dengue clasico y hemorragico"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation", "humidity")
  ),

  chikungunya = list(
    codes = c("A92.0"),
    label = list(
      pt = "Chikungunya",
      en = "Chikungunya",
      es = "Chikungunya"
    ),
    description = list(
      pt = "Febre de chikungunya",
      en = "Chikungunya fever",
      es = "Fiebre de chikungunya"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation")
  ),

  zika = list(
    codes = c("A92.5", "P35.4", "Q02"),
    label = list(
      pt = "Zika e complicacoes",
      en = "Zika and complications",
      es = "Zika y complicaciones"
    ),
    description = list(
      pt = "Zika virus e microcefalia associada",
      en = "Zika virus and associated microcephaly",
      es = "Virus Zika y microcefalia asociada"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation")
  ),

  yellow_fever = list(
    codes = c("A95"),
    label = list(
      pt = "Febre amarela",
      en = "Yellow fever",
      es = "Fiebre amarilla"
    ),
    description = list(
      pt = "Febre amarela silvestre e urbana",
      en = "Sylvatic and urban yellow fever",
      es = "Fiebre amarilla selvatica y urbana"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation", "deforestation")
  ),

  malaria = list(
    codes = c("B50-B54"),
    label = list(
      pt = "Malaria",
      en = "Malaria",
      es = "Malaria"
    ),
    description = list(
      pt = "Malaria por Plasmodium",
      en = "Malaria by Plasmodium",
      es = "Malaria por Plasmodium"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation", "humidity")
  ),

  leishmaniasis = list(
    codes = c("B55"),
    label = list(
      pt = "Leishmaniose",
      en = "Leishmaniasis",
      es = "Leishmaniasis"
    ),
    description = list(
      pt = "Leishmaniose visceral e cutanea",
      en = "Visceral and cutaneous leishmaniasis",
      es = "Leishmaniasis visceral y cutanea"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "humidity", "deforestation")
  ),

  chagas = list(
    codes = c("B57"),
    label = list(
      pt = "Doenca de Chagas",
      en = "Chagas disease",
      es = "Enfermedad de Chagas"
    ),
    description = list(
      pt = "Doenca de Chagas (tripanossomiase americana)",
      en = "Chagas disease (American trypanosomiasis)",
      es = "Enfermedad de Chagas (tripanosomiasis americana)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "housing_conditions")
  ),

  schistosomiasis = list(
    codes = c("B65"),
    label = list(
      pt = "Esquistossomose",
      en = "Schistosomiasis",
      es = "Esquistosomiasis"
    ),
    description = list(
      pt = "Esquistossomose (barriga d'agua)",
      en = "Schistosomiasis (bilharzia)",
      es = "Esquistosomiasis (bilharzia)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("water_availability", "temperature")
  ),

  helminthiasis = list(
    codes = c("B65-B83"),
    label = list(
      pt = "Helmintiases",
      en = "Helminthiases",
      es = "Helmintiasis"
    ),
    description = list(
      pt = "Infeccoes por helmintos (vermes)",
      en = "Helminth infections (worms)",
      es = "Infecciones por helmintos (gusanos)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "humidity", "sanitation")
  ),

  # ============================================================================
  # CHAPTER II: NEOPLASMS (C00-D48)
  # ============================================================================

  skin_cancer = list(
    codes = c("C43-C44"),
    label = list(
      pt = "Cancer de pele",
      en = "Skin cancer",
      es = "Cancer de piel"
    ),
    description = list(
      pt = "Melanoma e outros canceres de pele",
      en = "Melanoma and other skin cancers",
      es = "Melanoma y otros canceres de piel"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("uv_radiation", "temperature")
  ),

  respiratory_cancer = list(
    codes = c("C30-C39"),
    label = list(
      pt = "Cancer respiratorio",
      en = "Respiratory cancer",
      es = "Cancer respiratorio"
    ),
    description = list(
      pt = "Cancer de pulmao, bronquios e traqueia",
      en = "Lung, bronchus, and trachea cancer",
      es = "Cancer de pulmon, bronquios y traquea"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("air_pollution")
  ),

  # ============================================================================
  # CHAPTER IV: ENDOCRINE, NUTRITIONAL AND METABOLIC DISEASES (E00-E90)
  # ============================================================================

  diabetes = list(
    codes = c("E10-E14"),
    label = list(
      pt = "Diabetes mellitus",
      en = "Diabetes mellitus",
      es = "Diabetes mellitus"
    ),
    description = list(
      pt = "Diabetes tipo 1, tipo 2 e outras formas",
      en = "Type 1, type 2, and other forms of diabetes",
      es = "Diabetes tipo 1, tipo 2 y otras formas"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves")
  ),

  malnutrition = list(
    codes = c("E40-E46"),
    label = list(
      pt = "Desnutricao",
      en = "Malnutrition",
      es = "Desnutricion"
    ),
    description = list(
      pt = "Desnutricao proteico-calorica",
      en = "Protein-energy malnutrition",
      es = "Desnutricion proteico-energetica"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("drought", "food_security")
  ),

  # ============================================================================
  # CHAPTER V: MENTAL AND BEHAVIORAL DISORDERS (F00-F99)
  # ============================================================================

  mental_disorders = list(
    codes = c("F00-F99"),
    label = list(
      pt = "Transtornos mentais e comportamentais",
      en = "Mental and behavioral disorders",
      es = "Trastornos mentales y del comportamiento"
    ),
    description = list(
      pt = "Capitulo V da CID-10, abrangendo todos os transtornos mentais, incluindo depressao, ansiedade, esquizofrenia e transtornos por uso de substancias.",
      en = "Chapter V of ICD-10, covering all mental disorders, including depression, anxiety, schizophrenia, and substance use disorders.",
      es = "Capitulo V de la CIE-10, que abarca todos los trastornos mentales, incluyendo depresion, ansiedad, esquizofrenia y trastornos por uso de sustancias."
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature_extremes", "heat_waves", "natural_disasters", "seasonal_changes", "air_pollution"),
    data_sources = list(
      primary = c("SIH", "SIA", "SIM"),
      notes = list(
        pt = "Dados de transtornos mentais podem ser encontrados no SIH (internacoes), SIA (atendimentos ambulatoriais) e SIM (mortalidade por suicidio, que e uma consequencia, mas registrada em outro capitulo).",
        en = "Mental health data can be found in SIH (hospitalizations), SIA (outpatient care), and SIM (suicide mortality, which is a consequence but registered in another chapter).",
        es = "Los datos de salud mental se pueden encontrar en SIH (hospitalizaciones), SIA (atencion ambulatoria) y SIM (mortalidad por suicidio, que es una consecuencia pero registrada en otro capitulo)."
      )
    ),
    research_notes = list(
      pt = "Transtornos mentais sao altamente sensiveis a fatores climaticos como ondas de calor (aumento de agitacao, suicidios), desastres naturais (TEPT), variacoes sazonais (depressao sazonal) e poluicao do ar (inflamacao neural).",
      en = "Mental disorders are highly sensitive to climate factors such as heat waves (increased agitation, suicides), natural disasters (PTSD), seasonal variations (seasonal depression), and air pollution (neural inflammation).",
      es = "Los trastornos mentales son altamente sensibles a factores climaticos como olas de calor (aumento de agitacion, suicidios), desastres naturales (TEPT), variaciones estacionales (depresion estacional) y contaminacion del aire (inflamacion neural)."
    )
  ),

  climate_sensitive_mental_disorders = list(
    codes = c("F30-F33", "F41", "F43", "F50"),
    label = list(
      pt = "Transtornos mentais sensiveis ao clima",
      en = "Climate-sensitive mental disorders",
      es = "Trastornos mentales sensibles al clima"
    ),
    description = list(
      pt = "Subconjunto de transtornos mentais com forte evidencia de sensibilidade a fatores climaticos: transtornos do humor (depressao, bipolar), ansiedade, reacao ao estresse e transtornos alimentares.",
      en = "Subset of mental disorders with strong evidence of sensitivity to climate factors: mood disorders (depression, bipolar), anxiety, stress-related disorders, and eating disorders.",
      es = "Subconjunto de trastornos mentales con fuerte evidencia de sensibilidad a factores climaticos: trastornos del humor (depresion, bipolar), ansiedad, trastornos relacionados con el estres y trastornos alimentarios."
    ),
    climate_sensitive = TRUE,
    climate_factors = c("heat_waves", "seasonal_light_changes", "natural_disasters", "air_pollution", "temperature_variability"),
    notes = list(
      pt = "Inclui: Transtornos do humor (F30-F33), Transtornos de ansiedade (F41), Reacao ao estresse grave (F43), Transtornos alimentares (F50).",
      en = "Includes: Mood disorders (F30-F33), Anxiety disorders (F41), Reaction to severe stress (F43), Eating disorders (F50).",
      es = "Incluye: Trastornos del humor (F30-F33), Trastornos de ansiedad (F41), Reaccion al estres grave (F43), Trastornos alimentarios (F50)."
    )
  ),

  # ============================================================================
  # CHAPTER IX: CIRCULATORY SYSTEM (I00-I99)
  # ============================================================================

  cardiovascular = list(
    codes = c("I00-I99"),
    label = list(
      pt = "Doencas cardiovasculares",
      en = "Cardiovascular diseases",
      es = "Enfermedades cardiovasculares"
    ),
    description = list(
      pt = "Todas as doencas do aparelho circulatorio",
      en = "All diseases of the circulatory system",
      es = "Todas las enfermedades del sistema circulatorio"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves", "cold_spells")
  ),

  ischemic_heart = list(
    codes = c("I20-I25"),
    label = list(
      pt = "Doencas isquemicas do coracao",
      en = "Ischemic heart diseases",
      es = "Enfermedades isquemicas del corazon"
    ),
    description = list(
      pt = "Infarto, angina e outras doencas isquemicas",
      en = "Myocardial infarction, angina, and other ischemic diseases",
      es = "Infarto de miocardio, angina y otras enfermedades isquemicas"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves", "cold_spells", "air_pollution")
  ),

  acute_myocardial_infarction = list(
    codes = c("I21-I22"),
    label = list(
      pt = "Infarto agudo do miocardio",
      en = "Acute myocardial infarction",
      es = "Infarto agudo de miocardio"
    ),
    description = list(
      pt = "Infarto do miocardio",
      en = "Heart attack",
      es = "Ataque cardiaco"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "air_pollution")
  ),

  cerebrovascular = list(
    codes = c("I60-I69"),
    label = list(
      pt = "Doencas cerebrovasculares",
      en = "Cerebrovascular diseases",
      es = "Enfermedades cerebrovasculares"
    ),
    description = list(
      pt = "AVC, hemorragia cerebral e outras",
      en = "Stroke, cerebral hemorrhage, and others",
      es = "Accidente cerebrovascular, hemorragia cerebral y otras"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves", "cold_spells")
  ),

  stroke = list(
    codes = c("I63-I64"),
    label = list(
      pt = "Acidente vascular cerebral",
      en = "Stroke",
      es = "Accidente cerebrovascular"
    ),
    description = list(
      pt = "AVC isquemico e nao especificado",
      en = "Ischemic and unspecified stroke",
      es = "ACV isquemico y no especificado"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "air_pollution")
  ),

  hypertension = list(
    codes = c("I10-I15"),
    label = list(
      pt = "Hipertensao arterial",
      en = "Hypertension",
      es = "Hipertension arterial"
    ),
    description = list(
      pt = "Hipertensao essencial e secundaria",
      en = "Essential and secondary hypertension",
      es = "Hipertension esencial y secundaria"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves")
  ),

  # ============================================================================
  # CHAPTER X: RESPIRATORY SYSTEM (J00-J99)
  # ============================================================================

  respiratory = list(
    codes = c("J00-J99"),
    label = list(
      pt = "Doencas respiratorias",
      en = "Respiratory diseases",
      es = "Enfermedades respiratorias"
    ),
    description = list(
      pt = "Todas as doencas do aparelho respiratorio",
      en = "All diseases of the respiratory system",
      es = "Todas las enfermedades del sistema respiratorio"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "air_pollution", "humidity", "seasonality")
  ),

  acute_respiratory = list(
    codes = c("J00-J06", "J20-J22"),
    label = list(
      pt = "Infeccoes respiratorias agudas",
      en = "Acute respiratory infections",
      es = "Infecciones respiratorias agudas"
    ),
    description = list(
      pt = "Resfriado, gripe, bronquite aguda",
      en = "Common cold, flu, acute bronchitis",
      es = "Resfriado comun, gripe, bronquitis aguda"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "humidity", "seasonality")
  ),

  influenza_pneumonia = list(
    codes = c("J09-J18"),
    label = list(
      pt = "Influenza e pneumonia",
      en = "Influenza and pneumonia",
      es = "Influenza y neumonia"
    ),
    description = list(
      pt = "Gripe e pneumonia",
      en = "Flu and pneumonia",
      es = "Gripe y neumonia"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "humidity", "seasonality")
  ),

  pneumonia = list(
    codes = c("J12-J18"),
    label = list(
      pt = "Pneumonia",
      en = "Pneumonia",
      es = "Neumonia"
    ),
    description = list(
      pt = "Pneumonia viral, bacteriana e nao especificada",
      en = "Viral, bacterial, and unspecified pneumonia",
      es = "Neumonia viral, bacteriana y no especificada"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "humidity", "air_pollution")
  ),

  asthma = list(
    codes = c("J45-J46"),
    label = list(
      pt = "Asma",
      en = "Asthma",
      es = "Asma"
    ),
    description = list(
      pt = "Asma e estado de mal asmatico",
      en = "Asthma and status asthmaticus",
      es = "Asma y estado asmatico"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("air_pollution", "temperature", "humidity", "allergens")
  ),

  copd = list(
    codes = c("J40-J44"),
    label = list(
      pt = "DPOC",
      en = "COPD",
      es = "EPOC"
    ),
    description = list(
      pt = "Doenca pulmonar obstrutiva cronica",
      en = "Chronic obstructive pulmonary disease",
      es = "Enfermedad pulmonar obstructiva cronica"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("air_pollution", "temperature")
  ),

  # ============================================================================
  # CHAPTER XI: DIGESTIVE SYSTEM (K00-K93)
  # ============================================================================

  digestive = list(
    codes = c("K00-K93"),
    label = list(
      pt = "Doencas digestivas",
      en = "Digestive diseases",
      es = "Enfermedades digestivas"
    ),
    description = list(
      pt = "Doencas do aparelho digestivo",
      en = "Diseases of the digestive system",
      es = "Enfermedades del sistema digestivo"
    ),
    climate_sensitive = FALSE,
    climate_factors = NULL
  ),

  # ============================================================================
  # CHAPTER XII: SKIN AND SUBCUTANEOUS TISSUE (L00-L99)
  # ============================================================================

  skin_infections = list(
    codes = c("L00-L08"),
    label = list(
      pt = "Infeccoes de pele",
      en = "Skin infections",
      es = "Infecciones de piel"
    ),
    description = list(
      pt = "Infeccoes bacterianas e virais da pele",
      en = "Bacterial and viral skin infections",
      es = "Infecciones bacterianas y virales de la piel"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "humidity")
  ),

  # ============================================================================
  # CHAPTER XIV: GENITOURINARY SYSTEM (N00-N99)
  # ============================================================================

  renal = list(
    codes = c("N00-N29"),
    label = list(
      pt = "Doencas renais",
      en = "Renal diseases",
      es = "Enfermedades renales"
    ),
    description = list(
      pt = "Doencas dos rins e vias urinarias",
      en = "Diseases of kidneys and urinary tract",
      es = "Enfermedades de rinones y vias urinarias"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "dehydration")
  ),

  # ============================================================================
  # CHAPTER XV: PREGNANCY, CHILDBIRTH AND PUERPERIUM (O00-O99)
  # ============================================================================

  pregnancy_complications = list(
    codes = c("O00-O99"),
    label = list(
      pt = "Complicacoes da gravidez",
      en = "Pregnancy complications",
      es = "Complicaciones del embarazo"
    ),
    description = list(
      pt = "Complicacoes da gravidez, parto e puerperio",
      en = "Complications of pregnancy, childbirth, and puerperium",
      es = "Complicaciones del embarazo, parto y puerperio"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves")
  ),

  # ============================================================================
  # CHAPTER XVI: PERINATAL PERIOD (P00-P96)
  # ============================================================================

  perinatal = list(
    codes = c("P00-P96"),
    label = list(
      pt = "Afeccoes perinatais",
      en = "Perinatal conditions",
      es = "Afecciones perinatales"
    ),
    description = list(
      pt = "Afeccoes originadas no periodo perinatal",
      en = "Conditions originating in the perinatal period",
      es = "Afecciones originadas en el periodo perinatal"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves")
  ),

  # ============================================================================
  # CHAPTER XVII: CONGENITAL MALFORMATIONS (Q00-Q99)
  # ============================================================================

  congenital = list(
    codes = c("Q00-Q99"),
    label = list(
      pt = "Malformacoes congenitas",
      en = "Congenital malformations",
      es = "Malformaciones congenitas"
    ),
    description = list(
      pt = "Malformacoes congenitas, deformidades e anomalias cromossomicas",
      en = "Congenital malformations, deformations, and chromosomal abnormalities",
      es = "Malformaciones congenitas, deformaciones y anomalias cromosomicas"
    ),
    climate_sensitive = FALSE,
    climate_factors = NULL
  ),

  microcephaly = list(
    codes = c("Q02"),
    label = list(
      pt = "Microcefalia",
      en = "Microcephaly",
      es = "Microcefalia"
    ),
    description = list(
      pt = "Microcefalia (associada a Zika)",
      en = "Microcephaly (Zika-associated)",
      es = "Microcefalia (asociada a Zika)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation")
  ),

  # ============================================================================
  # CHAPTER XVIII: ILL-DEFINED CONDITIONS (R00-R99)
  # ============================================================================

  ill_defined = list(
    codes = c("R00-R99"),
    label = list(
      pt = "Sintomas mal definidos",
      en = "Ill-defined symptoms",
      es = "Sintomas mal definidos"
    ),
    description = list(
      pt = "Sintomas, sinais e achados anormais",
      en = "Symptoms, signs, and abnormal findings",
      es = "Sintomas, signos y hallazgos anormales"
    ),
    climate_sensitive = FALSE,
    climate_factors = NULL
  ),

  # ============================================================================
  # CHAPTER XIX: INJURIES (S00-T98)
  # ============================================================================

  injuries = list(
    codes = c("S00-T98"),
    label = list(
      pt = "Lesoes e envenenamentos",
      en = "Injuries and poisonings",
      es = "Lesiones y envenenamientos"
    ),
    description = list(
      pt = "Lesoes, envenenamentos e outras causas externas",
      en = "Injuries, poisonings, and other external causes",
      es = "Lesiones, envenenamientos y otras causas externas"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("extreme_weather", "flooding", "heatwaves")
  ),

  # ============================================================================
  # CHAPTER XX: EXTERNAL CAUSES (V01-Y98)
  # ============================================================================

  transport_accidents = list(
    codes = c("V01-V99"),
    label = list(
      pt = "Acidentes de transporte",
      en = "Transport accidents",
      es = "Accidentes de transporte"
    ),
    description = list(
      pt = "Acidentes de transito e transporte",
      en = "Traffic and transport accidents",
      es = "Accidentes de trafico y transporte"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("extreme_weather", "flooding")
  ),

  drowning = list(
    codes = c("W65-W74"),
    label = list(
      pt = "Afogamento",
      en = "Drowning",
      es = "Ahogamiento"
    ),
    description = list(
      pt = "Afogamento e submersao",
      en = "Drowning and submersion",
      es = "Ahogamiento y sumersion"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("flooding", "precipitation")
  ),

  heat_exposure = list(
    codes = c("X30"),
    label = list(
      pt = "Exposicao ao calor",
      en = "Heat exposure",
      es = "Exposicion al calor"
    ),
    description = list(
      pt = "Exposicao ao calor natural excessivo",
      en = "Exposure to excessive natural heat",
      es = "Exposicion a calor natural excesivo"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves")
  ),

  cold_exposure = list(
    codes = c("X31"),
    label = list(
      pt = "Exposicao ao frio",
      en = "Cold exposure",
      es = "Exposicion al frio"
    ),
    description = list(
      pt = "Exposicao ao frio natural excessivo",
      en = "Exposure to excessive natural cold",
      es = "Exposicion a frio natural excesivo"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "cold_spells")
  ),

  natural_disasters = list(
    codes = c("X36-X39"),
    label = list(
      pt = "Desastres naturais",
      en = "Natural disasters",
      es = "Desastres naturales"
    ),
    description = list(
      pt = "Vitimas de raios, terremotos, inundacoes, , tempestades",
      en = "Victims of lightning, earthquakes, floods, storms",
      es = "Victimas de rayos, terremotos, inundaciones, tormentas"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("extreme_weather", "precipitation", "flooding")
  ),

  suicide_self_harm = list(
    codes = c("X60-X84", "Y87.0"),
    label = list(
      pt = "Suicidio e autolesao",
      en = "Suicide and self-harm",
      es = "Suicidio y autolesion"
    ),
    description = list(
      pt = "Lesoes autoprovocadas intencionalmente e suicidio (CID-10 capitulo XX)",
      en = "Intentional self-harm and suicide (ICD-10 chapter XX)",
      es = "Lesiones autoinfligidas intencionalmente y suicidio (CID-10 capitulo XX)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature_extremes", "seasonality", "sunlight_exposure", "heat_waves", "natural_disasters"),
    research_notes = list(
      pt = "Taxas de suicidio mostram correlacao com variacoes sazonais (maior incidencia na primavera), ondas de calor (aumento de impulsividade) e eventos climaticos extremos (perdas economicas e sociais).",
      en = "Suicide rates show correlation with seasonal variations (higher incidence in spring), heat waves (increased impulsivity) and extreme weather events (economic and social losses).",
      es = "Las tasas de suicidio muestran correlacion con variaciones estacionales (mayor incidencia en primavera), olas de calor (aumento de impulsividad) y eventos climaticos extremos (perdidas economicas y sociales)."
    )
  ),

  # ============================================================================
  # SPECIAL CLIMATE-HEALTH GROUPS
  # ============================================================================

  heat_related = list(
    codes = c("E86", "T67", "X30"),
    label = list(
      pt = "Doencas relacionadas ao calor",
      en = "Heat-related illnesses",
      es = "Enfermedades relacionadas con el calor"
    ),
    description = list(
      pt = "Desidratacao, insolacao, exaustao pelo calor",
      en = "Dehydration, heat stroke, heat exhaustion",
      es = "Deshidratacion, insolacion, agotamiento por calor"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves")
  ),

  waterborne = list(
    codes = c("A00-A09", "A27"),
    label = list(
      pt = "Doencas de veiculacao hidrica",
      en = "Waterborne diseases",
      es = "Enfermedades de transmision hidrica"
    ),
    description = list(
      pt = "Doencas transmitidas pela agua contaminada",
      en = "Diseases transmitted through contaminated water",
      es = "Enfermedades transmitidas por agua contaminada"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("precipitation", "flooding", "water_quality")
  ),

  air_pollution_related = list(
    codes = c("J20-J22", "J40-J46", "I20-I25", "I60-I69"),
    label = list(
      pt = "Doencas relacionadas a poluicao do ar",
      en = "Air pollution-related diseases",
      es = "Enfermedades relacionadas con la contaminacion del aire"
    ),
    description = list(
      pt = "Doencas respiratorias e cardiovasculares associadas a poluicao",
      en = "Respiratory and cardiovascular diseases associated with pollution",
      es = "Enfermedades respiratorias y cardiovasculares asociadas a la contaminacion"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("air_pollution", "temperature")
  ),

  climate_sensitive_all = list(
    codes = c(
      "A00-A09", "A15-A19", "A20-A28", "A75-A79", "A90-A99",
      "B50-B57", "B65-B83",
      "C43-C44",
      "E10-E14", "E40-E46",
      "I00-I99",
      "J00-J99",
      "L00-L08",
      "N00-N29",
      "O00-O99",
      "P00-P96",
      "S00-T98",
      "V01-Y98"
    ),
    label = list(
      pt = "Todas as doencas sensiveis ao clima",
      en = "All climate-sensitive diseases",
      es = "Todas las enfermedades sensibles al clima"
    ),
    description = list(
      pt = "Conjunto completo de doencas com sensibilidade climatica documentada",
      en = "Complete set of diseases with documented climate sensitivity",
      es = "Conjunto completo de enfermedades con sensibilidad climatica documentada"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation", "humidity", "air_pollution", "extreme_weather")
  ),

  # ============================================================================
  # AGE-SPECIFIC GROUPS
  # ============================================================================

  pediatric_respiratory = list(
    codes = c("J00-J06", "J09-J18", "J20-J22"),
    label = list(
      pt = "Doencas respiratorias pediatricas",
      en = "Pediatric respiratory diseases",
      es = "Enfermedades respiratorias pediatricas"
    ),
    description = list(
      pt = "Infeccoes respiratorias agudas em criancas",
      en = "Acute respiratory infections in children",
      es = "Infecciones respiratorias agudas en ninos"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "humidity", "air_pollution")
  ),

  elderly_cardiovascular = list(
    codes = c("I20-I25", "I60-I69"),
    label = list(
      pt = "Doencas cardiovasculares em idosos",
      en = "Elderly cardiovascular diseases",
      es = "Enfermedades cardiovasculares en ancianos"
    ),
    description = list(
      pt = "Doencas cardiacas e cerebrovasculares em populacao idosa",
      en = "Heart and cerebrovascular diseases in elderly population",
      es = "Enfermedades cardiacas y cerebrovasculares en poblacion anciana"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "heatwaves", "cold_spells", "air_pollution")
  ),

  # ============================================================================
  # SYNDROMIC GROUPS (for surveillance)
  # ============================================================================

  fever_syndrome = list(
    codes = c("A90-A99", "B50-B54"),
    label = list(
      pt = "Sindrome febril",
      en = "Febrile syndrome",
      es = "Sindrome febril"
    ),
    description = list(
      pt = "Doencas caracterizadas por febre (vigilancia sindromica)",
      en = "Diseases characterized by fever (syndromic surveillance)",
      es = "Enfermedades caracterizadas por fiebre (vigilancia sindromica)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation", "humidity")
  ),

  respiratory_syndrome = list(
    codes = c("J00-J22", "J40-J46"),
    label = list(
      pt = "Sindrome respiratoria",
      en = "Respiratory syndrome",
      es = "Sindrome respiratorio"
    ),
    description = list(
      pt = "Doencas respiratorias agudas e cronicas (vigilancia sindromica)",
      en = "Acute and chronic respiratory diseases (syndromic surveillance)",
      es = "Enfermedades respiratorias agudas y cronicas (vigilancia sindromica)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "air_pollution", "humidity")
  ),

  diarrheal_syndrome = list(
    codes = c("A00-A09"),
    label = list(
      pt = "Sindrome diarreica",
      en = "Diarrheal syndrome",
      es = "Sindrome diarreico"
    ),
    description = list(
      pt = "Doencas diarreicas agudas (vigilancia sindromica)",
      en = "Acute diarrheal diseases (syndromic surveillance)",
      es = "Enfermedades diarreicas agudas (vigilancia sindromica)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "precipitation", "flooding")
  ),
  
  # ============================================================================
  # NEUROLOGICAL
  # ============================================================================
  
  neurological_disorders = list(
    codes = c("G00-G99"),
    label = list(
      pt = "Doencas neurologicas",
      en = "Neurological disorders",
      es = "Enfermedades neurologicas"
    ),
    description = list(
      pt = "Doencas do sistema nervoso (inclui meningite, epilepsia, enxaqueca)",
      en = "Diseases of the nervous system (includes meningitis, epilepsy, migraine)",
      es = "Enfermedades del sistema nervioso (incluye meningitis, epilepsia, migrana)"
    ),
    climate_sensitive = TRUE,
    climate_factors = c("temperature", "humidity", "seasonality", "weather space")
  )
)



#' Get available disease groups
#'
#' Returns a character vector of all available disease group names.
#'
#' @param climate_sensitive_only Logical. If TRUE, returns only climate-sensitive groups.
#' @param lang Character. Language for sorting ("en", "pt", "es"). Default "en".
#'
#' @return Character vector of disease group names.
#'
#' @keywords internal
#' @noRd
get_available_disease_groups <- function(climate_sensitive_only = FALSE, lang = "en") {
  
  groups <- names(.icd_disease_groups)
  
  if (climate_sensitive_only) {
    groups <- groups[sapply(.icd_disease_groups, function(x) x$climate_sensitive)]
  }
  
  return(sort(groups))
}


#' Get disease group information
#'
#' Returns detailed information about a specific disease group.
#'
#' @param group_name Character. Name of the disease group.
#' @param lang Character. Language for labels ("en", "pt", "es"). Default "en".
#'
#' @return List with group information.
#'
#' @keywords internal
#' @noRd
get_disease_group_info <- function(group_name, lang = "en") {
  
  if (!group_name %in% names(.icd_disease_groups)) {
    stop("Invalid disease group: ", group_name)
  }
  
  group <- .icd_disease_groups[[group_name]]
  
  return(list(
    name = group_name,
    label = group$label[[lang]],
    description = if (!is.null(group$description)) group$description[[lang]] else NULL,
    codes = group$codes,
    climate_sensitive = group$climate_sensitive,
    climate_factors = group$climate_factors
  ))
}

# ── Parquet smart helpers ─────────────────────────────────────────────────────

#' Read a Parquet file using the best available backend
#'
#' Tries arrow, then nanoparquet, then DuckDB. Always returns a data.frame.
#' @keywords internal
#' @noRd
.read_parquet_smart <- function(path, ...) {
  if (requireNamespace("arrow", quietly = TRUE)) {
    return(as.data.frame(arrow::read_parquet(path, ...)))
  }
  if (requireNamespace("nanoparquet", quietly = TRUE)) {
    return(as.data.frame(nanoparquet::read_parquet(path)))
  }
  # DuckDB fallback (always available — duckdb is in Imports)
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbGetQuery(con, sprintf("SELECT * FROM read_parquet('%s')",
                               gsub("\\\\", "/", path)))
}

#' Write a data.frame as Parquet using the best available backend
#'
#' Tries arrow, then nanoparquet, then DuckDB.
#' @keywords internal
#' @noRd
.write_parquet_smart <- function(df, path, ...) {
  df <- as.data.frame(df)
  if (requireNamespace("arrow", quietly = TRUE)) {
    arrow::write_parquet(df, path, ...)
    return(invisible(path))
  }
  if (requireNamespace("nanoparquet", quietly = TRUE)) {
    nanoparquet::write_parquet(df, path)
    return(invisible(path))
  }
  # DuckDB fallback
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = ":memory:")
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  DBI::dbWriteTable(con, "tmp_df", df, overwrite = TRUE)
  DBI::dbExecute(con, sprintf(
    "COPY tmp_df TO '%s' (FORMAT parquet)",
    gsub("\\\\", "/", path)
  ))
  invisible(path)
}


# ── sus_install_deps() ────────────────────────────────────────────────────────

#' Install Optional Dependencies for climasus4r
#'
#' @description
#' Installs optional packages needed for specific feature groups.
#' Tries multiple installation strategies, including Posit Package Manager
#' (PPM) for pre-compiled binaries on Posit Cloud / Linux.
#'
#' @param features Character scalar or vector of feature groups: `"all"`
#'   (default), `"parquet"`, `"spatial"`, `"plot"`, `"models"`; e.g.
#'   `c("parquet", "plot")`. Other values abort.
#' @param force Logical scalar, default `FALSE`. Re-install even if the package
#'   is already available.
#' @param lang Character scalar, `"pt"` (default), `"en"` or `"es"`. Language of
#'   messages.
#'
#' @details
#' \describe{
#'   \item{`"parquet"`}{Installs `arrow` (fastest Parquet) and/or
#'     `nanoparquet` (pure-R fallback, no C++ required).}
#'   \item{`"spatial"`}{Installs `sf`, `geobr`, `geocodebr`, `sfarrow`,
#'     `censobr`.}
#'   \item{`"plot"`}{Installs `ggplot2`, `plotly`, `patchwork`, `ggsci`.}
#'   \item{`"models"`}{Installs `dlnm`, `mvmeta`, `survival`, `xgboost`.}
#' }
#'
#' On Posit Cloud, PPM binaries are used automatically for faster installation.
#'
#' @return Called for its side effect of installing packages; the return value is not meaningful.
#'
#' @examples
#' \dontrun{
#' # Install all optional dependencies
#' sus_install_deps()
#'
#' # Install only Parquet backend (no C++ required path)
#' sus_install_deps("parquet")
#'
#' # Force reinstall arrow
#' sus_install_deps("parquet", force = TRUE)
#' }
#'
#' @export
sus_install_deps <- function(
    features = "all",
    force    = FALSE,
    lang     = "pt") {

  valid_feats <- c("all", "parquet", "spatial", "plot", "models")
  features    <- match.arg(features, valid_feats, several.ok = TRUE)

  # Detect Posit Cloud → use PPM for faster binaries
  is_posit_cloud <- nchar(Sys.getenv("RSTUDIO_PROGRAM_MODE")) > 0 ||
                    nchar(Sys.getenv("RS_SERVER_URL")) > 0 ||
                    nchar(Sys.getenv("RSTUDIO_SESSION_PORT")) > 0
  old_repos <- getOption("repos")
  if (is_posit_cloud) {
    options(repos = c(
      PPM  = "https://packagemanager.posit.co/cran/latest",
      CRAN = "https://cloud.r-project.org"
    ))
    cli::cli_alert_info("Posit Cloud detected \u2014 using PPM binary repository.")
  }
  on.exit(options(repos = old_repos), add = TRUE)

  install_if_missing <- function(pkg) {
    if (force || !requireNamespace(pkg, quietly = TRUE)) {
      cli::cli_alert_info("Installing {.pkg {pkg}}...")
      tryCatch(
        utils::install.packages(pkg, quiet = TRUE),
        error   = function(e) cli::cli_alert_warning("Failed: {pkg} \u2014 {conditionMessage(e)}"),
        warning = function(w) cli::cli_alert_warning("Warning: {pkg} \u2014 {conditionMessage(w)}")
      )
    }
  }

  do_parquet <- "all" %in% features || "parquet" %in% features
  do_spatial <- "all" %in% features || "spatial" %in% features
  do_plot    <- "all" %in% features || "plot"    %in% features
  do_models  <- "all" %in% features || "models"  %in% features

  if (do_parquet) {
    cli::cli_h1("Parquet backends")
    # Try arrow via enable_arrow() multi-strategy installer first
    if (force || !requireNamespace("arrow", quietly = TRUE)) {
      tryCatch(enable_arrow(lang = lang, verbose = TRUE),
               error = function(e) cli::cli_alert_warning(conditionMessage(e)))
    }
    # If arrow still not available, install nanoparquet (pure R, always works)
    if (!requireNamespace("arrow", quietly = TRUE)) {
      cli::cli_alert_info("arrow not available \u2014 installing nanoparquet (pure-R Parquet).")
      install_if_missing("nanoparquet")
    } else {
      install_if_missing("nanoparquet")   # install anyway as lightweight backup
    }
  }

  if (do_spatial) {
    cli::cli_h1("Spatial packages")
    tryCatch(enable_spatial(lang = lang, verbose = TRUE),
             error = function(e) cli::cli_alert_warning(conditionMessage(e)))
  }

  if (do_plot) {
    cli::cli_h1("Plot packages")
    for (pkg in c("ggplot2", "plotly", "patchwork", "ggsci", "scales",
                  "htmlwidgets", "leaflet")) {
      install_if_missing(pkg)
    }
  }

  if (do_models) {
    cli::cli_h1("Modelling packages")
    for (pkg in c("dlnm", "mvmeta", "survival", "xgboost", "MASS", "zoo")) {
      install_if_missing(pkg)
    }
  }

  # Report status
  cli::cli_h1("Status")
  for (pkg in c("arrow", "nanoparquet", "duckdb", "sf", "ggplot2", "dlnm")) {
    avail <- requireNamespace(pkg, quietly = TRUE)
    if (avail) cli::cli_alert_success("{.pkg {pkg}}: installed")
    else       cli::cli_alert_warning("{.pkg {pkg}}: NOT installed")
  }
  invisible(NULL)
}

# OpenFreeMap (no API key) vector basemap for a leaflet widget. Leaflet itself only draws raster
# tiles, and OpenFreeMap serves vector tiles only, so maplibre-gl + its leaflet bridge are loaded
# from a CDN when the widget opens (the basemap needs internet anyway; polygons still draw
# without it).
.map_openfreemap <- function(m) {
  htmlwidgets::onRender(m, "function(el, x) {
    var map = this;
    function add(tag, attrs) { var e = document.createElement(tag); for (var k in attrs) e[k] = attrs[k]; document.head.appendChild(e); return e; }
    function script(src, cb) { add('script', {src: src, onload: cb}); }
    add('link', {rel: 'stylesheet', href: 'https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.css'});
    script('https://unpkg.com/maplibre-gl@4.7.1/dist/maplibre-gl.js', function() {
      script('https://unpkg.com/@maplibre/maplibre-gl-leaflet@0.0.22/leaflet-maplibre-gl.js', function() {
        var attr = '&copy; <a href=\"https://openfreemap.org\" target=\"_blank\">OpenFreeMap</a> &copy; <a href=\"https://openmaptiles.org/\" target=\"_blank\">OpenMapTiles</a> Data from <a href=\"https://www.openstreetmap.org/copyright\" target=\"_blank\">OpenStreetMap</a>';
        function base(name) { return L.maplibreGL({style: 'https://tiles.openfreemap.org/styles/' + name, attribution: attr}); }
        var bases = {Positron: base('positron'), Liberty: base('liberty'), Bright: base('bright'), Dark: base('dark'), Fiord: base('fiord')};
        bases.Positron.addTo(map);
        L.control.layers(bases, null, {position: 'topright'}).addTo(map);
      });
    });
  }")
}


#' Names sus_data_aggregate() gives to count columns, in every language
#' @noRd
.count_cols <- c(
  "n_obitos", "n_deaths", "n_muertes",
  "n_internacoes", "n_hospitalizations", "n_hospitalizaciones",
  "n_casos", "n_cases",
  "n_nascimentos", "n_births", "n_nacimientos",
  "n_procedimentos", "n_procedures", "n_procedimientos",
  "n_estabelecimentos", "n_establishments", "n_establecimientos"
)

#' Resolve the outcome (count) column independently of the output language
#'
#' `sus_data_aggregate()` names the count column after `lang` (`n_obitos`,
#' `n_deaths`, `n_muertes`, ...), so a downstream function called with another
#' `lang` (or its Portuguese default `"n_obitos"`) would not find it. If
#' `outcome_col` is absent from `df`, the first known count column present is
#' returned; otherwise `outcome_col` is returned unchanged so the caller's own
#' "column not found" error still fires.
#' @keywords internal
#' @noRd
.resolve_outcome_col <- function(df, outcome_col, verbose = FALSE) {
  if (outcome_col %in% names(df)) return(outcome_col)
  found <- intersect(.count_cols, names(df))
  if (length(found) == 0L) return(outcome_col)
  if (verbose) {
    cli::cli_alert_info("Outcome column auto-detected: {.val {found[[1L]]}}")
  }
  found[[1L]]
}
