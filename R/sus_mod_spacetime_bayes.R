# =============================================================================
# sus_mod_spacetime_bayes.R
# Bayesian Spatiotemporal Hierarchical Model with INLA
#
# Theory:
#   Knorr-Held, L. (2000). Bayesian modelling of inseparable space-time
#     variation in disease risk. Statistics in Medicine, 19(17-18), 2555-2567.
#   Riebler, A. et al. (2016). An intuitive Bayesian spatial model for disease
#     mapping that accounts for scaling. Statistical Methods in Medical Research,
#     25(4), 1145-1165. (BYM2)
#   Rue, H., Martino, S., & Chopin, N. (2009). Approximate Bayesian inference
#     for latent Gaussian models using integrated nested Laplace approximations.
#     Journal of the Royal Statistical Society B, 71(2), 319-392. (INLA)
#   Blangiardo, M. & Cameletti, M. (2015). Spatial and Spatio-temporal Bayesian
#     Models with R-INLA. Wiley.
# Input : climasus_df (or data.frame) at aggregate/spatial/climate stage
#         + climasus_weights object from sus_mod_spatial_weights()
# Output: climasus_spacetime_bayes (list) with fixed effects, RR grid,
#         spatial RE, temporal RE, space-time interaction RE, WAIC, DIC
# =============================================================================

# -- NSE variable declarations -------------------------------------------------
utils::globalVariables(c(
  "code_muni", "term", "mean", "sd", "lower95", "upper95", "mode",
  "time_idx", "area_idx", "phi_mean", "phi_sd",
  "psi_mean", "psi_sd", "gamma_mean", "gamma_sd",
  "rr_mean", "rr_lower95", "rr_upper95", "p_exceed",
  "area.time", ".area_idx_st", ".time_idx_st", ".E_st"
))

# -- Local i18n ----------------------------------------------------------------
.st_msgs <- list(

  step_check_pkgs = list(
    pt = "Verificando pacotes necess\u00e1rios (INLA)...",
    en = "Checking required packages (INLA)...",
    es = "Verificando paquetes necesarios (INLA)..."
  ),

  step_validate = list(
    pt = "Validando entradas e verificando estrutura dos dados...",
    en = "Validating inputs and checking data structure...",
    es = "Validando entradas y verificando estructura de los datos..."
  ),

  step_sort = list(
    pt = "Ordenando dados por code_muni e \u00edndice temporal ({n_areas} \u00e1reas x {n_times} per\u00edodos)...",
    en = "Sorting data by code_muni and time index ({n_areas} areas x {n_times} periods)...",
    es = "Ordenando datos por code_muni e \u00edndice temporal ({n_areas} \u00e1reas x {n_times} per\u00edodos)..."
  ),

  step_formula = list(
    pt = "Montando f\u00f3rmula INLA: {fml}",
    en = "Building INLA formula: {fml}",
    es = "Construyendo f\u00f3rmula INLA: {fml}"
  ),

  step_fit = list(
    pt = "Ajustando modelo INLA ({family} | espacial={spatial_model} | temporal={temporal_model} | intera\u00e7\u00e3o={interaction_type})...",
    en = "Fitting INLA model ({family} | spatial={spatial_model} | temporal={temporal_model} | interaction={interaction_type})...",
    es = "Ajustando modelo INLA ({family} | espacial={spatial_model} | temporal={temporal_model} | interacci\u00f3n={interaction_type})..."
  ),

  step_extract = list(
    pt = "Extraindo efeitos fixos, aleat\u00f3rios e riscos relativos...",
    en = "Extracting fixed effects, random effects, and relative risks...",
    es = "Extrayendo efectos fijos, aleatorios y riesgos relativos..."
  ),

  step_exceed = list(
    pt = "Calculando P(RR > {threshold}) por c\u00e9lula espacio-temporal...",
    en = "Computing P(RR > {threshold}) per space-time cell...",
    es = "Calculando P(RR > {threshold}) por celda espacio-temporal..."
  ),

  done = list(
    pt = "Conclu\u00eddo. WAIC = {waic_val} | DIC = {dic_val} | \u00c1reas = {n_areas} | Per\u00edodos = {n_times}",
    en = "Done. WAIC = {waic_val} | DIC = {dic_val} | Areas = {n_areas} | Periods = {n_times}",
    es = "Listo. WAIC = {waic_val} | DIC = {dic_val} | \u00c1reas = {n_areas} | Per\u00edodos = {n_times}"
  ),

  err_no_inla = list(
    pt = "O pacote INLA \u00e9 necess\u00e1rio para modelos Bayesianos espa\u00e7o-temporais.",
    en = "The INLA package is required for spatiotemporal Bayesian modeling.",
    es = "El paquete INLA es necesario para modelos Bayesianos espacio-temporales."
  ),

  err_inla_install = list(
    pt = "Instale com: install.packages('INLA', repos=c(INLA='https://inla.r-inla-download.org/R/stable', getOption('repos')))",
    en = "Install with: install.packages('INLA', repos=c(INLA='https://inla.r-inla-download.org/R/stable', getOption('repos')))",
    es = "Instale con: install.packages('INLA', repos=c(INLA='https://inla.r-inla-download.org/R/stable', getOption('repos')))"
  ),

  err_inla_alt = list(
    pt = "Ou execute: climasus4r::sus_install_deps('models')",
    en = "Or run: climasus4r::sus_install_deps('models')",
    es = "O ejecute: climasus4r::sus_install_deps('models')"
  ),

  err_no_muni = list(
    pt = "Coluna {.val code_muni} n\u00e3o encontrada em {.arg df}.",
    en = "Column {.val code_muni} not found in {.arg df}.",
    es = "Columna {.val code_muni} no encontrada en {.arg df}."
  ),

  err_no_outcome = list(
    pt = "Coluna de desfecho {.val {outcome}} n\u00e3o encontrada em {.arg df}. Colunas dispon\u00edveis: {.val {avail}}.",
    en = "Outcome column {.val {outcome}} not found in {.arg df}. Available columns: {.val {avail}}.",
    es = "Columna de resultado {.val {outcome}} no encontrada en {.arg df}. Columnas disponibles: {.val {avail}}."
  ),

  err_no_time = list(
    pt = "Coluna de tempo {.val {time_col}} n\u00e3o encontrada em {.arg df}.",
    en = "Time column {.val {time_col}} not found in {.arg df}.",
    es = "Columna de tiempo {.val {time_col}} no encontrada en {.arg df}."
  ),

  err_not_weights = list(
    pt = "{.arg W} deve ser um objeto {.cls climasus_weights} produzido por {.fn sus_mod_spatial_weights}.",
    en = "{.arg W} must be a {.cls climasus_weights} object from {.fn sus_mod_spatial_weights}.",
    es = "{.arg W} debe ser un objeto {.cls climasus_weights} de {.fn sus_mod_spatial_weights}."
  ),

  err_bad_covariate = list(
    pt = "Covari\u00e1vel(is) ausente(s) em {.arg df}: {.val {missing}}.",
    en = "Covariate(s) missing from {.arg df}: {.val {missing}}.",
    es = "Covariable(s) ausente(s) en {.arg df}: {.val {missing}}."
  ),

  err_bad_offset = list(
    pt = "Coluna de offset {.val {offset}} n\u00e3o encontrada em {.arg df}.",
    en = "Offset column {.val {offset}} not found in {.arg df}.",
    es = "Columna de offset {.val {offset}} no encontrada en {.arg df}."
  ),

  err_n_mismatch = list(
    pt = "N\u00famero de \u00e1reas \u00fanicas ({n_areas}) difere do n\u00famero de regi\u00f5es em {.arg W} ({n_w}). Verifique se {.arg df} e {.arg W} cobrem os mesmos munic\u00edpios.",
    en = "Number of unique areas ({n_areas}) differs from number of regions in {.arg W} ({n_w}). Ensure {.arg df} and {.arg W} cover the same municipalities.",
    es = "El n\u00famero de \u00e1reas \u00fanicas ({n_areas}) difiere del n\u00famero de regiones en {.arg W} ({n_w}). Aseg\u00farese de que {.arg df} y {.arg W} cubren los mismos municipios."
  ),

  err_unbalanced = list(
    pt = "Painel desbalanceado: {n_rows} linhas para {n_areas} \u00e1reas x {n_times} per\u00edodos ({expected} esperado). Certifique-se de que todos os munic\u00edpios possuem todas as observa\u00e7\u00f5es temporais.",
    en = "Unbalanced panel: {n_rows} rows for {n_areas} areas x {n_times} periods ({expected} expected). Ensure all municipalities have all time observations.",
    es = "Panel desbalanceado: {n_rows} filas para {n_areas} \u00e1reas x {n_times} per\u00edodos ({expected} esperado). Aseg\u00farese de que todos los municipios tengan todas las observaciones temporales."
  ),

  warn_na_outcome = list(
    pt = "{n_na} valor(es) NA em {.val {outcome}}. Linhas com NA ser\u00e3o mantidas (INLA lida com NAs como observa\u00e7\u00f5es ausentes).",
    en = "{n_na} NA value(s) in {.val {outcome}}. Rows with NA are kept (INLA handles NAs as missing observations).",
    es = "{n_na} valor(es) NA en {.val {outcome}}. Las filas con NA se conservan (INLA trata NAs como observaciones faltantes)."
  ),

  warn_no_waic = list(
    pt = "WAIC n\u00e3o dispon\u00edvel no objeto INLA. Defina {.code compute_waic = TRUE} e verifique a vers\u00e3o do INLA.",
    en = "WAIC not available in INLA object. Set {.code compute_waic = TRUE} and check INLA version.",
    es = "WAIC no disponible en el objeto INLA. Configure {.code compute_waic = TRUE} y verifique la versi\u00f3n de INLA."
  ),

  warn_no_cpo = list(
    pt = "CPO/PIT n\u00e3o dispon\u00edvel. Verifique a vers\u00e3o do INLA.",
    en = "CPO/PIT not available. Check INLA version.",
    es = "CPO/PIT no disponible. Verifique la versi\u00f3n de INLA."
  ),

  err_areas_differ = list(
    pt = "Os c\u00f3digos de {.arg df} e as regi\u00f5es de {.arg W} n\u00e3o s\u00e3o os mesmos. Em {.arg df} e n\u00e3o em {.arg W}: {ids}.",
    en = "The codes in {.arg df} and the regions of {.arg W} are not the same. In {.arg df} but not in {.arg W}: {ids}.",
    es = "Los c\u00f3digos de {.arg df} y las regiones de {.arg W} no son los mismos. En {.arg df} y no en {.arg W}: {ids}."
  ),

  warn_w_unnamed = list(
    pt = "{.arg W} n\u00e3o traz c\u00f3digos de munic\u00edpio: assume-se que suas regi\u00f5es est\u00e3o em ordem crescente de code_muni. Se n\u00e3o estiverem, a vizinhan\u00e7a estar\u00e1 errada.",
    en = "{.arg W} carries no municipality codes: its regions are assumed to be in increasing code_muni order. If they are not, the neighbourhood structure is wrong.",
    es = "{.arg W} no contiene c\u00f3digos de municipio: se asume que sus regiones est\u00e1n en orden creciente de code_muni. Si no lo est\u00e1n, la vecindad ser\u00e1 incorrecta."
  ),

  err_na_index = list(
    pt = "H\u00e1 {n} linha(s) com code_muni ou {.val {time_col}} ausente. Remova-as ou corrija-as.",
    en = "{n} row(s) have a missing code_muni or {.val {time_col}}. Remove or fix them.",
    es = "Hay {n} fila(s) con code_muni o {.val {time_col}} ausente. Elim\u00ednelas o corr\u00edjalas."
  ),

  err_duplicated = list(
    pt = "{n} linha(s) repetem uma combina\u00e7\u00e3o \u00e1rea-per\u00edodo. {.arg df} deve ter uma linha por c\u00e9lula: agregue antes ou revise {.arg time_unit}.",
    en = "{n} row(s) repeat an area-period combination. {.arg df} must have one row per cell: aggregate first or review {.arg time_unit}.",
    es = "{n} fila(s) repiten una combinaci\u00f3n \u00e1rea-per\u00edodo. {.arg df} debe tener una fila por celda: agregue antes o revise {.arg time_unit}."
  ),

  err_offset_values = list(
    pt = "{.arg offset} deve ser num\u00e9rico, positivo e sem NA: {n} valor(es) inv\u00e1lido(s) em {.val {offset}}.",
    en = "{.arg offset} must be numeric, positive and without NA: {n} invalid value(s) in {.val {offset}}.",
    es = "{.arg offset} debe ser num\u00e9rico, positivo y sin NA: {n} valor(es) inv\u00e1lido(s) en {.val {offset}}."
  ),

  err_offset_gaussian = list(
    pt = "{.arg offset} n\u00e3o se aplica a {.code family = \"gaussian\"}. Modele a taxa diretamente ou use uma fam\u00edlia de contagem.",
    en = "{.arg offset} does not apply to {.code family = \"gaussian\"}. Model the rate directly or use a count family.",
    es = "{.arg offset} no se aplica a {.code family = \"gaussian\"}. Modele la tasa directamente o use una familia de conteo."
  ),

  err_bad_threshold = list(
    pt = "{.arg exceedance_threshold} deve ser um n\u00famero positivo.",
    en = "{.arg exceedance_threshold} must be a positive number.",
    es = "{.arg exceedance_threshold} debe ser un n\u00famero positivo."
  ),

  warn_rr_scale = list(
    pt = "A coluna rr_* n\u00e3o est\u00e1 em escala de risco relativo: total observado / total do offset = {ratio}. Ela \u00e9 a raz\u00e3o esperado/offset (uma taxa, se o offset for popula\u00e7\u00e3o; uma contagem, sem offset), e P(RR > limiar) n\u00e3o tem a interpreta\u00e7\u00e3o usual. Use contagens esperadas como offset, p. ex. popula\u00e7\u00e3o * sum(casos) / sum(popula\u00e7\u00e3o).",
    en = "The rr_* columns are not on the relative-risk scale: total observed / total offset = {ratio}. They are the mean/offset ratio (a rate if the offset is population; a count without offset), and P(RR > threshold) does not have its usual meaning. Use expected counts as offset, e.g. population * sum(cases) / sum(population).",
    es = "Las columnas rr_* no est\u00e1n en escala de riesgo relativo: total observado / total del offset = {ratio}. Son la raz\u00f3n media/offset (una tasa si el offset es poblaci\u00f3n; un conteo sin offset), y P(RR > umbral) no tiene su interpretaci\u00f3n usual. Use conteos esperados como offset, p. ej. poblaci\u00f3n * sum(casos) / sum(poblaci\u00f3n)."
  ),

  warn_missing_cells = list(
    pt = "{n} c\u00e9lula(s) \u00e1rea-per\u00edodo ausente(s) em {.arg df}: tratadas como n\u00e3o observadas (n\u00e3o como zero) e omitidas de {.code $rr}.",
    en = "{n} area-period cell(s) absent from {.arg df}: treated as unobserved (not as zero) and left out of {.code $rr}.",
    es = "{n} celda(s) \u00e1rea-per\u00edodo ausente(s) en {.arg df}: tratadas como no observadas (no como cero) y omitidas de {.code $rr}."
  ),

  warn_time_gaps = list(
    pt = "{n} per\u00edodo(s) sem nenhuma linha entre o primeiro e o \u00faltimo: {keys}. Mantidos no eixo temporal como n\u00e3o observados.",
    en = "{n} period(s) without any row between the first and the last one: {keys}. Kept on the time axis as unobserved.",
    es = "{n} per\u00edodo(s) sin ninguna fila entre el primero y el \u00faltimo: {keys}. Se mantienen en el eje temporal como no observados."
  ),

  warn_na_covariate = list(
    pt = "{n} linha(s) com covari\u00e1vel ausente: exclu\u00eddas da verossimilhan\u00e7a, com RR e valor ajustado NA.",
    en = "{n} row(s) with a missing covariate: excluded from the likelihood, with NA RR and fitted value.",
    es = "{n} fila(s) con covariable ausente: excluidas de la verosimilitud, con RR y valor ajustado NA."
  ),

  err_inla_failed = list(
    pt = "O INLA n\u00e3o produziu um ajuste v\u00e1lido (falha num\u00e9rica ou preditor linear n\u00e3o finito). Simplifique o modelo ou revise os dados.",
    en = "INLA did not produce a valid fit (numerical failure or non-finite linear predictor). Simplify the model or review the data.",
    es = "INLA no produjo un ajuste v\u00e1lido (fallo num\u00e9rico o predictor lineal no finito). Simplifique el modelo o revise los datos."
  ),

  warn_inla_mode = list(
    pt = "O INLA relatou problema na busca da moda dos hiperpar\u00e2metros (mode.status = {status}). Interprete o ajuste com cautela.",
    en = "INLA reported a problem locating the hyperparameter mode (mode.status = {status}). Interpret the fit with caution.",
    es = "INLA inform\u00f3 un problema al localizar la moda de los hiperpar\u00e1metros (mode.status = {status}). Interprete el ajuste con cautela."
  ),

  warn_interaction_graph = list(
    pt = "Intera\u00e7\u00e3o tipo {type} requer grafo espacial. Usando {.val W$W} ou {.val W$nb} para construir a estrutura.",
    en = "Interaction type {type} requires a spatial graph. Using {.val W$W} or {.val W$nb} to build structure.",
    es = "La interacci\u00f3n tipo {type} requiere un grafo espacial. Usando {.val W$W} o {.val W$nb} para construir la estructura."
  )
)

# -- Internal message helper ---------------------------------------------------
#' @keywords internal
#' @noRd
.stl <- function(key, lang, ...) {
  entry <- .st_msgs[[key]]
  if (is.null(entry)) return(key)
  msg <- entry[[lang]] %||% entry[["pt"]]
  if (...length() > 0L) {
    vars <- list(...)
    for (nm in names(vars)) msg <- gsub(sprintf("\\{%s\\}", nm), as.character(vars[[nm]]), msg)
  }
  msg
}

# -- Internal: build time index from a time column ----------------------------
#' @keywords internal
#' @noRd
.build_time_index <- function(x, time_unit) {
  unit <- "numeric"

  # integer YYYYMM keys are calendar months, not equally spaced integers
  if (is.numeric(x) && !inherits(x, c("Date", "POSIXt"))) {
    yy <- x %/% 100
    six_digits <- all(yy >= 1800 & yy <= 2200, na.rm = TRUE) && any(!is.na(x))
    if (six_digits && all(x %% 100 >= 1 & x %% 100 <= 12, na.rm = TRUE)) {
      ok <- !is.na(x)
      dates <- as.Date(rep(NA_character_, length(x)))
      dates[ok] <- as.Date(sprintf("%d-%02d-01", as.integer(yy[ok]),
                                   as.integer(x[ok] %% 100)))
      x <- dates
      time_unit <- "month"
    }
  }

  if (inherits(x, "Date") || inherits(x, "POSIXt")) {
    x <- as.Date(format(x, "%Y-%m-%d"))   # calendar day in the object's own tz
    if (time_unit == "auto") {
      rng <- as.numeric(diff(range(x, na.rm = TRUE)))
      time_unit <- if (rng > 365 * 2) "year" else if (rng > 60) "month" else "week"
    }
    unit  <- time_unit
    # first day of the period (weeks: ISO Monday, so no week is split at New Year)
    start <- switch(
      time_unit,
      year  = as.Date(format(x, "%Y-01-01")),
      month = as.Date(format(x, "%Y-%m-01")),
      week  = x - (as.integer(format(x, "%u")) - 1L)
    )
    ux   <- if (all(is.na(start))) start[0L] else
      seq(min(start, na.rm = TRUE), max(start, na.rm = TRUE), by = time_unit)
    keys <- as.integer(format(ux, c(year = "%Y", month = "%Y%m",
                                    week = "%G%V")[[time_unit]]))
    idx  <- match(start, ux)
  } else {
    k   <- if (is.numeric(x)) as.integer(x) else as.integer(factor(x))
    ux  <- sort(unique(k))
    # fill holes in a regularly spaced integer axis (2019, 2021, 2022 -> + 2020)
    if (length(ux) > 2L && !(is.numeric(x) && six_digits)) {
      step <- Reduce(function(a, b) { while (b) { r <- a %% b; a <- b; b <- r }; a },
                     diff(ux))
      full <- (ux[length(ux)] - ux[1L]) / step + 1
      # more holes than observations: irregular axis, leave it alone
      if (full <= 2 * length(ux)) ux <- seq(ux[1L], ux[length(ux)], by = step)
    }
    keys <- as.integer(ux)
    idx  <- match(k, keys)
  }
  list(index = idx, keys = keys, n = length(keys), unit = unit,
       gaps = keys[setdiff(seq_along(keys), idx)])
}

# -- Internal: position in W of each municipality of df -----------------------
# Matches by code (7-digit IBGE, or the 6-digit DATASUS form when only one side
# has the check digit). Returns NULL when W carries no codes.
#' @keywords internal
#' @noRd
.st_match_areas <- function(area_keys, W) {
  ids <- rownames(W$W) %||% attr(W$nb, "region.id")
  if (is.null(ids) || identical(as.character(ids), as.character(seq_along(ids)))) {
    return(NULL)
  }
  a <- as.character(area_keys)
  b <- as.character(ids)
  if (any(!a %in% b) && length(unique(nchar(c(a, b)))) > 1L) {
    a6 <- substr(a, 1L, 6L)
    b6 <- substr(b, 1L, 6L)
    if (!anyDuplicated(a6) && !anyDuplicated(b6)) { a <- a6; b <- b6 }
  }
  match(a, b)
}

# -- Internal: structure matrix and constraints of interactions II-IV ---------
# Knorr-Held (2000), Table 1: precision = R_space (x) R_time. Cells are ordered
# area-major, matching `area.time`. The intrinsic directions already carried by
# the main effects are removed with sum-to-zero constraints (Goicoa et al. 2018).
#' @keywords internal
#' @noRd
.st_interaction <- function(type, W_mat, n_times) {
  n     <- nrow(W_mat)
  D     <- diff(diag(n_times))
  R_t   <- INLA::inla.scale.model(
    crossprod(D), constr = list(A = matrix(1, 1L, n_times), e = 0)
  )
  comp  <- INLA::inla.read.graph(INLA::inla.matrix2graph(W_mat))$cc
  R_s   <- diag(rowSums(W_mat), n) - W_mat
  nodes <- comp$nodes[lengths(comp$nodes) > 1L]   # islands: proper, no constraint
  A_s   <- t(vapply(nodes, function(k) as.numeric(seq_len(n) %in% k), numeric(n)))
  R_s   <- INLA::inla.scale.model(
    R_s, constr = list(A = A_s, e = rep(0, nrow(A_s)))
  )

  I_n <- INLA::inla.as.sparse(diag(n))
  I_t <- INLA::inla.as.sparse(diag(n_times))
  one_t   <- matrix(1, 1L, n_times)
  by_area <- kronecker(I_n, one_t)   # sum over time, per area
  by_time <- kronecker(A_s, I_t)     # sum over areas, per period

  out <- switch(
    type,
    II  = list(Q = kronecker(I_n, R_t), A = by_area),
    III = list(Q = kronecker(R_s, I_t), A = by_time),
    # one area sum per component is implied by the others: drop it
    IV  = list(
      Q = kronecker(R_s, R_t),
      A = rbind(by_time,
                by_area[-vapply(nodes, `[`, numeric(1L), 1L), , drop = FALSE])
    )
  )
  out$A <- as.matrix(out$A)
  # marginal variance of one spatial slice, used for forecasting
  out$slice_var <- if (type == "II") rep(1, n) else .st_ginv_diag(R_s)
  out
}

# -- Internal: diagonal of the generalised inverse of a structure matrix ------
#' @keywords internal
#' @noRd
.st_ginv_diag <- function(Q) {
  e  <- eigen(as.matrix(Q), symmetric = TRUE)
  ok <- e$values > max(e$values) * 1e-9
  drop(e$vectors[, ok, drop = FALSE]^2 %*% (1 / e$values[ok]))
}

# -- Internal: P(eta > x) from a row-wise table of posterior quantiles --------
# Linear interpolation of the quantile function on the probit scale; exact for a
# Gaussian posterior and about 1e-3 accurate for skewed ones.
#' @keywords internal
#' @noRd
.st_quantile_probs <- c(0.001, 0.005, 0.01, 0.025, 0.05, 0.1, 0.2, 0.3, 0.4, 0.5,
                        0.6, 0.7, 0.8, 0.9, 0.95, 0.975, 0.99, 0.995, 0.999)
.st_tail_prob <- function(q, x, probs = .st_quantile_probs) {
  z   <- stats::qnorm(probs)
  j   <- pmin(pmax(rowSums(q <= x), 1L), length(probs) - 1L)
  i   <- seq_len(nrow(q))
  q0  <- q[cbind(i, j)]
  q1  <- q[cbind(i, j + 1L)]
  w   <- ifelse(q1 > q0, (x - q0) / (q1 - q0), ifelse(x < q0, -Inf, Inf))
  unname(stats::pnorm(z[j] + w * (z[j + 1L] - z[j]), lower.tail = FALSE))
}

# =============================================================================
# EXPORTED FUNCTION
# =============================================================================

#' Bayesian Spatiotemporal Hierarchical Model with INLA
#'
#' @description
#' Fits a full Bayesian spatiotemporal hierarchical model using INLA
#' (Integrated Nested Laplace Approximation). The model decomposes disease
#' risk into structured spatial effects (BYM2, BYM, Besag, or IID), structured
#' temporal effects (RW1, RW2, AR1, or IID), and optionally a space-time
#' interaction following the four Knorr-Held (2000) interaction types.
#' Climate and environmental covariates from a `climasus_df` can be included
#' as fixed effects.
#'
#' @section Model structure:
#'
#' The linear predictor for area \eqn{i} at time \eqn{t} is:
#'
#' \deqn{\eta_{it} = \alpha + \mathbf{x}_{it}^{\top}\boldsymbol{\beta}
#'   + \phi_i + \psi_t + \delta_{it} + \log(E_{it})}
#'
#' where \eqn{\phi_i} is the spatial random effect, \eqn{\psi_t} the temporal
#' random effect, \eqn{\delta_{it}} the optional space-time interaction, and
#' \eqn{E_{it}} the expected counts offset (Poisson and negative binomial). The
#' relative risk is \eqn{\exp(\eta_{it} - \log E_{it})}: it includes the
#' intercept and the covariates, and is relative to the reference used to compute
#' \eqn{E_{it}}.
#'
#' @section Spatial model options:
#'
#' \describe{
#'   \item{`"bym2"`}{BYM2 model (Riebler et al. 2016): scaled ICAR + IID with
#'     a single precision and a mixing parameter. Recommended for disease
#'     mapping. PC priors applied.}
#'   \item{`"bym"`}{Original BYM model (Besag, York & Mollie 1991): ICAR +
#'     independent Gaussian components with separate precision parameters.}
#'   \item{`"besag"`}{Intrinsic CAR (Besag 1974): purely structured spatial
#'     random effect.}
#'   \item{`"iid"`}{Independent normal random effects (no spatial structure).}
#' }
#'
#' @section Knorr-Held interaction types:
#'
#' \describe{
#'   \item{`"none"`}{No space-time interaction.}
#'   \item{`"I"`}{IID interaction: \eqn{\delta_{it} \sim N(0, \sigma^2_\delta)}.}
#'   \item{`"II"`}{Structured in time, unstructured in space:
#'     separate RW1 per area; sums to zero over time in each area.}
#'   \item{`"III"`}{Structured in space, unstructured in time:
#'     separate ICAR per time period; sums to zero over the areas in each period.}
#'   \item{`"IV"`}{Structured in both space and time (inseparable interaction):
#'     ICAR x RW1, with both sets of constraints.}
#' }
#'
#' The temporal structure of types II and IV is always RW1, whatever
#' `temporal_model` is. Structure matrices are scaled and the constraints make
#' the interaction identifiable from the main effects (Goicoa et al. 2018). Cost
#' grows with the number of constraints (areas for II, periods for III, their sum
#' for IV); types II and IV are not practical for thousands of areas.
#'
#' @section PC priors:
#'
#' For the BYM2, Besag and IID spatial models, penalised-complexity (PC) priors are used
#' for the precision hyperparameter: \eqn{P(\sigma > u) = \alpha} where
#' `pc_prior_u` and `pc_prior_alpha` control the tail probability. Default
#' values `u = 0.5`, `alpha = 0.01` are weakly informative and suitable for
#' standardised disease mapping. `"bym"` uses `loggamma(1, 0.01)` on both
#' precisions and ignores `pc_prior_u` and `pc_prior_alpha`. The temporal effect
#' and the interaction always use `u = 0.5`, `alpha = 0.01`. The BYM2 mixing
#' parameter has a PC prior with \eqn{P(\varphi < 0.5) = 0.5}.
#'
#' @section Missing data and calendar:
#'
#' Area-period cells absent from `df` are unobserved, never zero: they do not
#' enter the likelihood and do not appear in `$rr`. If a zero count is stored as
#' an absent row, add the zero before fitting. Periods with no row at all stay on
#' the time axis, so the random walk is not shortened. Rows with a missing
#' covariate leave the likelihood and get `NA` results. To forecast, add future
#' rows with the covariates and offset filled in and `NA` in the outcome.
#'
#' @param df A `data.frame` or `climasus_df` (typically from
#'   [sus_data_aggregate()] after [sus_spatial_join()] / climate joins) with
#'   one row per area-time cell. Must contain `code_muni` (IBGE code), the
#'   `outcome` column, the `time_col` column, every column in `covariates`
#'   and `offset`. The panel must be (nearly) balanced: a missing-cell
#'   fraction under 5% only warns, larger gaps error; repeated cells error. The
#'   municipalities must be those of `W`; they are matched by code (6 or 7
#'   digits), so neither row order nor the region order of `W` matters. If `W`
#'   carries no codes, its regions are assumed to be in sorted `code_muni`
#'   order, with a warning.
#' @param outcome Character scalar. Name of the response (count) column in
#'   `df`, e.g. `"deaths"`. `NA` values are passed to INLA as missing
#'   (warning).
#' @param W A `climasus_weights` object from [sus_mod_spatial_weights()]
#'   with a `$W` matrix or a `$nb` neighbour list (used to build the INLA
#'   graph). Errors otherwise.
#' @param time_col Character scalar. Name of the time column in `df`: `Date`
#'   or `POSIXt` (grouped by `time_unit`), numeric/integer (integer time key,
#'   `time_unit` ignored; `YYYYMM` values are read as calendar months), or
#'   character/factor (each unique value is one period, sorted by factor level;
#'   absent periods cannot be detected). Default `"date"`.
#' @param time_unit Character scalar. How `Date` values are grouped into
#'   periods: `"year"`, `"month"`, `"week"` (ISO 8601), or `"auto"` (year if the range
#'   exceeds 2 years, month if over 60 days, otherwise week). The signature
#'   default is the first option, `"year"` (not `"auto"`). Ignored for
#'   non-date `time_col`.
#' @param covariates Character vector of column names in `df` included as
#'   fixed effects, e.g. `c("temp_mean", "prec_total")`. `NULL` (default)
#'   fits an intercept-only fixed part. Missing columns error.
#' @param offset Character scalar or `NULL`. Name of an **expected counts**
#'   column (natural scale, positive, no `NA`), e.g.
#'   `population * sum(deaths) / sum(population)`; the likelihood uses
#'   `log(offset)`. A population column is accepted, but `$rr` is then a rate and
#'   thresholds around 1 are meaningless; without offset `$rr` is a mean count.
#'   Both cases warn. For `family = "binomial"` it is the number of trials
#'   (default 1). Not accepted for `"gaussian"`. Default `NULL`.
#' @param family Character scalar. Likelihood: `"poisson"` (default),
#'   `"nbinomial"`, `"binomial"`, or `"gaussian"`. RR and `p_exceed` are
#'   defined only for `"poisson"`/`"nbinomial"` and are `NA` otherwise.
#' @param spatial_model Character scalar. `"bym2"` (default), `"bym"`,
#'   `"besag"`, or `"iid"`. See **Spatial model options**.
#' @param temporal_model Character scalar. `"rw1"` (default), `"rw2"`,
#'   `"ar1"`, or `"iid_time"` (INLA `iid`).
#' @param interaction_type Character scalar. Knorr-Held (2000) space-time
#'   interaction: `"none"` (default), `"I"`, `"II"`, `"III"`, or `"IV"`. See
#'   **Knorr-Held interaction types**.
#' @param pc_prior_u Positive numeric scalar. PC prior `u` in
#'   \eqn{P(\sigma > u) = \alpha}. Default `0.5`.
#' @param pc_prior_alpha Numeric scalar in (0, 1). PC prior tail probability
#'   \eqn{\alpha}. Default `0.01`.
#' @param compute_waic Logical scalar. Compute WAIC (`$waic`). Default `TRUE`.
#'   DIC is always computed (`$dic`).
#' @param compute_cpo Logical scalar. Compute CPO/PIT (slower), returned in
#'   `$cpo`. Default `FALSE`.
#' @param exceedance_threshold Positive numeric scalar. RR threshold for
#'   `p_exceed` = \eqn{P(RR > threshold)}, from the posterior quantiles of the
#'   linear predictor. Default `1.0`.
#' @param n_samples Positive integer. Reserved and currently unused: no
#'   posterior sampling is performed (credible intervals come from INLA
#'   quantiles). Default `1000L`.
#' @param seed Integer scalar. Passed to `set.seed()` before fitting. Default
#'   `42L`.
#' @param lang Character scalar. Message language: `"pt"` (default), `"en"`,
#'   or `"es"`; anything else errors (`match.arg`).
#' @param verbose Logical scalar. Emit progress messages via \pkg{cli}.
#'   Default `TRUE`.
#'
#' @return A named list of class `c("climasus_spacetime_bayes", "list")` with
#'   the following slots:
#'   \describe{
#'     \item{`$fixed`}{`data.frame` with columns `term`, `mean`, `sd`,
#'       `lower95`, `upper95`, `mode` (posterior fixed-effect summaries).}
#'     \item{`$rr`}{`data.frame` with columns `code_muni`, `time_idx`,
#'       `rr_mean` (posterior mean), `rr_lower95`, `rr_upper95`, `p_exceed`
#'       (relative risk per observed space-time cell with exceedance
#'       probability).}
#'     \item{`$spatial_re`}{`data.frame` with columns `code_muni`, `phi_mean`,
#'       `phi_sd` (posterior summaries of the spatial random effect; for
#'       `"bym2"` and `"bym"`, the total of structured and unstructured parts).}
#'     \item{`$temporal_re`}{`data.frame` with columns `time_idx`, `psi_mean`,
#'       `psi_sd` (posterior summaries of structured temporal random effect).}
#'     \item{`$interaction_re`}{`data.frame` with columns `code_muni`,
#'       `time_idx`, `gamma_mean`, `gamma_sd`, or `NULL` if
#'       `interaction_type = "none"`.}
#'     \item{`$fitted`}{Numeric vector of posterior mean fitted values, in the
#'       row order of `$rr`: expected counts (`"poisson"`, `"nbinomial"`),
#'       probability (`"binomial"`) or mean (`"gaussian"`).}
#'     \item{`$family`, `$temporal_model`}{Likelihood family and temporal
#'       model used (also in `$model_spec`); read by
#'       [sus_mod_spacetime_predict()].}
#'     \item{`$data_last_obs`}{`data.frame` with `code_muni` and `covariates`
#'       at each area's last observed period.}
#'     \item{`$time_keys`, `$time_unit`}{Calendar key of each `time_idx`
#'       (`1..T`): year (`2019`), `YYYYMM`, `YYYYWW` (ISO year and week), or the raw integer when
#'       `time_col` is not a date; `$time_unit` is `"year"`, `"month"`,
#'       `"week"` or `"numeric"`.}
#'     \item{`$waic`}{Named list with `$waic` (scalar) and `$p_eff` (effective
#'       number of parameters), or `NULL` if `compute_waic = FALSE`.}
#'     \item{`$dic`}{Named list with `$dic` (scalar) and `$p_d` (effective
#'       parameters), or `NULL`.}
#'     \item{`$cpo`}{List with `$cpo`, `$pit` and `$failure` in the row order of
#'       `$rr`, or `NULL` if `compute_cpo = FALSE`.}
#'     \item{`$rr_quantiles`}{`data.frame` with `code_muni`, `time_idx` and the
#'       posterior quantiles of \eqn{\log(RR)} (`q0.001` ... `q0.999`), read by
#'       [sus_mod_spacetime_exceedance()].}
#'     \item{`$forecast`}{List with the posterior covariance of fixed and
#'       temporal effects and the variances read by
#'       [sus_mod_spacetime_predict()].}
#'     \item{`$model_spec`}{Named list with `$spatial_model`,
#'       `$temporal_model`, `$interaction_type`, `$family`, `$offset`,
#'       `$obs_offset_ratio` (total observed / total offset) and
#'       `$exceedance_threshold`.}
#'     \item{`$call`}{The matched call.}
#'     \item{`$n_areas`}{Integer. Number of unique municipalities.}
#'     \item{`$n_times`}{Integer. Number of time periods, absent ones included.}
#'   }
#'
#' @references
#' Knorr-Held, L. (2000). Bayesian modelling of inseparable space-time
#' variation in disease risk. \emph{Statistics in Medicine}, 19(17-18),
#' 2555-2567.
#'
#' Goicoa, T., Adin, A., Ugarte, M. D., & Hodges, J. S. (2018). In
#' spatio-temporal disease mapping models, identifiability constraints affect PQL
#' and INLA results. \emph{Stochastic Environmental Research and Risk
#' Assessment}, 32(3), 749-770. \doi{10.1007/s00477-017-1405-0}
#'
#' Riebler, A., Sorbye, S. H., Simpson, D., & Rue, H. (2016). An intuitive
#' Bayesian spatial model for disease mapping that accounts for scaling.
#' \emph{Statistical Methods in Medical Research}, 25(4), 1145-1165.
#'
#' Rue, H., Martino, S., & Chopin, N. (2009). Approximate Bayesian inference
#' for latent Gaussian models using integrated nested Laplace approximations.
#' \emph{Journal of the Royal Statistical Society B}, 71(2), 319-392.
#'
#' Blangiardo, M., & Cameletti, M. (2015). \emph{Spatial and Spatio-temporal
#' Bayesian Models with R-INLA}. Wiley.
#'
#' Besag, J., York, J., & Mollie, A. (1991). Bayesian image restoration, with
#' two applications in spatial statistics. \emph{Annals of the Institute of
#' Statistical Mathematics}, 43(1), 1-20.
#'
#' @seealso
#' [sus_mod_spatial_weights()] to build the required adjacency object,
#' [sus_mod_spatial_bayes()] for purely cross-sectional spatial Bayesian
#' models (CARBayes), [sus_mod_dlnm()] for time-series DLNM models.
#'
#' @examples
#' \dontrun{
#' library(climasus4r)
#' library(geobr)
#'
#' # Build spatial weights for Rio Grande do Norte
#' shp <- geobr::read_municipality(code_muni = "RN", year = 2022)
#' W   <- sus_mod_spatial_weights(shp, return_matrix = TRUE)
#'
#' # Prepare aggregated health-climate panel data (areas x time periods)
#' # agg <- sus_data_aggregate(cleaned_df) |>
#' #          sus_climate_inmet() |>
#' #          sus_climate_aggregate(temporal_strategy = "exact")
#'
#' # Expected counts under the overall rate (indirect standardisation)
#' agg$expected <- agg$population * sum(agg$deaths) / sum(agg$population)
#'
#' # BYM2 spatiotemporal model with Poisson family
#' result <- sus_mod_spacetime_bayes(
#'   df               = agg,
#'   outcome          = "deaths",
#'   W                = W,
#'   time_col         = "date",
#'   time_unit        = "month",
#'   covariates       = c("temp_mean", "prec_total"),
#'   offset           = "expected",
#'   family           = "poisson",
#'   spatial_model    = "bym2",
#'   temporal_model   = "rw1",
#'   interaction_type = "I",
#'   pc_prior_u       = 0.5,
#'   pc_prior_alpha   = 0.01,
#'   compute_waic     = TRUE,
#'   n_samples        = 1000L,
#'   seed             = 42L,
#'   lang             = "pt"
#' )
#'
#' print(result)
#' result$fixed
#' result$rr
#' result$spatial_re
#' result$temporal_re
#' result$waic
#' }
#'
#' @export
#' @importFrom stats as.formula quantile sd
#' @importFrom cli cli_h1 cli_dl cli_rule cli_text cli_alert_success
#'   cli_alert_warning cli_progress_step cli_abort
#' @importFrom glue glue
#' @importFrom rlang check_installed env
sus_mod_spacetime_bayes <- function(
    df,
    outcome,
    W,
    time_col          = "date",
    time_unit         = c("year", "month", "week", "auto"),
    covariates        = NULL,
    offset            = NULL,
    family            = c("poisson", "nbinomial", "binomial", "gaussian"),
    spatial_model     = c("bym2", "bym", "besag", "iid"),
    temporal_model    = c("rw1", "rw2", "ar1", "iid_time"),
    interaction_type  = c("none", "I", "II", "III", "IV"),
    pc_prior_u        = 0.5,
    pc_prior_alpha    = 0.01,
    compute_waic      = TRUE,
    compute_cpo       = FALSE,
    exceedance_threshold = 1.0,
    n_samples         = 1000L,
    seed              = 42L,
    lang              = "pt",
    verbose           = TRUE
) {
  .call          <- match.call()
  time_unit      <- match.arg(time_unit)
  family         <- match.arg(family)
  spatial_model  <- match.arg(spatial_model)
  temporal_model <- match.arg(temporal_model)
  interaction_type <- match.arg(interaction_type)
  lang           <- match.arg(lang, c("pt", "en", "es"))

  # ── 0. INLA availability check ──────────────────────────────────────────────
  if (verbose) cli::cli_progress_step(.stl("step_check_pkgs", lang))

  if (!requireNamespace("INLA", quietly = TRUE)) {
    cli::cli_abort(c(
      .stl("err_no_inla", lang),
      "i" = .stl("err_inla_install", lang),
      "i" = .stl("err_inla_alt", lang)
    ))
  }

  # ── 1. input validation ──────────────────────────────────────────────────────
  if (verbose) cli::cli_progress_step(.stl("step_validate", lang))

  if (!("code_muni" %in% names(df))) {
    cli::cli_abort(.stl("err_no_muni", lang))
  }

  avail <- paste(names(df), collapse = ", ")
  if (!(outcome %in% names(df))) {
    cli::cli_abort(.stl("err_no_outcome", lang,
                        outcome = outcome, avail = avail))
  }

  if (!(time_col %in% names(df))) {
    cli::cli_abort(.stl("err_no_time", lang, time_col = time_col))
  }

  if (!inherits(W, "climasus_weights")) {
    cli::cli_abort(.stl("err_not_weights", lang))
  }

  if (!is.null(covariates) && length(covariates) > 0L) {
    missing_cov <- setdiff(covariates, names(df))
    if (length(missing_cov) > 0L) {
      cli::cli_abort(
        .stl("err_bad_covariate", lang,
             missing = paste(missing_cov, collapse = ", "))
      )
    }
  }

  if (!is.null(offset) && !(offset %in% names(df))) {
    cli::cli_abort(.stl("err_bad_offset", lang, offset = offset))
  }

  if (!is.numeric(exceedance_threshold) || length(exceedance_threshold) != 1L ||
      !isTRUE(exceedance_threshold > 0)) {
    cli::cli_abort(.stl("err_bad_threshold", lang))
  }

  if (!is.null(offset)) {
    if (family == "gaussian") cli::cli_abort(.stl("err_offset_gaussian", lang))
    off   <- df[[offset]]
    n_bad <- if (is.numeric(off)) sum(!is.finite(off) | off <= 0) else length(off)
    if (n_bad > 0L) {
      cli::cli_abort(.stl("err_offset_values", lang, n = n_bad, offset = offset))
    }
  }

  # ── 2. build integer area and time indices ────────────────────────────────
  # sort by code_muni then time_col to get a consistent panel ordering
  df <- as.data.frame(df)

  n_bad <- sum(is.na(df[["code_muni"]]) | is.na(df[[time_col]]))
  if (n_bad > 0L) {
    cli::cli_abort(.stl("err_na_index", lang, n = n_bad, time_col = time_col))
  }

  time_info   <- .build_time_index(df[[time_col]], time_unit)
  time_idx_v  <- time_info$index      # integer 1..T per row
  n_times     <- time_info$n

  area_keys   <- sort(unique(df[["code_muni"]]))
  area_idx_v  <- match(df[["code_muni"]], area_keys)
  n_areas     <- length(area_keys)

  n_w <- W$n_regions
  if (n_areas != n_w) {
    cli::cli_abort(
      .stl("err_n_mismatch", lang, n_areas = n_areas, n_w = n_w)
    )
  }

  # position of each area in W: the graph below is reordered to area_keys
  area_pos <- .st_match_areas(area_keys, W)
  if (is.null(area_pos)) {
    if (spatial_model != "iid" || interaction_type %in% c("III", "IV")) {
      cli::cli_warn(.stl("warn_w_unnamed", lang))
    }
    area_pos <- seq_len(n_areas)
  } else if (anyNA(area_pos)) {
    cli::cli_abort(
      .stl("err_areas_differ", lang,
           ids = paste(utils::head(area_keys[is.na(area_pos)], 5L), collapse = ", "))
    )
  }

  # sort rows: area first, then time
  ord    <- order(area_idx_v, time_idx_v)
  df     <- df[ord, , drop = FALSE]
  area_idx_v <- area_idx_v[ord]
  time_idx_v <- time_idx_v[ord]

  n_dup <- sum(duplicated(cbind(area_idx_v, time_idx_v)))
  if (n_dup > 0L) {
    cli::cli_abort(.stl("err_duplicated", lang, n = n_dup))
  }

  if (length(time_info$gaps) > 0L) {
    cli::cli_warn(
      .stl("warn_time_gaps", lang, n = length(time_info$gaps),
           keys = paste(utils::head(time_info$gaps, 5L), collapse = ", "))
    )
  }

  n_rows   <- nrow(df)
  n_obs_t  <- n_times - length(time_info$gaps)
  expected <- n_areas * n_obs_t

  if (n_rows != expected) {
    if ((expected - n_rows) / expected >= 0.05) {
      cli::cli_abort(
        .stl("err_unbalanced", lang,
             n_rows   = n_rows,
             n_areas  = n_areas,
             n_times  = n_obs_t,
             expected = expected)
      )
    }
    cli::cli_warn(.stl("warn_missing_cells", lang, n = expected - n_rows))
  }

  if (verbose) {
    cli::cli_progress_step(
      .stl("step_sort", lang, n_areas = n_areas, n_times = n_times)
    )
  }

  # NA check on outcome (INLA treats NAs as missing - just warn)
  n_na <- sum(is.na(df[[outcome]]))
  if (n_na > 0L && verbose) {
    cli::cli_alert_warning(
      .stl("warn_na_outcome", lang, n_na = n_na, outcome = outcome)
    )
  }

  # ── 3. build adjacency graph for INLA ────────────────────────────────────
  if (!is.null(W$W)) {
    W_mat <- W$W
  } else {
    W_mat <- spdep::nb2mat(W$nb, style = "B", zero.policy = TRUE)
  }
  W_mat <- unname(as.matrix(W_mat)[area_pos, area_pos, drop = FALSE] != 0) * 1L
  storage.mode(W_mat) <- "numeric"

  .st_graph <- INLA::inla.matrix2graph(W_mat)

  # ── 4. build INLA data frame ──────────────────────────────────────────────
  # Attach computed indices as columns for the formula
  df[[".area_idx_st"]] <- area_idx_v
  df[[".time_idx_st"]] <- time_idx_v
  # RR scale check: expected counts give a total ratio near 1
  obs_ratio <- if (is.null(offset)) mean(df[[outcome]], na.rm = TRUE) else
    sum(df[[outcome]], na.rm = TRUE) / sum(df[[offset]][!is.na(df[[outcome]])])
  if (family %in% c("poisson", "nbinomial") &&
      !isTRUE(obs_ratio > 0.2 && obs_ratio < 5)) {
    cli::cli_warn(.stl("warn_rr_scale", lang, ratio = signif(obs_ratio, 3)))
  }

  # INLA reads a missing covariate as zero: take those rows out of the likelihood
  cov_na <- if (length(covariates) > 0L) {
    !stats::complete.cases(df[, covariates, drop = FALSE])
  } else {
    rep(FALSE, n_rows)
  }
  if (any(cov_na)) {
    cli::cli_warn(.stl("warn_na_covariate", lang, n = sum(cov_na)))
    df[[outcome]][cov_na] <- NA
  }

  # Space-time interaction index: Kronecker row index
  df[["area.time"]]    <- (area_idx_v - 1L) * n_times + time_idx_v

  # ── 6. build INLA formula components ─────────────────────────────────────
  if (verbose) {
    fml_preview <- paste0(
      outcome, " ~ 1 [spatial=", spatial_model,
      " temporal=", temporal_model,
      " interaction=", interaction_type, "]"
    )
    cli::cli_progress_step(
      .stl("step_formula", lang, fml = fml_preview)
    )
  }

  # -- 6a. fixed effects --
  cov_rhs <- if (!is.null(covariates) && length(covariates) > 0L) {
    paste(covariates, collapse = " + ")
  } else {
    character(0L)
  }

  # -- 6b. spatial random effect --
  spatial_term <- switch(
    spatial_model,
    bym2 = paste0(
      "f(.area_idx_st, model='bym2', graph=.st_graph,",
      " scale.model=TRUE,",
      " hyper=list(",
      "   phi=list(prior='pc', param=c(0.5, 0.5), initial=-3),",
      "   prec=list(prior='pc.prec', param=c(", pc_prior_u, ",",
      pc_prior_alpha, "), initial=5)",
      " ))"
    ),
    bym = paste0(
      "f(.area_idx_st, model='bym', graph=.st_graph,",
      " scale.model=TRUE,",
      " hyper=list(",
      "   prec.unstruct=list(prior='loggamma', param=c(1,0.01)),",
      "   prec.spatial=list(prior='loggamma', param=c(1,0.01))",
      " ))"
    ),
    besag = paste0(
      "f(.area_idx_st, model='besag', graph=.st_graph,",
      " scale.model=TRUE,",
      " hyper=list(prec=list(prior='pc.prec', param=c(",
      pc_prior_u, ",", pc_prior_alpha, "))))"
    ),
    iid = paste0(
      "f(.area_idx_st, model='iid',",
      " hyper=list(prec=list(prior='pc.prec', param=c(",
      pc_prior_u, ",", pc_prior_alpha, "))))"
    )
  )

  # -- 6c. temporal random effect --
  temporal_inla_model <- switch(
    temporal_model,
    rw1      = "rw1",
    rw2      = "rw2",
    ar1      = "ar1",
    iid_time = "iid"
  )
  temporal_term <- paste0(
    "f(.time_idx_st, model='", temporal_inla_model, "',",
    " values=seq_len(n_times),",
    if (temporal_model %in% c("rw1", "rw2")) " scale.model=TRUE,",
    " hyper=list(prec=list(prior='pc.prec', param=c(0.5, 0.01))))"
  )

  # -- 6d. space-time interaction --
  interaction_term <- NULL
  if (interaction_type != "none") {
    if (interaction_type %in% c("III", "IV") && verbose) {
      cli::cli_alert_info(
        .stl("warn_interaction_graph", lang, type = interaction_type)
      )
    }
    interaction_term <- if (interaction_type == "I") {
      paste0(
        "f(area.time, model='iid', values=seq_len(n_areas * n_times),",
        " hyper=list(prec=list(prior='pc.prec', param=c(0.5,0.01))))"
      )
    } else {
      .st_int <- .st_interaction(interaction_type, W_mat, n_times)
      paste0(
        "f(area.time, model='generic0', Cmatrix=.st_int$Q,",
        " values=seq_len(n_areas * n_times),",
        " extraconstr=list(A=.st_int$A, e=rep(0, nrow(.st_int$A))),",
        " rankdef=nrow(.st_int$A),",
        " hyper=list(prec=list(prior='pc.prec', param=c(0.5,0.01))))"
      )
    }
  }

  # -- 6e. assemble formula --
  rhs_parts <- c(
    "1",
    cov_rhs,
    spatial_term,
    temporal_term,
    interaction_term
  )
  rhs_parts <- rhs_parts[nzchar(rhs_parts)]
  fml_str   <- paste0(outcome, " ~ ", paste(rhs_parts, collapse = " + "))
  # this frame: f() must find the graph and structure matrices built above
  fml       <- stats::as.formula(fml_str, env = environment())

  # ── 7. offset vector ─────────────────────────────────────────────────────
  E_vec <- if (!is.null(offset)) {
    as.numeric(df[[offset]])
  } else {
    rep(1.0, n_rows)
  }
  # Passed as a data column: inla() evaluates `E` in `data` and then in the
  # formula's environment, and silently falls back to E = 1 if it is not found.
  df[[".E_st"]] <- E_vec
  df <- df[, unique(c("code_muni", outcome, covariates, ".area_idx_st",
                      ".time_idx_st", "area.time", ".E_st")), drop = FALSE]

  # Joint posterior covariance of intercept, covariates and temporal effects,
  # needed by sus_mod_spacetime_predict()
  num_cov  <- all(vapply(df[covariates], is.numeric, logical(1L)))
  lc_terms <- c("(Intercept)", if (num_cov) covariates)
  lincomb  <- lapply(lc_terms, function(nm) {
    INLA::inla.make.lincomb(stats::setNames(list(1), nm))[[1L]]
  })
  lc_time  <- seq_len(n_times)
  lincomb  <- c(lincomb, lapply(lc_time, function(k) {
    INLA::inla.make.lincomb(.time_idx_st = replace(rep(NA, n_times), k, 1))[[1L]]
  }))
  names(lincomb) <- c(lc_terms, paste0("psi_", lc_time))

  # ── 8. control objects ────────────────────────────────────────────────────
  control_compute <- list(
    dic         = TRUE,
    waic        = compute_waic,
    cpo         = compute_cpo,
    config      = FALSE
  )
  control_predictor <- list(compute = TRUE, link = 1)

  # ── 9. fit INLA model ─────────────────────────────────────────────────────
  if (verbose) {
    cli::cli_progress_step(
      .stl("step_fit", lang,
           family           = family,
           spatial_model    = spatial_model,
           temporal_model   = temporal_model,
           interaction_type = interaction_type)
    )
  }

  set.seed(seed)

  fit <- INLA::inla(
    formula           = fml,
    family            = family,
    data              = df,
    quantiles         = .st_quantile_probs,
    E                 = .E_st,
    Ntrials           = .E_st,
    lincomb           = lincomb,
    control.inla      = list(lincomb.derived.correlation.matrix = TRUE),
    control.compute   = control_compute,
    control.predictor = control_predictor,
    verbose           = FALSE
  )

  lp <- fit$summary.linear.predictor
  if (identical(fit$ok, FALSE) || !all(is.finite(lp[["mean"]]))) {
    cli::cli_abort(.stl("err_inla_failed", lang))
  }
  mode_status <- fit$mode$mode.status
  if (length(mode_status) == 1L && !identical(as.integer(mode_status), 0L)) {
    cli::cli_warn(.stl("warn_inla_mode", lang, status = mode_status))
  }

  # ── 10. extract results ───────────────────────────────────────────────────
  if (verbose) cli::cli_progress_step(.stl("step_extract", lang))

  # -- 10a. fixed effects ---------------------------------------------------
  fe_sum  <- fit$summary.fixed
  fe_names <- rownames(fe_sum)

  fixed_df <- data.frame(
    term    = fe_names,
    mean    = as.numeric(fe_sum[, "mean"]),
    sd      = as.numeric(fe_sum[, "sd"]),
    lower95 = as.numeric(fe_sum[, "0.025quant"]),
    upper95 = as.numeric(fe_sum[, "0.975quant"]),
    mode    = as.numeric(fe_sum[, "mode"]),
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  # -- 10b. spatial random effect (area-level) ------------------------------
  # For bym2/bym: INLA returns summary for the full effect under the first
  # component name; for besag/iid it is direct.
  re_names <- names(fit$summary.random)

  spatial_re_name <- ".area_idx_st"
  spatial_sum <- if (spatial_re_name %in% re_names) {
    fit$summary.random[[spatial_re_name]]
  } else {
    NULL
  }

  if (!is.null(spatial_sum)) {
    # For BYM2/BYM INLA returns 2*n_areas rows (structured + unstructured);
    # use only first n_areas rows (total effect or spatial component)
    n_sp <- min(nrow(spatial_sum), n_areas)
    spatial_re_df <- data.frame(
      code_muni = area_keys[seq_len(n_sp)],
      phi_mean  = as.numeric(spatial_sum[seq_len(n_sp), "mean"]),
      phi_sd    = as.numeric(spatial_sum[seq_len(n_sp), "sd"]),
      stringsAsFactors = FALSE,
      row.names = NULL
    )
  } else {
    spatial_re_df <- data.frame(
      code_muni = area_keys,
      phi_mean  = rep(NA_real_, n_areas),
      phi_sd    = rep(NA_real_, n_areas),
      stringsAsFactors = FALSE,
      row.names = NULL
    )
  }

  # -- 10c. temporal random effect ------------------------------------------
  temporal_re_name <- ".time_idx_st"
  temporal_sum <- if (temporal_re_name %in% re_names) {
    fit$summary.random[[temporal_re_name]]
  } else {
    NULL
  }

  if (!is.null(temporal_sum)) {
    n_tp <- min(nrow(temporal_sum), n_times)
    temporal_re_df <- data.frame(
      time_idx = seq_len(n_tp),
      psi_mean = as.numeric(temporal_sum[seq_len(n_tp), "mean"]),
      psi_sd   = as.numeric(temporal_sum[seq_len(n_tp), "sd"]),
      stringsAsFactors = FALSE,
      row.names = NULL
    )
  } else {
    temporal_re_df <- data.frame(
      time_idx = seq_len(n_times),
      psi_mean = rep(NA_real_, n_times),
      psi_sd   = rep(NA_real_, n_times),
      stringsAsFactors = FALSE,
      row.names = NULL
    )
  }

  # -- 10d. interaction random effect ---------------------------------------
  interaction_re_df <- NULL
  if (interaction_type != "none") {
    inter_sum <- if ("area.time" %in% re_names) {
      fit$summary.random[["area.time"]]
    } else {
      NULL
    }
    if (!is.null(inter_sum)) {
      # recover area and time from the Kronecker index returned by INLA
      ai_seq <- as.integer((inter_sum[["ID"]] - 1L) %/% n_times) + 1L
      ti_seq <- as.integer((inter_sum[["ID"]] - 1L) %%  n_times) + 1L
      interaction_re_df <- data.frame(
        code_muni  = area_keys[ai_seq],
        time_idx   = ti_seq,
        gamma_mean = as.numeric(inter_sum[, "mean"]),
        gamma_sd   = as.numeric(inter_sum[, "sd"]),
        stringsAsFactors = FALSE,
        row.names  = NULL
      )
    }
  }

  # -- 10e. fitted values (posterior mean, response scale) ------------------
  fitted_vals <- fit$summary.fitted.values[, "mean"]
  if (family == "poisson" || family == "nbinomial") {
    fitted_vals <- fitted_vals * E_vec
  }
  fitted_vals[cov_na] <- NA_real_

  # -- 10f. relative risks and exceedance probabilities --------------------
  if (verbose) {
    cli::cli_progress_step(
      .stl("step_exceed", lang, threshold = exceedance_threshold)
    )
  }

  # RR = exp(eta), E excluded; defined only for the log-link families.
  # rr_mean is E[exp(eta)], not exp(E[eta]).
  eta_q <- as.matrix(lp[, paste0(.st_quantile_probs, "quant")])
  no_rr <- cov_na | !(family %in% c("poisson", "nbinomial"))
  eta_q[no_rr, ] <- NA_real_
  rr_mean_v  <- ifelse(no_rr, NA_real_, fit$summary.fitted.values[, "mean"])
  rr_lower_v <- exp(eta_q[, "0.025quant"])
  rr_upper_v <- exp(eta_q[, "0.975quant"])
  p_exceed_v <- .st_tail_prob(eta_q, log(exceedance_threshold))

  rr_df <- data.frame(
    code_muni  = df[["code_muni"]],
    time_idx   = time_idx_v,
    rr_mean    = as.numeric(rr_mean_v),
    rr_lower95 = as.numeric(rr_lower_v),
    rr_upper95 = as.numeric(rr_upper_v),
    p_exceed   = as.numeric(p_exceed_v),
    stringsAsFactors = FALSE,
    row.names  = NULL
  )

  # log-RR posterior quantiles, for exceedances at other thresholds
  rr_quantiles <- data.frame(rr_df[, c("code_muni", "time_idx")], unname(eta_q))
  names(rr_quantiles) <- c("code_muni", "time_idx",
                           paste0("q", .st_quantile_probs))

  # -- what a forecast needs beyond the posterior summaries -----------------
  post_var <- function(term) {        # E[1/precision | data]
    m <- fit$marginals.hyperpar[[paste("Precision for", term)]]
    if (is.null(m)) NA_real_ else INLA::inla.emarginal(function(x) 1 / x, m)
  }
  # scale.model divides the innovation variance by the generalised variance
  rw_scale <- function(order) {
    exp(mean(log(.st_ginv_diag(crossprod(diff(diag(n_times), differences = order))))))
  }
  rho <- fit$summary.hyperpar[["mean"]][
    match("Rho for .time_idx_st", rownames(fit$summary.hyperpar))]
  forecast <- list(
    lincomb_cov = fit$misc$lincomb.derived.covariance.matrix,
    temporal_var = post_var(".time_idx_st") / switch(
      temporal_model, rw1 = rw_scale(1L), rw2 = rw_scale(2L), 1),
    temporal_rho = rho
  )
  if (interaction_type != "none") {
    forecast$interaction_var <- data.frame(
      code_muni = area_keys,
      var = post_var("area.time") *
        (if (interaction_type == "I") 1 else .st_int$slice_var) /
        (if (interaction_type %in% c("II", "IV")) rw_scale(1L) else 1)
    )
  }

  cpo_out <- NULL
  if (compute_cpo) {
    cpo_out <- list(cpo = fit$cpo$cpo, pit = fit$cpo$pit, failure = fit$cpo$failure)
    if (is.null(cpo_out$cpo)) cli::cli_warn(.stl("warn_no_cpo", lang))
  }

  # -- 10g. model fit criteria: WAIC and DIC --------------------------------
  waic_out <- NULL
  if (compute_waic) {
    tryCatch({
      waic_val <- fit$waic$waic
      p_eff    <- fit$waic$p.eff
      if (!is.null(waic_val)) {
        waic_out <- list(waic = as.numeric(waic_val),
                         p_eff = as.numeric(p_eff))
      } else {
        if (verbose) cli::cli_alert_warning(.stl("warn_no_waic", lang))
      }
    }, error = function(e) {
      if (verbose) cli::cli_alert_warning(.stl("warn_no_waic", lang))
    })
  }

  dic_out <- tryCatch({
    dic_val <- fit$dic$dic
    p_d     <- fit$dic$p.eff
    if (!is.null(dic_val)) {
      list(dic = as.numeric(dic_val), p_d = as.numeric(p_d))
    } else {
      NULL
    }
  }, error = function(e) NULL)

  # ── 11. done message ──────────────────────────────────────────────────────
  if (verbose) {
    waic_str <- if (!is.null(waic_out)) {
      formatC(waic_out$waic, digits = 2, format = "f")
    } else "NA"
    dic_str <- if (!is.null(dic_out)) {
      formatC(dic_out$dic, digits = 2, format = "f")
    } else "NA"
    cli::cli_alert_success(
      .stl("done", lang,
           waic_val = waic_str,
           dic_val  = dic_str,
           n_areas  = n_areas,
           n_times  = n_times)
    )
  }

  # ── 12. assemble output ────────────────────────────────────────────────────
  # last observed covariate values per area (used by sus_mod_spacetime_predict)
  last_obs_cols <- c("code_muni", covariates)
  data_last_obs <- df[!duplicated(df[["code_muni"]], fromLast = TRUE),
                      last_obs_cols, drop = FALSE]
  row.names(data_last_obs) <- NULL

  structure(
    list(
      fixed          = fixed_df,
      rr             = rr_df,
      spatial_re     = spatial_re_df,
      temporal_re    = temporal_re_df,
      interaction_re = interaction_re_df,
      fitted         = as.numeric(fitted_vals),
      waic           = waic_out,
      dic            = dic_out,
      cpo            = cpo_out,
      rr_quantiles   = rr_quantiles,
      forecast       = forecast,
      model_spec     = list(
        spatial_model    = spatial_model,
        temporal_model   = temporal_model,
        interaction_type = interaction_type,
        family           = family,
        offset           = offset,
        obs_offset_ratio = obs_ratio,
        exceedance_threshold = exceedance_threshold
      ),
      family         = family,
      temporal_model = temporal_model,
      data_last_obs  = data_last_obs,
      time_keys      = time_info$keys,
      time_unit      = time_info$unit,
      call     = .call,
      n_areas  = n_areas,
      n_times  = n_times
    ),
    class = c("climasus_spacetime_bayes", "list")
  )
}

# =============================================================================
# S3 METHODS
# =============================================================================

#' Print method for climasus_spacetime_bayes objects
#'
#' Displays a formatted summary of the spatiotemporal Bayesian model fit,
#' including model specification, goodness-of-fit statistics, posterior
#' fixed-effect estimates with 95% credible intervals, and a summary of
#' relative risks across the space-time grid.
#'
#' @param x A `climasus_spacetime_bayes` object from
#'   [sus_mod_spacetime_bayes()].
#' @param n_fixed Integer. Maximum number of fixed-effect rows to display.
#'   Default `10L`.
#' @param ... Additional arguments (ignored).
#'
#' @return Invisibly returns `x`.
#'
#' @export
print.climasus_spacetime_bayes <- function(x, n_fixed = 10L, ...) {
  cli::cli_h1(
    paste0(
      "climasus4r -- Bayesian Spatiotemporal Model",
      " ({.cls climasus_spacetime_bayes})"
    )
  )

  # -- model specification ---------------------------------------------------
  ms <- x$model_spec
  cli::cli_rule(left = "Model Specification")
  cli::cli_dl(c(
    "Spatial effect"  = ms$spatial_model,
    "Temporal effect" = ms$temporal_model,
    "Interaction"     = ms$interaction_type,
    "Family"          = ms$family
  ))

  # -- fit statistics --------------------------------------------------------
  cli::cli_rule(left = "Fit Statistics")
  waic_str <- if (!is.null(x$waic)) {
    paste0(formatC(x$waic$waic, digits = 2, format = "f"),
           "  (p_eff = ",
           formatC(x$waic$p_eff, digits = 1, format = "f"), ")")
  } else {
    "not computed"
  }
  dic_str <- if (!is.null(x$dic)) {
    paste0(formatC(x$dic$dic, digits = 2, format = "f"),
           "  (p_d = ",
           formatC(x$dic$p_d, digits = 1, format = "f"), ")")
  } else {
    "not computed"
  }
  cli::cli_dl(c(
    "WAIC"       = waic_str,
    "DIC"        = dic_str,
    "Areas"      = as.character(x$n_areas),
    "Time steps" = as.character(x$n_times),
    "Obs. total" = as.character(nrow(x$rr))
  ))

  # -- fixed effects ---------------------------------------------------------
  cli::cli_rule(left = "Fixed Effects  (mean  [95% CrI]   mode)")
  fx     <- x$fixed
  n_show <- min(nrow(fx), as.integer(n_fixed))
  for (i in seq_len(n_show)) {
    term_str <- fx$term[i]
    mn_str   <- formatC(fx$mean[i],    digits = 4, format = "f")
    lo_str   <- formatC(fx$lower95[i], digits = 4, format = "f")
    hi_str   <- formatC(fx$upper95[i], digits = 4, format = "f")
    mo_str   <- formatC(fx$mode[i],    digits = 4, format = "f")
    cli::cli_text(
      "{.field {term_str}}: {mn_str}  [{lo_str}, {hi_str}]  mode={mo_str}"
    )
  }
  if (nrow(fx) > n_show) {
    cli::cli_text(
      "... {nrow(fx) - n_show} more fixed effect(s) not shown."
    )
  }

  # -- relative risks --------------------------------------------------------
  cli::cli_rule(left = "Relative Risk across space-time grid")
  if (all(is.na(x$rr$rr_mean))) {
    cli::cli_text("Not defined for this family (no log link).")
  } else {
    rr_rng <- formatC(range(x$rr$rr_mean, na.rm = TRUE), digits = 4, format = "f")
    dl <- c(
      "RR mean (all cells)" = formatC(mean(x$rr$rr_mean, na.rm = TRUE),
                                      digits = 4, format = "f"),
      "RR range"            = paste(rr_rng, collapse = " - "),
      formatC(mean(x$rr$p_exceed, na.rm = TRUE), digits = 4, format = "f")
    )
    names(dl)[3L] <- paste0("Mean P(RR > ", ms$exceedance_threshold %||% 1, ")")
    cli::cli_dl(dl)
  }

  cli::cli_rule()
  invisible(x)
}

#' Summary method for climasus_spacetime_bayes objects
#'
#' Alias for [print.climasus_spacetime_bayes()].
#'
#' @param object A `climasus_spacetime_bayes` object.
#' @param ... Additional arguments passed to [print.climasus_spacetime_bayes()].
#'
#' @return Invisibly returns `object`.
#'
#' @export
summary.climasus_spacetime_bayes <- function(object, ...) {
  print(object, ...)
  invisible(object)
}
