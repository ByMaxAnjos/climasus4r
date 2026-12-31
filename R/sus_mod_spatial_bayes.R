# =============================================================================
# sus_mod_spatial_bayes.R
# Bayesian CAR / BYM Disease Mapping with Climate Covariates (CARBayes / INLA)
#
# Theory:
#   Besag, J., York, J., & Mollie, A. (1991). Bayesian image restoration, with
#     two applications in spatial statistics. Annals of the Institute of
#     Statistical Mathematics, 43(1), 1-20. (BYM model)
#   Leroux, B. G., Lei, X., & Breslow, N. (2000). Estimation of disease rates
#     in small areas: a new mixed model for spatial dependence. In Statistical
#     Models in Epidemiology, the Environment, and Clinical Trials (pp. 179-191).
#   Lee, D. (2013). CARBayes: an R package for Bayesian spatial modelling with
#     conditional autoregressive priors. Journal of Statistical Software, 55(13).
#   Riebler, A., Sorbye, S. H., Simpson, D., & Rue, H. (2016). An intuitive
#     Bayesian spatial model for disease mapping that accounts for scaling.
#     Statistical Methods in Medical Research, 25(4), 1145-1165. (BYM2 model)
# Input : climasus_df (or data.frame) at aggregate stage, climasus_weights W
# Output: climasus_spatial_bayes (list) with fixed effects, random effects,
#         smoothed relative risks, DIC, fitted values
# =============================================================================

# -- NSE variable declarations -------------------------------------------------
utils::globalVariables(c(
  "code_muni", "term", "mean", "sd", "lower95", "upper95",
  "phi_mean", "phi_sd", "rr_mean", "rr_lower95", "rr_upper95"
))

# -- Local i18n ----------------------------------------------------------------
.bayes_msgs <- list(

  step_check_pkgs = list(
    pt = "Verificando pacotes necess\u00e1rios (CARBayes, spdep)...",
    en = "Checking required packages (CARBayes, spdep)...",
    es = "Verificando paquetes necesarios (CARBayes, spdep)..."
  ),

  step_check_pkgs_inla = list(
    pt = "Verificando pacotes necess\u00e1rios (INLA, spdep)...",
    en = "Checking required packages (INLA, spdep)...",
    es = "Verificando paquetes necesarios (INLA, spdep)..."
  ),

  step_validate = list(
    pt = "Validando entradas e ordenando dados por code_muni...",
    en = "Validating inputs and sorting data by code_muni...",
    es = "Validando entradas y ordenando datos por code_muni..."
  ),

  step_build_w = list(
    pt = "Construindo matriz de adjac\u00eancia W ({n} x {n})...",
    en = "Building adjacency matrix W ({n} x {n})...",
    es = "Construyendo matriz de adyacencia W ({n} x {n})..."
  ),

  warn_few_areas = list(
    pt = "[METODOLOGIA] Apenas {n_areas} \u00e1reas espaciais. Modelos de suaviza\u00e7\u00e3o espacial (CAR/BYM) tendem a ser inst\u00e1veis com poucas \u00e1reas (regra pr\u00e1tica comum: >=30); interprete com cautela.",
    en = "[METODOLOGIA] Only {n_areas} spatial areas. Spatial smoothing models (CAR/BYM) tend to be unstable with few areas (common rule of thumb: >=30); interpret with caution.",
    es = "[METODOLOGIA] Solo {n_areas} \u00e1reas espaciales. Los modelos de suavizado espacial (CAR/BYM) tienden a ser inestables con pocas \u00e1reas (regla pr\u00e1ctica com\u00fan: >=30); interprete con cautela."
  ),

  step_formula = list(
    pt = "Montando f\u00f3rmula: {fml}",
    en = "Building formula: {fml}",
    es = "Construyendo f\u00f3rmula: {fml}"
  ),

  step_mcmc = list(
    pt = "Executando MCMC {model_name} ({n_iter} itera\u00e7\u00f5es, burnin = {burnin}, thin = {thin})...",
    en = "Running MCMC {model_name} ({n_iter} iterations, burnin = {burnin}, thin = {thin})...",
    es = "Ejecutando MCMC {model_name} ({n_iter} iteraciones, burnin = {burnin}, thin = {thin})..."
  ),

  step_inla = list(
    pt = "Executando INLA com modelo BYM2...",
    en = "Running INLA with BYM2 model...",
    es = "Ejecutando INLA con modelo BYM2..."
  ),

  step_extract = list(
    pt = "Extraindo efeitos fixos, aleat\u00f3rios e riscos relativos...",
    en = "Extracting fixed effects, random effects, and relative risks...",
    es = "Extrayendo efectos fijos, aleatorios y riesgos relativos..."
  ),

  done = list(
    pt = "Conclu\u00eddo. DIC = {dic_val} | Amostras MCMC retidas = {n_eff} | Modelo = {model_name}",
    en = "Done. DIC = {dic_val} | Retained MCMC draws = {n_eff} | Model = {model_name}",
    es = "Listo. DIC = {dic_val} | Muestras MCMC retenidas = {n_eff} | Modelo = {model_name}"
  ),

  done_inla = list(
    pt = "Conclu\u00eddo. DIC = {dic_val} | \u00c1reas = {n_areas} | Modelo = bym2 (INLA)",
    en = "Done. DIC = {dic_val} | Areas = {n_areas} | Model = bym2 (INLA)",
    es = "Listo. DIC = {dic_val} | \u00c1reas = {n_areas} | Modelo = bym2 (INLA)"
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

  err_not_weights = list(
    pt = "{.arg W} deve ser um objeto {.cls climasus_weights} produzido por {.fn sus_mod_spatial_weights}.",
    en = "{.arg W} must be a {.cls climasus_weights} object from {.fn sus_mod_spatial_weights}.",
    es = "{.arg W} debe ser un objeto {.cls climasus_weights} de {.fn sus_mod_spatial_weights}."
  ),

  err_length_mismatch = list(
    pt = "N\u00famero de linhas em {.arg df} ({n_df}) difere do n\u00famero de regi\u00f5es em {.arg W} ({n_w}). Certifique-se de que {.arg df} e {.arg W} cobrem os mesmos munic\u00edpios.",
    en = "Number of rows in {.arg df} ({n_df}) differs from number of regions in {.arg W} ({n_w}). Ensure {.arg df} and {.arg W} cover the same municipalities.",
    es = "El n\u00famero de filas en {.arg df} ({n_df}) difiere del n\u00famero de regiones en {.arg W} ({n_w}). Aseg\u00farese de que {.arg df} y {.arg W} cubren los mismos municipios."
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

  err_inla_not_available = list(
    pt = "INLA n\u00e3o est\u00e1 instalado. Para usar o modelo BYM2, instale o INLA com:\n  install.packages('INLA', repos=c(getOption('repos'), INLA='https://inla.r-inla-download.org/R/stable'), dep=TRUE)",
    en = "INLA is not installed. To use the BYM2 model, install INLA with:\n  install.packages('INLA', repos=c(getOption('repos'), INLA='https://inla.r-inla-download.org/R/stable'), dep=TRUE)",
    es = "INLA no est\u00e1 instalado. Para usar el modelo BYM2, instale INLA con:\n  install.packages('INLA', repos=c(getOption('repos'), INLA='https://inla.r-inla-download.org/R/stable'), dep=TRUE)"
  ),

  err_inla_bym2_gaussian = list(
    pt = "O modelo BYM2 via INLA suporta apenas as fam\u00edlias {.val poisson} e {.val binomial}. Para {.val gaussian}, use {.val leroux} ou {.val independent}.",
    en = "BYM2 via INLA supports only {.val poisson} and {.val binomial} families. For {.val gaussian}, use {.val leroux} or {.val independent}.",
    es = "El modelo BYM2 v\u00eda INLA solo admite las familias {.val poisson} y {.val binomial}. Para {.val gaussian}, use {.val leroux} o {.val independent}."
  ),

  warn_na_outcome = list(
    pt = "{n_na} valor(es) NA em {.val {outcome}}. Essas \u00e1reas permanecem no grafo e recebem estimativa predita pelo modelo.",
    en = "{n_na} NA value(s) in {.val {outcome}}. Those areas stay in the graph and get a model-predicted estimate.",
    es = "{n_na} valor(es) NA en {.val {outcome}}. Esas \u00e1reas permanecen en el grafo y reciben una estimaci\u00f3n predicha por el modelo."
  ),

  err_bym_gaussian = list(
    pt = "O modelo {.val bym} n\u00e3o admite a fam\u00edlia {.val gaussian} (par\u00e2metros n\u00e3o identific\u00e1veis). Use {.val leroux} ou {.val independent}.",
    en = "Model {.val bym} does not support the {.val gaussian} family (unidentifiable parameters). Use {.val leroux} or {.val independent}.",
    es = "El modelo {.val bym} no admite la familia {.val gaussian} (par\u00e1metros no identificables). Use {.val leroux} o {.val independent}."
  ),

  err_binomial_counts = list(
    pt = "{.code family = \"binomial\"} aceita apenas desfecho 0/1: a fun\u00e7\u00e3o n\u00e3o recebe o n\u00famero de tentativas. Para contagens, use {.val poisson} com {.arg offset}.",
    en = "{.code family = \"binomial\"} only accepts a 0/1 outcome: the function has no argument for the number of trials. For counts use {.val poisson} with {.arg offset}.",
    es = "{.code family = \"binomial\"} solo acepta un resultado 0/1: la funci\u00f3n no recibe el n\u00famero de ensayos. Para conteos, use {.val poisson} con {.arg offset}."
  ),

  err_offset_family = list(
    pt = "{.arg offset} (casos esperados) s\u00f3 se aplica \u00e0 fam\u00edlia {.val poisson}, n\u00e3o a {.val {family}}.",
    en = "{.arg offset} (expected counts) only applies to the {.val poisson} family, not to {.val {family}}.",
    es = "{.arg offset} (casos esperados) solo se aplica a la familia {.val poisson}, no a {.val {family}}."
  ),

  err_offset_values = list(
    pt = "A coluna de offset {.val {offset}} deve ser num\u00e9rica, > 0 e sem NA ({n_bad} valor(es) inv\u00e1lido(s)).",
    en = "Offset column {.val {offset}} must be numeric, > 0 and without NA ({n_bad} invalid value(s)).",
    es = "La columna de offset {.val {offset}} debe ser num\u00e9rica, > 0 y sin NA ({n_bad} valor(es) inv\u00e1lido(s))."
  ),

  err_na_covariate = list(
    pt = "Covari\u00e1vel(is) com NA: {.val {cols}}. Impute ou remova antes do ajuste (o INLA trataria NA como zero, sem aviso).",
    en = "Covariate(s) with NA: {.val {cols}}. Impute or drop them before fitting (INLA would silently treat NA as zero).",
    es = "Covariable(s) con NA: {.val {cols}}. Impute o elimine antes del ajuste (INLA tratar\u00eda NA como cero, sin aviso)."
  ),

  err_islands = list(
    pt = "{n_isl} munic\u00edpio(s) sem vizinho em {.arg W} ({.val {ids}}). Os modelos {.val bym} e {.val leroux} exigem ao menos um vizinho por \u00e1rea; use {.val bym2} ou ligue as ilhas em {.arg W}.",
    en = "{n_isl} municipality(ies) without neighbours in {.arg W} ({.val {ids}}). Models {.val bym} and {.val leroux} need at least one neighbour per area; use {.val bym2} or connect the islands in {.arg W}.",
    es = "{n_isl} municipio(s) sin vecinos en {.arg W} ({.val {ids}}). Los modelos {.val bym} y {.val leroux} exigen al menos un vecino por \u00e1rea; use {.val bym2} o conecte las islas en {.arg W}."
  ),

  warn_no_offset = list(
    pt = "Sem {.arg offset}: $rr \u00e9 a contagem ajustada dividida pela m\u00e9dia entre munic\u00edpios, N\u00c3O um risco relativo (reflete o tamanho da popula\u00e7\u00e3o). Informe os casos esperados.",
    en = "No {.arg offset}: $rr is the fitted count divided by the mean across municipalities, NOT a relative risk (it reflects population size). Supply expected counts.",
    es = "Sin {.arg offset}: $rr es el conteo ajustado dividido por la media entre municipios, NO un riesgo relativo (refleja el tama\u00f1o de la poblaci\u00f3n). Informe los casos esperados."
  ),

  warn_rr_gaussian = list(
    pt = "Valores ajustados n\u00e3o positivos: a raz\u00e3o ajustado/m\u00e9dia n\u00e3o tem sentido e $rr fica NA. Use $fitted.",
    en = "Non-positive fitted values: the fitted/mean ratio is meaningless and $rr is set to NA. Use $fitted.",
    es = "Valores ajustados no positivos: la raz\u00f3n ajustado/media no tiene sentido y $rr queda NA. Use $fitted."
  ),

  warn_convergence = list(
    pt = "Converg\u00eancia do MCMC duvidosa em {.val {pars}} (n efetivo < 100 ou |z de Geweke| > 2.58). Aumente {.arg n_iter} e {.arg burnin}; veja $convergence.",
    en = "Doubtful MCMC convergence for {.val {pars}} (effective n < 100 or |Geweke z| > 2.58). Increase {.arg n_iter} and {.arg burnin}; see $convergence.",
    es = "Convergencia dudosa del MCMC en {.val {pars}} (n efectivo < 100 o |z de Geweke| > 2.58). Aumente {.arg n_iter} y {.arg burnin}; vea $convergence."
  )
)

# -- Internal message helper ---------------------------------------------------
#' @keywords internal
#' @noRd
.brl <- function(key, lang, ...) {
  entry <- .bayes_msgs[[key]]
  if (is.null(entry)) return(key)
  msg <- entry[[lang]] %||% entry[["pt"]]
  if (...length() > 0L) {
    vars <- list(...)
    for (nm in names(vars)) msg <- gsub(sprintf("\\{%s\\}", nm), as.character(vars[[nm]]), msg)
  }
  msg
}

# =============================================================================
# EXPORTED FUNCTION
# =============================================================================

#' Bayesian CAR / BYM Disease Mapping with Climate Covariates
#'
#' @description
#' Fits a Bayesian hierarchical spatial model for disease mapping using
#' Conditional Autoregressive (CAR) priors implemented in the **CARBayes**
#' package, or the reparameterised BYM2 model via **INLA**. Four model
#' specifications are available: the Besag-York-Mollie (BYM) model with
#' structured and unstructured random effects, the Leroux model with a mixing
#' parameter for spatial dependence, the independent random effects model
#' (all via CARBayes/MCMC), and the BYM2 model (via INLA with penalised
#' complexity priors). Climate and environmental covariates stored in a
#' `climasus_df` can be passed directly as fixed effects.
#'
#' @section Model specifications:
#'
#' Smoothed relative risks are computed as:
#'
#' \deqn{RR_i = \frac{\hat{Y}_i}{E_i}}
#'
#' where \eqn{\hat{Y}_i} are the posterior mean fitted counts and \eqn{E_i}
#' are the expected counts (offset on the original scale), with 95% credible
#' intervals from the posterior of \eqn{\hat{Y}_i} (MCMC samples for CARBayes,
#' marginal quantiles for INLA). This is the total smoothed risk: it includes
#' the intercept, the covariates and the random effects.
#'
#' **Without an offset** \eqn{E_i} is the mean of the fitted values over all
#' areas. For counts that is *not* a relative risk nor an SMR: it mostly maps
#' population size, and a warning says so.
#'
#' @section BYM2 model (INLA):
#'
#' The BYM2 model of Riebler et al. (2016) reparameterises the original
#' Besag-York-Mollie model into a single precision parameter \eqn{\tau} and
#' a mixing parameter \eqn{\phi \in [0,1]} that quantifies the proportion of
#' variance attributable to structured spatial variation. The latent field is:
#'
#' \deqn{u_i = \frac{1}{\sqrt{\tau}} \left(\sqrt{\phi} v_i^* + \sqrt{1-\phi} w_i\right)}
#'
#' where \eqn{v_i^*} is the scaled ICAR component (generalised variance 1) and
#' \eqn{w_i \sim N(0,1)}. Penalised complexity (PC) priors are placed on
#' \eqn{\phi} and \eqn{\tau}: nominally \eqn{P(\phi < 0.5) = 2/3} and
#' \eqn{P(1/\sqrt{\tau} > 1) = 0.01}. `$random` holds \eqn{u_i} (structured plus
#' unstructured); \eqn{\tau} and \eqn{\phi} are in `$hyper`.
#'
#' @section Prior specification (CARBayes models):
#'
#' `prior_tau2` specifies the shape and rate parameters of an
#' Inverse-Gamma prior for the variance component \eqn{\tau^2}:
#' \eqn{\tau^2 \sim \text{Inv-Gamma}(\text{shape}, \text{rate})}.
#' The default `c(1, 0.01)` is the CARBayes default. In the BYM model it applies
#' to the structured (ICAR) variance only; the unstructured variance
#' \eqn{\sigma^2} always uses \eqn{\text{Inv-Gamma}(1, 0.01)}. Fixed-effect
#' coefficients receive independent \eqn{N(0, 100000)} priors.
#'
#' @section Convergence (CARBayes models):
#'
#' A single chain is run. `$convergence` reports the effective sample size and
#' the Geweke z-score of every parameter, and a warning is issued when either
#' looks bad. `"bym"` mixes slowly, because its two spatial effects compete:
#' `"bym2"` (INLA) separates them and needs no iterations, and is the one to
#' prefer when INLA is installed.
#'
#' @param df A `data.frame` or `climasus_df` at the aggregate pipeline stage
#'   (see [sus_data_aggregate()]) with **exactly one row per municipality**
#'   (`nrow(df)` must equal `W$n_regions`, otherwise error; for panels use
#'   [sus_mod_spacetime_bayes()]). Must contain `code_muni` (IBGE code), the
#'   `outcome` column and all `covariates`/`offset` columns. Rows are
#'   matched to the regions of `W` by `code_muni` (6 or 7 digits), so row
#'   order is irrelevant. If `W` was built from polygons without `code_muni`,
#'   rows are sorted by `code_muni` and matched by position, with a warning.
#' @param outcome Character scalar. Name of the response column in `df`
#'   (e.g. `"deaths"`, `"hospitalizations"`). Areas with `NA` stay
#'   in the graph and get a model-predicted value, with a warning.
#' @param W A `climasus_weights` object from [sus_mod_spatial_weights()]
#'   with a `$W` dense matrix or a `$nb` neighbour list (a binary adjacency
#'   matrix is built from it). Errors otherwise. Areas without neighbours are
#'   only accepted by `"bym2"` and `"independent"`.
#' @param covariates Character vector of column names in `df` included as
#'   fixed effects, e.g. `c("temp_mean", "prec_total")`. `NULL` (default)
#'   fits an intercept-only model. Missing columns
#'   and `NA` values error.
#' @param offset Character scalar or `NULL`. Name of an **expected counts**
#'   column in `df` (natural scale, not logged; must be positive), entered as
#'   `log(offset)`. Poisson family only (error otherwise). Default `NULL`,
#'   in which case `$rr` is not a relative risk (see above).
#' @param family Character scalar. Response distribution: `"poisson"`
#'   (default), `"binomial"` (0/1 outcome only, as there is no argument for
#'   the number of trials), or `"gaussian"` (only with `model = "leroux"` or
#'   `"independent"`).
#' @param model Character scalar. Spatial model structure, one of:
#'   \itemize{
#'     \item `"bym"` (default) -- Besag-York-Mollie model via CARBayes/MCMC.
#'     \item `"leroux"` -- Leroux CAR model via CARBayes/MCMC.
#'     \item `"independent"` -- Independent (non-spatial) random effects via
#'       CARBayes/MCMC (the Leroux model with \eqn{\rho = 0}).
#'     \item `"bym2"` -- Reparameterised BYM2 model via INLA with penalised
#'       complexity priors. Requires the **INLA** package (not on CRAN; see
#'       \url{https://www.r-inla.org/download-install}).
#'   }
#' @param n_iter Positive integer scalar. Total MCMC iterations (including
#'   burn-in), e.g. `20000L`. Used only for CARBayes models (`"bym"`,
#'   `"leroux"`, `"independent"`); ignored for `model = "bym2"`. Default
#'   `100000L`, about half a minute with 400 municipalities.
#' @param burnin Positive integer. Number of initial MCMC iterations to
#'   discard as burn-in. Must be less than `n_iter`. Used only for CARBayes
#'   models. Default one fifth of `n_iter`. Ignored for `model = "bym2"`.
#' @param thin Positive integer. Thinning interval. Used only for CARBayes
#'   models. Default `n_iter / 1000` (800 draws are kept). Ignored for `model = "bym2"`.
#' @param prior_tau2 Numeric vector of length 2. Shape and rate parameters of
#'   the Inverse-Gamma prior for the variance of spatial random effects.
#'   Used only for CARBayes models. Default `c(1, 0.01)` (weakly informative).
#'   Ignored for `model = "bym2"` (which uses PC priors instead).
#' @param seed Integer scalar. Random seed passed to [base::set.seed()] for
#'   reproducible MCMC (CARBayes models); the session's random state is
#'   restored afterwards. INLA is deterministic, so it has no
#'   effect on `"bym2"`. Default `42L`.
#' @param lang Character scalar. Message language: `"pt"` (default), `"en"`,
#'   or `"es"`; anything else errors (`match.arg`).
#' @param verbose Logical scalar. Print progress messages via \pkg{cli}.
#'   Default `TRUE`.
#'
#' @return A named list of class `c("climasus_spatial_bayes", "list")` with
#'   slots `$fixed` (posterior fixed effects, intercept included), `$random`
#'   (total random effect per municipality: structured plus unstructured),
#'   `$hyper` (posterior of the variance and dependence parameters), `$rr` (posterior relative risk with 95%
#'   credible intervals), `$fitted` (posterior mean fitted values), all
#'   area-level slots being sorted by `code_muni`, `$dic`
#'   (Deviance Information Criterion; for BYM2 a named numeric with both DIC
#'   and WAIC), `$model`, `$family`, `$n_iter_effective` (number of MCMC draws
#'   kept after burn-in and thinning; **not** the effective sample size),
#'   `$convergence` (`data.frame` with `term`, `n_effective`, `geweke_z`;
#'   `NULL` for BYM2), and `$call`.
#'
#' @references
#' Besag, J., York, J., & Mollie, A. (1991). Bayesian image restoration, with
#' two applications in spatial statistics. \emph{Annals of the Institute of
#' Statistical Mathematics}, 43(1), 1-20.
#'
#' Leroux, B. G., Lei, X., & Breslow, N. (2000). Estimation of disease rates
#' in small areas: a new mixed model for spatial dependence. In
#' \emph{Statistical Models in Epidemiology, the Environment, and Clinical
#' Trials} (pp. 179-191). Springer.
#'
#' Lee, D. (2013). CARBayes: an R package for Bayesian spatial modelling with
#' conditional autoregressive priors. \emph{Journal of Statistical Software},
#' 55(13), 1-24.
#'
#' Riebler, A., Sorbye, S. H., Simpson, D., & Rue, H. (2016). An intuitive
#' Bayesian spatial model for disease mapping that accounts for scaling.
#' \emph{Statistical Methods in Medical Research}, 25(4), 1145-1165.
#'
#' Rue, H., Martino, S., & Chopin, N. (2009). Approximate Bayesian inference
#' for latent Gaussian models by using integrated nested Laplace approximations.
#' \emph{Journal of the Royal Statistical Society: Series B}, 71(2), 319-392.
#'
#' @seealso
#' [sus_mod_spatial_weights()] to build the required adjacency object,
#' [sus_mod_spatial_moran()] for exploratory spatial autocorrelation,
#' [sus_mod_spatial_scan()] for cluster detection.
#'
#' @examples
#' \dontrun{
#' library(climasus4r)
#' library(geobr)
#'
#' # Build spatial weights for Nordeste
#' shp <- geobr::read_municipality(code_muni = "all", year = 2022)
#' shp_ne <- shp[shp$abbrev_state %in% c("CE", "RN", "PB", "PE"), ]
#' W <- sus_mod_spatial_weights(shp_ne, return_matrix = TRUE)
#'
#' # Prepare aggregated health-climate data (must have code_muni)
#' # agg <- sus_data_aggregate(cleaned_df) |> sus_climate_aggregate()
#'
#' # BYM Poisson model with temperature as covariate (CARBayes/MCMC)
#' result_bym <- sus_mod_spatial_bayes(
#'   df         = agg,
#'   outcome    = "deaths",
#'   W          = W,
#'   covariates = c("temp_mean", "prec_total"),
#'   offset     = "expected_deaths",
#'   family     = "poisson",
#'   model      = "bym",
#'   seed       = 42,
#'   lang       = "pt"
#' )
#' print(result_bym)
#'
#' # BYM2 Poisson model with PC priors (INLA) - requires INLA package
#' result_bym2 <- sus_mod_spatial_bayes(
#'   df         = agg,
#'   outcome    = "deaths",
#'   W          = W,
#'   covariates = c("temp_mean", "prec_total"),
#'   offset     = "expected_deaths",
#'   family     = "poisson",
#'   model      = "bym2",
#'   seed       = 42,
#'   lang       = "pt"
#' )
#' print(result_bym2)
#' result_bym2$rr
#' result_bym2$fixed
#' }
#'
#' @export
sus_mod_spatial_bayes <- function(
    df,
    outcome,
    W,
    covariates  = NULL,
    offset      = NULL,
    family      = c("poisson", "binomial", "gaussian"),
    model       = c("bym", "leroux", "independent", "bym2"),
    n_iter      = 100000L,
    burnin      = n_iter %/% 5L,
    thin        = max(1L, n_iter %/% 1000L),
    prior_tau2  = c(1, 0.01),
    seed        = 42L,
    lang        = "pt",
    verbose     = TRUE
) {
  .call <- match.call()
  family <- match.arg(family)
  model  <- match.arg(model)
  lang   <- match.arg(lang, c("pt", "en", "es"))

  # \u2500\u2500 0. dependency check \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  if (model == "bym2") {
    if (verbose) cli::cli_progress_step(.brl("step_check_pkgs_inla", lang))
    if (!requireNamespace("INLA", quietly = TRUE)) {
      cli::cli_abort(.brl("err_inla_not_available", lang))
    }
    rlang::check_installed(
      "spdep",
      reason = "to build adjacency matrix from neighbour list"
    )
  } else {
    if (verbose) cli::cli_progress_step(.brl("step_check_pkgs", lang))
    rlang::check_installed(
      "CARBayes",
      reason = "for Bayesian spatial CAR/BYM models"
    )
    rlang::check_installed(
      "spdep",
      reason = "to build adjacency matrix from neighbour list"
    )
  }

  # \u2500\u2500 1. validate inputs \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  if (verbose) cli::cli_progress_step(.brl("step_validate", lang))

  if (!("code_muni" %in% names(df))) {
    cli::cli_abort(.brl("err_no_muni", lang))
  }

  avail <- paste(names(df), collapse = ", ")
  if (!(outcome %in% names(df))) {
    cli::cli_abort(.brl("err_no_outcome", lang, outcome = outcome, avail = avail))
  }

  if (!inherits(W, "climasus_weights")) {
    cli::cli_abort(.brl("err_not_weights", lang))
  }

  if (!is.null(covariates)) {
    missing_cov <- setdiff(covariates, names(df))
    if (length(missing_cov) > 0L) {
      cli::cli_abort(
        .brl("err_bad_covariate", lang, missing = paste(missing_cov, collapse = ", "))
      )
    }
  }

  if (!is.null(offset) && !(offset %in% names(df))) {
    cli::cli_abort(.brl("err_bad_offset", lang, offset = offset))
  }

  # BYM2 does not support gaussian family
  if (model == "bym2" && family == "gaussian") {
    cli::cli_abort(.brl("err_inla_bym2_gaussian", lang))
  }
  if (model == "bym" && family == "gaussian") {
    cli::cli_abort(.brl("err_bym_gaussian", lang))
  }
  if (family == "binomial" && !all(df[[outcome]] %in% c(0, 1, NA))) {
    cli::cli_abort(.brl("err_binomial_counts", lang))
  }

  if (!is.null(offset)) {
    if (family != "poisson") {
      cli::cli_abort(.brl("err_offset_family", lang, family = family))
    }
    off <- df[[offset]]
    bad <- if (is.numeric(off)) !is.finite(off) | off <= 0 else rep(TRUE, length(off))
    if (any(bad)) {
      cli::cli_abort(.brl("err_offset_values", lang, offset = offset, n_bad = sum(bad)))
    }
  } else if (family == "poisson") {
    cli::cli_alert_warning(.brl("warn_no_offset", lang))
  }

  na_cov <- covariates[vapply(covariates, function(v) anyNA(df[[v]]), logical(1L))]
  if (length(na_cov) > 0L) {
    cli::cli_abort(.brl("err_na_covariate", lang, cols = paste(na_cov, collapse = ", ")))
  }

  # \u2500\u2500 2. align rows with the regions of W \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  df_sorted <- df[order(df[["code_muni"]]), , drop = FALSE]

  n_df <- nrow(df_sorted)
  n_w  <- W$n_regions

  if (n_df != n_w) {
    cli::cli_abort(.brl("err_length_mismatch", lang, n_df = n_df, n_w = n_w))
  }
  df_sorted <- df_sorted[
    .align_to_weights(df_sorted[["code_muni"]], W, lang), , drop = FALSE
  ]
  if (n_df < 30L) {
    cli::cli_alert_warning(.brl("warn_few_areas", lang, n_areas = n_df))
  }

  # NA check on outcome
  n_na <- sum(is.na(df_sorted[[outcome]]))
  if (n_na > 0L) {
    # Dropping them would leave W with more areas than the data; both engines
    # handle NA responses by predicting them
    cli::cli_alert_warning(
      .brl("warn_na_outcome", lang, n_na = n_na, outcome = outcome)
    )
  }

  # \u2500\u2500 3. build adjacency matrix W_mat \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  if (verbose) {
    cli::cli_progress_step(.brl("step_build_w", lang, n = n_df))
  }

  if (!is.null(W$W)) {
    W_mat <- W$W
  } else {
    W_mat <- spdep::nb2mat(W$nb, style = "B", zero.policy = TRUE)
  }
  # Ensure binary adjacency (0/1 integers) as required by CARBayes
  W_mat <- (W_mat != 0) * 1L
  storage.mode(W_mat) <- "numeric"

  islands <- rowSums(W_mat) == 0
  if (any(islands) && model %in% c("bym", "leroux")) {
    cli::cli_abort(.brl(
      "err_islands", lang, n_isl = sum(islands),
      ids = paste(utils::head(df_sorted[["code_muni"]][islands], 5L), collapse = ", ")
    ))
  }

  # \u2500\u2500 4. dispatch to model-specific fitting \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  if (model == "bym2") {
    result <- .fit_bym2_inla(
      df_sorted  = df_sorted,
      outcome    = outcome,
      W_mat      = W_mat,
      covariates = covariates,
      offset     = offset,
      family     = family,
      lang       = lang,
      verbose    = verbose,
      .call      = .call
    )
    return(.sort_areas(result))
  }

  # \u2500\u2500 4b. CARBayes path (bym / leroux / independent) \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500

  # build formula
  rhs <- if (!is.null(covariates) && length(covariates) > 0L) {
    paste(covariates, collapse = " + ")
  } else {
    "1"
  }

  fml_str <- paste0(outcome, " ~ ", rhs)

  if (!is.null(offset)) {
    fml_str <- paste0(fml_str, " + offset(log(", offset, "))")
  }

  fml <- stats::as.formula(fml_str, env = parent.frame())

  if (verbose) {
    cli::cli_progress_step(.brl("step_formula", lang, fml = fml_str))
  }

  model_name <- switch(model,
    bym         = "S.CARbym",
    leroux      = "S.CARleroux",
    independent = "S.CARleroux (rho = 0)"
  )

  if (verbose) {
    cli::cli_progress_step(
      .brl("step_mcmc", lang,
           model_name = model_name,
           n_iter     = n_iter,
           burnin     = burnin,
           thin       = thin)
    )
  }

  # Put the session RNG back on exit: otherwise every simulation or bootstrap
  # that calls this function in a loop would redraw the same numbers
  if (exists(".Random.seed", envir = globalenv(), inherits = FALSE)) {
    old_seed <- get(".Random.seed", envir = globalenv())
    on.exit(assign(".Random.seed", old_seed, envir = globalenv()), add = TRUE)
  }
  set.seed(seed)

  trials <- if (family == "binomial") rep(1L, n_df) else NULL

  fit <- switch(model,
    bym = CARBayes::S.CARbym(
      formula    = fml,
      data       = as.data.frame(df_sorted),
      family     = family,
      trials     = trials,
      W          = W_mat,
      burnin     = as.integer(burnin),
      n.sample   = as.integer(n_iter),
      thin       = as.integer(thin),
      prior.tau2 = prior_tau2,
      verbose    = FALSE
    ),
    leroux = CARBayes::S.CARleroux(
      formula    = fml,
      data       = as.data.frame(df_sorted),
      family     = family,
      trials     = trials,
      W          = W_mat,
      burnin     = as.integer(burnin),
      n.sample   = as.integer(n_iter),
      thin       = as.integer(thin),
      prior.tau2 = prior_tau2,
      verbose    = FALSE
    ),
    # rho = 0 makes the Leroux prior iid N(0, tau2). W then has no influence,
    # but CARBayes still rejects islands: pass a chain graph instead.
    independent = CARBayes::S.CARleroux(
      formula    = fml,
      data       = as.data.frame(df_sorted),
      family     = family,
      trials     = trials,
      W          = (abs(outer(seq_len(n_df), seq_len(n_df), "-")) == 1L) * 1,
      rho        = 0,
      burnin     = as.integer(burnin),
      n.sample   = as.integer(n_iter),
      thin       = as.integer(thin),
      prior.tau2 = prior_tau2,
      verbose    = FALSE
    )
  )

  # \u2500\u2500 5. extract results (CARBayes) \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  if (verbose) cli::cli_progress_step(.brl("step_extract", lang))

  # -- 5a. Fixed effects from fit$summary.results ------------------------------
  sum_res <- fit$summary.results

  # Rows are the regression coefficients, in design-matrix order, followed by
  # the variance / dependence parameters
  beta_samples <- as.matrix(fit$samples$beta)
  is_beta      <- seq_len(nrow(sum_res)) <= ncol(beta_samples)

  tidy_rows <- function(rows, sds) data.frame(
    term    = rownames(sum_res)[rows],
    mean    = as.numeric(sum_res[rows, "Mean"]),
    sd      = as.numeric(sds),
    lower95 = as.numeric(sum_res[rows, "2.5%"]),
    upper95 = as.numeric(sum_res[rows, "97.5%"]),
    stringsAsFactors = FALSE,
    row.names = NULL
  )
  fixed_df <- tidy_rows(is_beta, apply(beta_samples, 2L, stats::sd))
  hyper_nm <- rownames(sum_res)[!is_beta]
  hyper_df <- tidy_rows(!is_beta, vapply(hyper_nm, function(p) {
    v <- fit$samples[[p]]
    if (is.null(v)) NA_real_ else stats::sd(v)
  }, numeric(1L)))

  conv_df <- data.frame(
    term        = rownames(sum_res),
    n_effective = as.numeric(sum_res[, "n.effective"]),
    geweke_z    = as.numeric(sum_res[, "Geweke.diag"]),
    stringsAsFactors = FALSE
  )
  bad_conv <- which(conv_df$n_effective < 100 | abs(conv_df$geweke_z) > 2.58)
  if (length(bad_conv) > 0L) {
    cli::cli_alert_warning(
      .brl("warn_convergence", lang, pars = paste(conv_df$term[bad_conv], collapse = ", "))
    )
  }

  # -- 5b. Random effects (psi/phi/theta samples depending on model) -----------
  re_slot <- switch(model, bym = "psi", leroux = "phi", independent = "phi")
  phi_samples <- fit$samples[[re_slot]]  # matrix: n_eff x n_areas

  n_iter_effective <- nrow(phi_samples)

  phi_mean_vec <- colMeans(phi_samples)
  phi_sd_vec   <- apply(phi_samples, 2L, stats::sd)

  random_df <- data.frame(
    code_muni = df_sorted[["code_muni"]],
    phi_mean  = phi_mean_vec,
    phi_sd    = phi_sd_vec,
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  # -- 5c. Fitted values (posterior mean, response scale) ----------------------
  fitted_vals <- fit$fitted.values

  # -- 5d. Relative risks ------------------------------------------------------
  if (!is.null(offset)) {
    expected_vec <- as.numeric(df_sorted[[offset]])
  } else {
    mean_fitted  <- mean(fitted_vals, na.rm = TRUE)
    expected_vec <- rep(mean_fitted, length(fitted_vals))
  }

  fitted_samples <- fit$samples$fitted  # matrix n_eff x n

  rr_samples <- sweep(fitted_samples, 2L, expected_vec, FUN = "/")

  rr_mean_vec  <- colMeans(rr_samples)
  rr_lower_vec <- apply(rr_samples, 2L, stats::quantile, probs = 0.025)
  rr_upper_vec <- apply(rr_samples, 2L, stats::quantile, probs = 0.975)

  if (family == "gaussian" && any(fitted_vals <= 0)) {
    cli::cli_alert_warning(.brl("warn_rr_gaussian", lang))
    rr_mean_vec <- rr_lower_vec <- rr_upper_vec <- rep(NA_real_, n_df)
  }

  rr_df <- data.frame(
    code_muni  = df_sorted[["code_muni"]],
    rr_mean    = rr_mean_vec,
    rr_lower95 = rr_lower_vec,
    rr_upper95 = rr_upper_vec,
    stringsAsFactors = FALSE,
    row.names  = NULL
  )

  # -- 5e. DIC -----------------------------------------------------------------
  dic_val <- tryCatch(
    fit$modelfit["DIC"],
    error = function(e) NA_real_
  )

  # \u2500\u2500 6. done message \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  if (verbose) {
    dic_str <- if (!is.na(dic_val)) formatC(dic_val, digits = 2, format = "f") else "NA"
    cli::cli_alert_success(
      .brl("done", lang,
           dic_val    = dic_str,
           n_eff      = n_iter_effective,
           model_name = model_name)
    )
  }

  # \u2500\u2500 7. assemble output \u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500\u2500
  .sort_areas(structure(
    list(
      fixed            = fixed_df,
      random           = random_df,
      hyper            = hyper_df,
      rr               = rr_df,
      fitted           = fitted_vals,
      dic              = dic_val,
      model            = model,
      family           = family,
      n_iter_effective = n_iter_effective,
      convergence      = conv_df,
      call             = .call
    ),
    class = c("climasus_spatial_bayes", "list")
  ))
}

# The fit runs in the region order of W; the output is sorted by code_muni
#' @keywords internal
#' @noRd
.sort_areas <- function(res) {
  o <- order(res$rr$code_muni)
  for (slot in c("random", "rr")) {
    res[[slot]] <- res[[slot]][o, , drop = FALSE]
    rownames(res[[slot]]) <- NULL
  }
  res$fitted <- as.numeric(res$fitted)[o]
  res
}

# =============================================================================
# INTERNAL: BYM2 via INLA
# =============================================================================

#' Fit BYM2 spatial model via INLA
#'
#' @keywords internal
#' @noRd
.fit_bym2_inla <- function(
    df_sorted,
    outcome,
    W_mat,
    covariates,
    offset,
    family,
    lang,
    verbose,
    .call
) {
  # area index (1-based integer) required by INLA f() term
  df_sorted[["area_idx"]] <- seq_len(nrow(df_sorted))
  n_areas <- nrow(df_sorted)

  # -- build formula -----------------------------------------------------------
  cov_part <- if (!is.null(covariates) && length(covariates) > 0L) {
    paste("+", paste(covariates, collapse = " + "))
  } else {
    ""
  }

  fml_str <- paste0(
    outcome, " ~ 1", cov_part,
    " + f(area_idx, model='bym2', graph=W_mat,",
    " hyper=list(",
    "phi=list(prior='pc', param=c(0.5, 2/3)),",
    "prec=list(prior='pc.prec', param=c(1, 0.01))))"
  )

  fml <- stats::as.formula(fml_str, env = environment())

  if (verbose) {
    cli::cli_progress_step(.brl("step_formula", lang, fml = fml_str))
    cli::cli_progress_step(.brl("step_inla", lang))
  }

  # -- INLA family mapping -----------------------------------------------------
  inla_family <- switch(family,
    poisson  = "poisson",
    binomial = "binomial"
  )

  # -- offset handling ---------------------------------------------------------
  inla_offset <- if (!is.null(offset)) {
    log(as.numeric(df_sorted[[offset]]))
  } else {
    NULL
  }

  # -- run INLA ----------------------------------------------------------------
  inla_control_compute <- list(
    dic    = TRUE,
    waic   = TRUE,
    config = TRUE,
    return.marginals.predictor = TRUE
  )

  fit <- INLA::inla(
    formula         = fml,
    family          = inla_family,
    data            = as.data.frame(df_sorted),
    offset          = inla_offset,
    control.compute = inla_control_compute,
    control.predictor = list(compute = TRUE, link = 1),
    verbose         = FALSE
  )

  # -- extract results ---------------------------------------------------------
  if (verbose) cli::cli_progress_step(.brl("step_extract", lang))

  # fixed effects
  fe <- fit$summary.fixed
  fixed_df <- data.frame(
    term    = rownames(fe),
    mean    = as.numeric(fe[, "mean"]),
    sd      = as.numeric(fe[, "sd"]),
    lower95 = as.numeric(fe[, "0.025quant"]),
    upper95 = as.numeric(fe[, "0.975quant"]),
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  # random / spatial effects (BYM2 latent field)
  # fit$summary.random$area_idx has 2*n rows: the first n are the total effect
  # (structured + unstructured), the last n the scaled structured part alone.
  # Return the total, as $random does for the CARBayes models.
  re_all  <- fit$summary.random$area_idx
  re_spat <- re_all[seq_len(n_areas), , drop = FALSE]

  hp <- fit$summary.hyperpar
  hyper_df <- data.frame(
    term    = sub(" for area_idx$", "", rownames(hp)),
    mean    = as.numeric(hp[, "mean"]),
    sd      = as.numeric(hp[, "sd"]),
    lower95 = as.numeric(hp[, "0.025quant"]),
    upper95 = as.numeric(hp[, "0.975quant"]),
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  random_df <- data.frame(
    code_muni = df_sorted[["code_muni"]],
    phi_mean  = as.numeric(re_spat[, "mean"]),
    phi_sd    = as.numeric(re_spat[, "sd"]),
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  # fitted values (posterior mean on response scale)
  fitted_vals <- as.numeric(fit$summary.fitted.values[, "mean"])

  # relative risks
  if (!is.null(offset)) {
    expected_vec <- as.numeric(df_sorted[[offset]])
  } else {
    mean_fitted  <- mean(fitted_vals, na.rm = TRUE)
    expected_vec <- rep(mean_fitted, length(fitted_vals))
  }

  rr_mean_vec  <- fitted_vals / expected_vec
  rr_lower_vec <- as.numeric(fit$summary.fitted.values[, "0.025quant"]) / expected_vec
  rr_upper_vec <- as.numeric(fit$summary.fitted.values[, "0.975quant"]) / expected_vec

  rr_df <- data.frame(
    code_muni  = df_sorted[["code_muni"]],
    rr_mean    = rr_mean_vec,
    rr_lower95 = rr_lower_vec,
    rr_upper95 = rr_upper_vec,
    stringsAsFactors = FALSE,
    row.names  = NULL
  )

  # DIC + WAIC
  dic_val <- tryCatch(
    c(DIC = fit$dic$dic, WAIC = fit$waic$waic),
    error = function(e) c(DIC = NA_real_, WAIC = NA_real_)
  )

  # effective iterations: INLA does not use MCMC -- report as NA
  n_iter_effective <- NA_integer_

  # done message
  if (verbose) {
    dic_str <- if (!is.na(dic_val["DIC"])) {
      formatC(dic_val["DIC"], digits = 2, format = "f")
    } else {
      "NA"
    }
    cli::cli_alert_success(
      .brl("done_inla", lang, dic_val = dic_str, n_areas = n_areas)
    )
  }

  structure(
    list(
      fixed            = fixed_df,
      random           = random_df,
      hyper            = hyper_df,
      rr               = rr_df,
      fitted           = fitted_vals,
      dic              = dic_val,
      model            = "bym2",
      family           = family,
      n_iter_effective = n_iter_effective,
      convergence      = NULL,
      call             = .call
    ),
    class = c("climasus_spatial_bayes", "list")
  )
}

# =============================================================================
# S3 METHODS
# =============================================================================

#' Print method for climasus_spatial_bayes objects
#'
#' Displays a formatted summary of the Bayesian spatial model fit, including
#' DIC, number of retained MCMC draws (or NA for INLA-based models), model
#' specification, and the top fixed effects with posterior means and 95%
#' credible intervals.
#'
#' @param x A `climasus_spatial_bayes` object from [sus_mod_spatial_bayes()].
#' @param n_fixed Integer. Maximum number of fixed-effect rows to display.
#'   Default `10L`.
#' @param ... Additional arguments (ignored).
#'
#' @return Invisibly returns `x`.
#'
#' @export
print.climasus_spatial_bayes <- function(x, n_fixed = 10L, ...) {
  cli::cli_h1(
    "climasus4r -- Bayesian Spatial Model ({.cls climasus_spatial_bayes})"
  )

  # DIC display: scalar for CARBayes, named numeric for INLA BYM2
  dic_display <- if (length(x$dic) > 1L) {
    dic_val <- x$dic["DIC"]
    waic_val <- x$dic["WAIC"]
    dic_str  <- if (!is.na(dic_val))  formatC(dic_val,  digits = 2, format = "f") else "NA"
    waic_str <- if (!is.na(waic_val)) formatC(waic_val, digits = 2, format = "f") else "NA"
    paste0(dic_str, " (WAIC: ", waic_str, ")")
  } else {
    if (!is.na(x$dic)) formatC(unname(x$dic), digits = 2, format = "f") else "NA"
  }

  n_eff_display <- if (is.na(x$n_iter_effective)) {
    "N/A (INLA)"
  } else {
    as.character(x$n_iter_effective)
  }

  cli::cli_dl(c(
    "Model"                = x$model,
    "Family"               = x$family,
    "DIC"                  = dic_display,
    "Retained MCMC draws"  = n_eff_display,
    "Areas"                = as.character(nrow(x$rr))
  ))

  cli::cli_rule(left = "Fixed Effects (posterior mean [95% CrI])")

  fx <- x$fixed
  n_show <- min(nrow(fx), as.integer(n_fixed))
  for (i in seq_len(n_show)) {
    term_str  <- fx$term[i]
    mean_str  <- formatC(fx$mean[i],    digits = 4, format = "f")
    lo_str    <- formatC(fx$lower95[i], digits = 4, format = "f")
    hi_str    <- formatC(fx$upper95[i], digits = 4, format = "f")
    cli::cli_text(
      "{.field {term_str}}: {mean_str}  [{lo_str}, {hi_str}]"
    )
  }
  if (nrow(fx) > n_show) {
    cli::cli_text(
      "... {nrow(fx) - n_show} more fixed effect(s) not shown."
    )
  }

  if (all(is.na(x$rr$rr_mean))) {
    cli::cli_rule()
    return(invisible(x))
  }

  cli::cli_rule(left = "Relative Risk (posterior mean across areas)")
  rr_mean_overall <- mean(x$rr$rr_mean, na.rm = TRUE)
  rr_min          <- min(x$rr$rr_mean,  na.rm = TRUE)
  rr_max          <- max(x$rr$rr_mean,  na.rm = TRUE)

  cli::cli_dl(c(
    "RR mean (all areas)"  = formatC(rr_mean_overall, digits = 4, format = "f"),
    "RR range"             = paste0(
      formatC(rr_min, digits = 4, format = "f"),
      " - ",
      formatC(rr_max, digits = 4, format = "f")
    )
  ))

  cli::cli_rule()
  invisible(x)
}

#' Summary method for climasus_spatial_bayes objects
#'
#' Alias for [print.climasus_spatial_bayes()].
#'
#' @param object A `climasus_spatial_bayes` object.
#' @param ... Additional arguments passed to [print.climasus_spatial_bayes()].
#'
#' @return Invisibly returns `object`.
#'
#' @export
summary.climasus_spatial_bayes <- function(object, ...) {
  print(object, ...)
  invisible(object)
}
