# =============================================================================
# sus_mod_spacetime_predict.R
# Approximate Space-Time Predictions from a Fitted climasus_spacetime_bayes
#
# Theory:
#   Rue, H., Martino, S., & Chopin, N. (2009). Approximate Bayesian inference
#     for latent Gaussian models by using integrated nested Laplace
#     approximations. Journal of the Royal Statistical Society: Series B,
#     71(2), 319-392. (INLA)
#   Blangiardo, M., & Cameletti, M. (2015). Spatial and Spatio-temporal
#     Bayesian Models with R-INLA. Wiley.
#   Held, L., Schr\u00f6dle, B., & Rue, H. (2010). Posterior and cross-validatory predictive
#     checks: a comparison of MCMC and INLA. In Statistical Modelling and
#     Regression Structures (pp. 91-110). Physica-Verlag.
#
# Input : climasus_spacetime_bayes object from sus_mod_spacetime_bayes()
# Output: climasus_spacetime_pred (list) with predictions, CIs, metadata
#
# Note  : This implements an APPROXIMATE linear-predictor approach.
#         For exact Bayesian posterior predictive distributions, re-run
#         sus_mod_spacetime_bayes() with the full dataset including future
#         periods (the recommended workflow for production surveillance).
# =============================================================================

# -- NSE variable declarations -------------------------------------------------
utils::globalVariables(c(
  "code_muni", "time_idx", "pred_mean", "pred_lower95", "pred_upper95",
  "eta_mean", "eta_var", "covariate", "beta_mean", "beta_sd"
))

# -- Local i18n ----------------------------------------------------------------
.pred_msgs <- list(

  step_validate = list(
    pt = "Validando objeto {.cls climasus_spacetime_bayes} e par\u00e2metros...",
    en = "Validating {.cls climasus_spacetime_bayes} object and parameters...",
    es = "Validando objeto {.cls climasus_spacetime_bayes} y par\u00e1metros..."
  ),

  step_extract = list(
    pt = "Extraindo efeitos fixos e aleat\u00f3rios do modelo ajustado...",
    en = "Extracting fixed and random effects from the fitted model...",
    es = "Extrayendo efectos fijos y aleatorios del modelo ajustado..."
  ),

  step_newdata = list(
    pt = "Preparando {n} linhas de dados para predi\u00e7\u00e3o...",
    en = "Preparing {n} rows of new data for prediction...",
    es = "Preparando {n} filas de datos nuevos para predicci\u00f3n..."
  ),

  step_horizon = list(
    pt = "Extrapolando {horizon} per\u00edodo(s) \u00e0 frente via {model}...",
    en = "Extrapolating {horizon} period(s) forward via {model}...",
    es = "Extrapolando {horizon} per\u00edodo(s) hacia adelante v\u00eda {model}..."
  ),

  step_lp = list(
    pt = "Calculando preditor linear (X_new \u00d7 \u03b2 + RE espacial + RE temporal)...",
    en = "Computing linear predictor (X_new x beta + spatial RE + temporal RE)...",
    es = "Calculando predictor lineal (X_new x \u03b2 + RE espacial + RE temporal)..."
  ),

  step_ci = list(
    pt = "Construindo intervalos de credibilidade de 95%...",
    en = "Building 95% credibility intervals...",
    es = "Construyendo intervalos de credibilidad al 95%..."
  ),

  done = list(
    pt = "Predi\u00e7\u00e3o conclu\u00edda. {n_pred} observa\u00e7\u00f5es previstas | horizon = {horizon}",
    en = "Prediction complete. {n_pred} observations predicted | horizon = {horizon}",
    es = "Predicci\u00f3n finalizada. {n_pred} observaciones predichas | horizon = {horizon}"
  ),

  warn_new_muni = list(
    pt = "{n_new} munic\u00edpio(s) em {.arg newdata} n\u00e3o encontrado(s) no modelo: predi\u00e7\u00e3o NA para {munis}.",
    en = "{n_new} municipality(ies) in {.arg newdata} not found in fitted model: prediction set to NA for {munis}.",
    es = "{n_new} municipio(s) en {.arg newdata} no encontrado(s) en el modelo: predicci\u00f3n NA para {munis}."
  ),

  warn_covariate_override = list(
    pt = "Sobrescrevendo covari\u00e1vel {.val {cov}} com valor de {.arg covariates_new}.",
    en = "Overriding covariate {.val {cov}} with value from {.arg covariates_new}.",
    es = "Sobreescribiendo covariable {.val {cov}} con valor de {.arg covariates_new}."
  ),

  warn_horizon_only = list(
    pt = "{.arg newdata} \u00e9 NULL. Extrapolando {horizon} per\u00edodo(s) ap\u00f3s o \u00faltimo \u00edndice de tempo observado ({last_t}).",
    en = "{.arg newdata} is NULL. Extrapolating {horizon} period(s) after the last observed time index ({last_t}).",
    es = "{.arg newdata} es NULL. Extrapolando {horizon} per\u00edodo(s) tras el \u00faltimo \u00edndice de tiempo observado ({last_t})."
  ),

  warn_approx = list(
    pt = "AVISO: preditor linear aproximado. Para predi\u00e7\u00f5es Bayesianas completas, reajuste {.fn sus_mod_spacetime_bayes} com os dados completos.",
    en = "NOTE: approximate linear predictor used. For full Bayesian predictions, refit {.fn sus_mod_spacetime_bayes} with the complete dataset.",
    es = "NOTA: predictor lineal aproximado. Para predicciones bayesianas completas, reajuste {.fn sus_mod_spacetime_bayes} con los datos completos."
  ),

  err_not_spacetime = list(
    pt = "{.arg fit} deve ser um objeto {.cls climasus_spacetime_bayes} produzido por {.fn sus_mod_spacetime_bayes}.",
    en = "{.arg fit} must be a {.cls climasus_spacetime_bayes} object from {.fn sus_mod_spacetime_bayes}.",
    es = "{.arg fit} debe ser un objeto {.cls climasus_spacetime_bayes} de {.fn sus_mod_spacetime_bayes}."
  ),

  err_no_fixed = list(
    pt = "O objeto {.cls climasus_spacetime_bayes} n\u00e3o cont\u00e9m {.field $fixed}. O modelo foi ajustado corretamente?",
    en = "The {.cls climasus_spacetime_bayes} object has no {.field $fixed} slot. Was the model fitted correctly?",
    es = "El objeto {.cls climasus_spacetime_bayes} no contiene {.field $fixed}. \u00bfEl modelo fue ajustado correctamente?"
  ),

  err_horizon_newdata = list(
    pt = "{.arg horizon} deve ser 0 quando {.arg newdata} \u00e9 fornecido. Defina {.code horizon = 0L} ou omita {.arg newdata}.",
    en = "{.arg horizon} must be 0 when {.arg newdata} is supplied. Set {.code horizon = 0L} or omit {.arg newdata}.",
    es = "{.arg horizon} debe ser 0 cuando se provee {.arg newdata}. Defina {.code horizon = 0L} u omita {.arg newdata}."
  ),

  err_horizon_pos = list(
    pt = "{.arg horizon} deve ser um inteiro \u22650. Recebido: {.val {h}}.",
    en = "{.arg horizon} must be a non-negative integer. Got: {.val {h}}.",
    es = "{.arg horizon} debe ser un entero no negativo. Recibido: {.val {h}}."
  ),

  err_no_code_muni = list(
    pt = "{.arg newdata} deve conter a coluna {.val code_muni}.",
    en = "{.arg newdata} must contain the {.val code_muni} column.",
    es = "{.arg newdata} debe contener la columna {.val code_muni}."
  ),

  err_no_time_idx = list(
    pt = "{.arg newdata} deve conter a coluna {.val time_idx} (inteiro indicando o per\u00edodo).",
    en = "{.arg newdata} must contain the {.val time_idx} column (integer period index).",
    es = "{.arg newdata} debe contener la columna {.val time_idx} (entero que indica el per\u00edodo)."
  ),

  err_missing_covariates = list(
    pt = "Covari\u00e1vel(is) {.val {missing_str}} presente(s) no modelo mas ausente(s) em {.arg newdata}. Forne\u00e7a as colunas ou use {.arg covariates_new}.",
    en = "Covariate(s) {.val {missing_str}} present in model but missing from {.arg newdata}. Provide the columns or use {.arg covariates_new}.",
    es = "Covariable(s) {.val {missing_str}} presente(s) en el modelo pero ausente(s) en {.arg newdata}. Provea las columnas o use {.arg covariates_new}."
  ),

  err_unknown_override = list(
    pt = "{.arg covariates_new} cont\u00e9m vari\u00e1vel(is) que n\u00e3o est\u00e3o no modelo: {vars}. Covari\u00e1veis do modelo: {model_vars}.",
    en = "{.arg covariates_new} has variable(s) that are not in the model: {vars}. Model covariates: {model_vars}.",
    es = "{.arg covariates_new} contiene variable(s) que no est\u00e1n en el modelo: {vars}. Covariables del modelo: {model_vars}."
  ),

  err_override_length = list(
    pt = "{.arg covariates_new${cov}} deve ter comprimento 1 ou nrow(newdata) = {n} (somente 1 quando {.arg newdata} \u00e9 NULL); tem {len}.",
    en = "{.arg covariates_new${cov}} must have length 1 or nrow(newdata) = {n} (only 1 when {.arg newdata} is NULL); it has {len}.",
    es = "{.arg covariates_new${cov}} debe tener longitud 1 o nrow(newdata) = {n} (solo 1 cuando {.arg newdata} es NULL); tiene {len}."
  ),

  err_no_last_cov = list(
    pt = "Sem valores futuros para {vars}: o ajuste n\u00e3o os guarda por munic\u00edpio (covari\u00e1vel categ\u00f3rica ou ajuste antigo). Informe {.arg newdata} ou {.arg covariates_new}.",
    en = "No future values for {vars}: the fit does not store them by municipality (categorical covariate or old fit). Supply {.arg newdata} or {.arg covariates_new}.",
    es = "Sin valores futuros para {vars}: el ajuste no los guarda por municipio (covariable categ\u00f3rica o ajuste antiguo). Indique {.arg newdata} o {.arg covariates_new}."
  ),

  warn_na_pred = list(
    pt = "{n} predi\u00e7\u00e3o(\u00f5es) NA: munic\u00edpio fora do modelo, time_idx inv\u00e1lido ou covari\u00e1vel ausente.",
    en = "{n} NA prediction(s): municipality outside the model, invalid time_idx or missing covariate.",
    es = "{n} predicci\u00f3n(es) NA: municipio fuera del modelo, time_idx inv\u00e1lido o covariable ausente."
  ),

  warn_no_forecast_var = list(
    pt = "O ajuste n\u00e3o guarda a vari\u00e2ncia do efeito temporal ({.field $forecast}): intervalos futuros definidos como NA. Reajuste com {.fn sus_mod_spacetime_bayes}.",
    en = "The fit does not store the variance of the temporal effect ({.field $forecast}): future intervals set to NA. Refit with {.fn sus_mod_spacetime_bayes}.",
    es = "El ajuste no guarda la varianza del efecto temporal ({.field $forecast}): intervalos futuros definidos como NA. Reajuste con {.fn sus_mod_spacetime_bayes}."
  ),

  err_samples_unavailable = list(
    pt = "{.arg return_samples = TRUE} requer o ajuste INLA completo em {.field $inla_fit}, que {.fn sus_mod_spacetime_bayes} n\u00e3o armazena. Use {.code return_samples = FALSE} (intervalos gaussianos) ou anexe manualmente o objeto INLA como {.code fit$inla_fit}.",
    en = "{.arg return_samples = TRUE} requires the full INLA fit in {.field $inla_fit}, which {.fn sus_mod_spacetime_bayes} does not store. Use {.code return_samples = FALSE} (Gaussian intervals) or attach the INLA object manually as {.code fit$inla_fit}.",
    es = "{.arg return_samples = TRUE} requiere el ajuste INLA completo en {.field $inla_fit}, que {.fn sus_mod_spacetime_bayes} no almacena. Use {.code return_samples = FALSE} (intervalos gaussianos) o adjunte manualmente el objeto INLA como {.code fit$inla_fit}."
  )
)

# -- Internal message helper ---------------------------------------------------
#' @keywords internal
#' @noRd
.prl <- function(key, lang, ...) {
  entry <- .pred_msgs[[key]]
  if (is.null(entry)) return(key)
  msg <- entry[[lang]] %||% entry[["pt"]]
  if (...length() > 0L) {
    vars <- list(...)
    for (nm in names(vars)) {
      msg <- gsub(sprintf("\\{%s\\}", nm), as.character(vars[[nm]]), msg)
    }
  }
  msg
}

# =============================================================================
# EXPORTED FUNCTION
# =============================================================================

#' Generate Predictions from a Fitted Space-Time Bayesian Model
#'
#' @description
#' Produces approximate predictions at new or future space-time points from a
#' `climasus_spacetime_bayes` object fitted by [sus_mod_spacetime_bayes()].
#' This function is designed for **disease surveillance projections** and
#' **counterfactual scenario analysis** (e.g. "what if temperature was 2 °C
#' higher?").
#'
#' @section Algorithm:
#'
#' Because re-running INLA for new data is computationally expensive, this
#' function builds the linear predictor from stored posterior summaries:
#'
#' 1. Point value: \eqn{\hat{\eta} = x^{\top}\hat{\beta} + \hat{\phi}_i +
#'    \hat{\psi}_t + \hat{\delta}_{it}}, from posterior means. The interaction
#'    enters only if the model has one.
#' 2. Municipalities not in the fitted model get `NA`, with a warning.
#' 3. Periods after the last fitted one: `"rw1"` keeps the last level; `"rw2"`
#'    continues the last increment; `"ar1"` decays to zero as \eqn{\rho^h};
#'    `"iid_time"` returns to zero. Interactions of type II and IV keep their
#'    last value in each municipality; I and III return to zero.
#' 4. Variance: the joint posterior covariance of intercept, covariates and
#'    temporal effects is used when the fit stores it, plus the
#'    variances of \eqn{\phi_i} and \eqn{\delta_{it}} (assumed independent of
#'    the rest) and, ahead of the sample, the innovation variance of the temporal
#'    model: \eqn{h\sigma^2} (RW1), \eqn{\sigma^2\sum_{j=1}^{h} j^2} (RW2),
#'    \eqn{\sigma^2(1-\rho^{2h})} (AR1), \eqn{\sigma^2} (IID).
#' 5. Result: \eqn{\exp(\hat{\eta})} for Poisson / negative binomial,
#'    the inverse logit for binomial, \eqn{\hat{\eta}} for Gaussian, with 95%
#'    limits at \eqn{\hat{\eta} \pm 1.96\,\text{sd}} on the link scale.
#'
#' **Scale**: the offset is not included. With `offset` in the fit, `pred_mean`
#' is the relative risk (expected counts) or the rate (population); multiply it
#' and its limits by the future offset to obtain expected counts. `pred_mean` is
#' \eqn{\exp(E[\eta])}, close to the posterior median, so it is slightly lower
#' than `fit$rr$rr_mean`, the posterior mean of \eqn{\exp(\eta)}.
#'
#' **Intervals**: they are credible intervals for the risk (the mean), not
#' predictive intervals for observed counts, which also carry Poisson or
#' negative binomial variation and are wider.
#'
#' For periods and covariates already in the fit, `fit$rr` holds the exact
#' limits; those given here are somewhat wider.
#'
#' **Covariates ahead**: with `horizon`, each covariate keeps its last observed
#' value. For seasonal climate variables this is rarely adequate; supply
#' `newdata` with projected values.
#'
#' **Important**: this is an approximation. For the exact posterior, re-run
#' [sus_mod_spacetime_bayes()] with the future periods added to the data and
#' `NA` in the outcome.
#'
#' @section Covariate override (scenario analysis):
#'
#' `covariates_new` accepts a named list of scalar or vector overrides, e.g.:
#' ```r
#' covariates_new = list(temp_mean = new_grid$temp_mean + 2)
#' ```
#' Overrides are applied to the resolved covariate matrix **after** `newdata`
#' columns are extracted, so they can reference vectors of length
#' `nrow(newdata)`. Names that are not covariates of the model error.
#'
#' @param fit A `climasus_spacetime_bayes` object from
#'   [sus_mod_spacetime_bayes()]. Must contain a `$fixed` data frame
#'   (`term`, `mean`, `sd`); `$spatial_re` and `$temporal_re` are used when
#'   present. Errors otherwise.
#' @param newdata A `data.frame` with columns `code_muni` (IBGE code as used
#'   in the fit) and `time_idx` (integer period index, 1-based, same encoding
#'   as `fit$rr$time_idx`), plus one column per covariate term in
#'   `fit$fixed` (unless supplied through `covariates_new`); missing columns
#'   error. `NULL` (default) requires `horizon > 0`: a grid is built by
#'   crossing all fitted municipalities with the next `horizon` periods,
#'   carrying covariates forward from `fit$data_last_obs` (stored by [sus_mod_spacetime_bayes()]).
#' @param horizon Non-negative integer scalar. Periods ahead to predict when
#'   `newdata` is `NULL`, e.g. `6L`. Must be `0L` (default) when `newdata`
#'   is supplied (error otherwise); negative or `NA` errors.
#' @param covariates_new Named list of covariate overrides for scenarios, e.g.
#'   `list(temp_mean = newdata$temp_mean + 2)`. Each element is a scalar
#'   (recycled) or, with `newdata`, a vector of length `nrow(newdata)`; applied after
#'   `newdata` columns are read and may stand in for missing columns.
#'   Default `NULL` (no overrides).
#' @param include_ci Logical scalar. `TRUE` (default) adds 95% approximate
#'   credible limits of the risk (`pred_lower95`, `pred_upper95`); see
#'   **Algorithm**.
#' @param return_samples Logical scalar. `TRUE` requests raw INLA posterior
#'   samples (1000 draws) of the fitted model, not of `newdata`, and adds
#'   `$samples`. It requires `fit$inla_fit`,
#'   which [sus_mod_spacetime_bayes()] does not currently store, so it
#'   errors for fits from that function. Needs \pkg{INLA}. Default `FALSE`.
#' @param lang Character scalar. Message language: `"pt"` (default), `"en"`,
#'   or `"es"`; anything else errors (`match.arg`).
#' @param verbose Logical scalar. Print progress messages via \pkg{cli}.
#'   Default `TRUE`.
#'
#' @return A named list of class `c("climasus_spacetime_pred", "list")` with:
#'   \describe{
#'     \item{`$predictions`}{`data.frame` with columns `code_muni`, `time_idx`,
#'       `pred_mean`, and (if `include_ci = TRUE`) `pred_lower95`,
#'       `pred_upper95`.}
#'     \item{`$n_predicted`}{Integer. Total number of predicted observations.}
#'     \item{`$horizon`}{Integer. Horizon used (0 when `newdata` is supplied).}
#'     \item{`$call`}{The matched call.}
#'   }
#'   If `return_samples = TRUE` and INLA is available, an additional
#'   `$samples` slot contains raw INLA posterior samples (list from
#'   `INLA::inla.posterior.sample()`).
#'
#' The likelihood family is read from `fit$family` or `fit$model_spec$family`
#' (default `"poisson"` when absent).
#'
#' @references
#' Rue, H., Martino, S., & Chopin, N. (2009). Approximate Bayesian inference
#' for latent Gaussian models by using integrated nested Laplace approximations.
#' \emph{Journal of the Royal Statistical Society: Series B}, 71(2), 319-392.
#'
#' Blangiardo, M., & Cameletti, M. (2015).
#' \emph{Spatial and Spatio-temporal Bayesian Models with R-INLA}. Wiley.
#'
#' Held, L., Schrödle, B., & Rue, H. (2010). Posterior and cross-validatory predictive
#' checks: a comparison of MCMC and INLA. In \emph{Statistical Modelling and
#' Regression Structures} (pp. 91-110). Physica-Verlag HD.
#'
#' @seealso
#' [sus_mod_spacetime_bayes()] to fit the model,
#' [sus_mod_spacetime_exceedance()] for exceedance probabilities,
#' [sus_mod_spatial_bayes()] for cross-sectional Bayesian disease mapping,
#' [sus_mod_spatial_weights()] to build the spatial adjacency object,
#' [sus_mod_spatial_moran()] for exploratory spatial autocorrelation analysis.
#'
#' @examples
#' \dontrun{
#' library(climasus4r)
#'
#' # Assume `st_fit` is a climasus_spacetime_bayes object
#' # fitted on monthly data for 2015-2020
#'
#' # 1. In-sample values (goodness of fit; not a validation, since the same data
#' #    were used to fit the model). `training_data` needs `time_idx`.
#' pred_insample <- sus_mod_spacetime_predict(
#'   fit     = st_fit,
#'   newdata = training_data,
#'   lang    = "pt"
#' )
#' head(pred_insample$predictions)
#'
#' # 2. Out-of-sample: 6 months ahead
#' pred_future <- sus_mod_spacetime_predict(
#'   fit     = st_fit,
#'   horizon = 6L,
#'   lang    = "en"
#' )
#' pred_future$predictions
#'
#' # 3. Counterfactual: +2 degrees C scenario
#' pred_counter <- sus_mod_spacetime_predict(
#'   fit            = st_fit,
#'   newdata        = new_grid,
#'   covariates_new = list(temp_mean = new_grid$temp_mean + 2),
#'   lang           = "pt"
#' )
#' }
#'
#' @export
sus_mod_spacetime_predict <- function(
    fit,
    newdata        = NULL,
    horizon        = 0L,
    covariates_new = NULL,
    include_ci     = TRUE,
    return_samples = FALSE,
    lang           = "pt",
    verbose        = TRUE
) {
  .call <- match.call()
  lang  <- match.arg(lang, c("pt", "en", "es"))

  # -- 0. validate fit object ---------------------------------------------------
  if (verbose) cli::cli_progress_step(.prl("step_validate", lang))

  if (!inherits(fit, "climasus_spacetime_bayes")) {
    cli::cli_abort(.prl("err_not_spacetime", lang))
  }

  if (is.null(fit[["fixed"]]) || !is.data.frame(fit[["fixed"]])) {
    cli::cli_abort(.prl("err_no_fixed", lang))
  }

  # horizon validation
  horizon <- as.integer(horizon)
  if (is.na(horizon) || horizon < 0L) {
    cli::cli_abort(.prl("err_horizon_pos", lang, h = horizon))
  }

  if (!is.null(newdata) && horizon > 0L) {
    cli::cli_abort(.prl("err_horizon_newdata", lang))
  }

  # return_samples: requires inla_fit slot
  if (isTRUE(return_samples)) {
    if (is.null(fit[["inla_fit"]])) {
      cli::cli_abort(.prl("err_samples_unavailable", lang))
    }
  }

  # -- 1. extract model components ----------------------------------------------
  if (verbose) cli::cli_progress_step(.prl("step_extract", lang))

  fixed_df <- fit[["fixed"]]   # data.frame: term, mean, sd (minimum columns)

  # Identify fixed-effect terms (exclude intercept for design matrix building)
  all_terms    <- fixed_df[["term"]]
  intercept_ix <- grepl("^(Intercept|\\(Intercept\\))$", all_terms,
                        ignore.case = TRUE)
  covariate_terms <- all_terms[!intercept_ix]

  # beta vector (posterior means) and sd vector
  beta_mean_vec <- stats::setNames(fixed_df[["mean"]], all_terms)
  beta_sd_vec   <- if ("sd" %in% names(fixed_df)) {
    stats::setNames(fixed_df[["sd"]], all_terms)
  } else {
    stats::setNames(rep(0, length(all_terms)), all_terms)
  }

  # Intercept contribution (sum handles unlikely multi-intercept edge case)
  intercept_val <- if (any(intercept_ix)) sum(beta_mean_vec[intercept_ix]) else 0
  intercept_var <- if (any(intercept_ix)) sum(beta_sd_vec[intercept_ix]^2)  else 0

  # Spatial random effects
  # Slot precedence: $spatial_re > $random (both may exist depending on fit impl.)
  spatial_re <- NULL
  if (!is.null(fit[["spatial_re"]]) && is.data.frame(fit[["spatial_re"]])) {
    spatial_re <- fit[["spatial_re"]]
  } else if (!is.null(fit[["random"]]) && is.data.frame(fit[["random"]]) &&
             "phi_mean" %in% names(fit[["random"]])) {
    spatial_re <- fit[["random"]]
  }

  # Temporal random effects: data.frame(time_idx, gamma_mean, [gamma_sd])
  temporal_re <- if (!is.null(fit[["temporal_re"]]) &&
                     is.data.frame(fit[["temporal_re"]])) {
    fit[["temporal_re"]]
  } else {
    NULL
  }

  # Family / link
  model_family <- fit[["family"]] %||% fit[["model_spec"]][["family"]] %||% "poisson"
  temporal_model <- fit[["temporal_model"]] %||% fit[["model_spec"]][["temporal_model"]]

  # -- 2. build prediction grid -------------------------------------------------
  if (!is.null(newdata)) {
    # 2a. use supplied newdata
    if (verbose) {
      cli::cli_progress_step(.prl("step_newdata", lang, n = nrow(newdata)))
    }

    nd <- as.data.frame(newdata)

    if (!("code_muni" %in% names(nd))) {
      cli::cli_abort(.prl("err_no_code_muni", lang))
    }
    if (!("time_idx" %in% names(nd))) {
      cli::cli_abort(.prl("err_no_time_idx", lang))
    }

    # check covariate presence (overrides may satisfy missing columns)
    provided_overrides <- if (!is.null(covariates_new)) names(covariates_new) else character(0L)
    needed_from_data   <- setdiff(covariate_terms, provided_overrides)
    missing_from_nd    <- setdiff(needed_from_data, names(nd))

    if (length(missing_from_nd) > 0L) {
      cli::cli_abort(
        .prl("err_missing_covariates", lang,
             missing_str = paste(missing_from_nd, collapse = ", "))
      )
    }

    pred_grid <- nd

  } else {
    # 2b. build synthetic forward grid (horizon periods)
    if (horizon == 0L) {
      # nothing to predict; return empty result
      empty_pred <- data.frame(
        code_muni    = character(0L),
        time_idx     = integer(0L),
        pred_mean    = numeric(0L),
        stringsAsFactors = FALSE
      )
      if (include_ci) {
        empty_pred[["pred_lower95"]] <- numeric(0L)
        empty_pred[["pred_upper95"]] <- numeric(0L)
      }
      return(
        structure(
          list(
            predictions = empty_pred,
            n_predicted = 0L,
            horizon     = 0L,
            call        = .call
          ),
          class = c("climasus_spacetime_pred", "list")
        )
      )
    }

    # Last observed time index
    last_t <- if (!is.null(temporal_re) && "time_idx" %in% names(temporal_re)) {
      max(temporal_re[["time_idx"]], na.rm = TRUE)
    } else if (!is.null(fit[["fitted"]]) && is.data.frame(fit[["fitted"]]) &&
               "time_idx" %in% names(fit[["fitted"]])) {
      max(fit[["fitted"]][["time_idx"]], na.rm = TRUE)
    } else {
      1L
    }

    if (verbose) {
      cli::cli_alert_info(
        .prl("warn_horizon_only", lang, horizon = horizon, last_t = last_t)
      )
    }

    # Municipalities in the fitted model
    fitted_munis <- if (!is.null(spatial_re) && "code_muni" %in% names(spatial_re)) {
      unique(spatial_re[["code_muni"]])
    } else if (!is.null(fit[["fitted"]]) && is.data.frame(fit[["fitted"]]) &&
               "code_muni" %in% names(fit[["fitted"]])) {
      unique(fit[["fitted"]][["code_muni"]])
    } else {
      character(0L)
    }

    future_t <- seq_len(horizon) + last_t

    if (length(fitted_munis) > 0L) {
      pred_grid <- expand.grid(
        code_muni = fitted_munis,
        time_idx  = future_t,
        KEEP.OUT.ATTRS = FALSE,
        stringsAsFactors = FALSE
      )
    } else {
      pred_grid <- data.frame(
        code_muni = character(0L),
        time_idx  = integer(0L),
        stringsAsFactors = FALSE
      )
    }

    # Carry forward last-observed covariate values from fit$data_last_obs
    if (length(covariate_terms) > 0L && !is.null(fit[["data_last_obs"]]) &&
        is.data.frame(fit[["data_last_obs"]])) {
      last_obs <- fit[["data_last_obs"]]
      pos <- match(pred_grid[["code_muni"]], last_obs[["code_muni"]])
      for (cv in intersect(covariate_terms, names(last_obs))) {
        pred_grid[[cv]] <- last_obs[[cv]][pos]
      }
    }
    no_value <- setdiff(covariate_terms, c(names(pred_grid), names(covariates_new)))
    if (length(no_value) > 0L) {
      cli::cli_abort(
        .prl("err_no_last_cov", lang, vars = paste(no_value, collapse = ", "))
      )
    }
  }

  # -- 3. apply covariate overrides ---------------------------------------------
  if (!is.null(covariates_new)) {
    unknown <- setdiff(names(covariates_new), covariate_terms)
    if (length(unknown) > 0L || is.null(names(covariates_new))) {
      cli::cli_abort(
        .prl("err_unknown_override", lang,
             vars       = paste(unknown, collapse = ", "),
             model_vars = paste(covariate_terms, collapse = ", "))
      )
    }
    for (cov_nm in names(covariates_new)) {
      len <- length(covariates_new[[cov_nm]])
      if (len != 1L && (is.null(newdata) || len != nrow(pred_grid))) {
        cli::cli_abort(
          .prl("err_override_length", lang, cov = cov_nm,
               n = nrow(pred_grid), len = len)
        )
      }
      if (verbose) {
        cli::cli_alert_info(.prl("warn_covariate_override", lang, cov = cov_nm))
      }
      pred_grid[[cov_nm]] <- covariates_new[[cov_nm]]
    }
  }

  n_pred <- nrow(pred_grid)

  # -- 4. compute approximate linear predictor ----------------------------------
  if (verbose) cli::cli_progress_step(.prl("step_lp", lang))

  # 4a. fixed effects
  t_vec <- as.integer(pred_grid[["time_idx"]])
  X     <- matrix(1, n_pred, 1L + length(covariate_terms),
                  dimnames = list(NULL, c("(Intercept)", covariate_terms)))
  for (trm in covariate_terms) X[, trm] <- as.numeric(pred_grid[[trm]])

  # bayes returns psi_mean/psi_sd; older objects use gamma_mean/gamma_sd
  psi_mean <- temporal_re[["psi_mean"]] %||% temporal_re[["gamma_mean"]]
  psi_sd   <- temporal_re[["psi_sd"]] %||% temporal_re[["gamma_sd"]] %||%
    rep(0, length(psi_mean))
  psi_t    <- temporal_re[["time_idx"]]
  has_psi  <- !is.null(psi_mean) && !is.null(psi_t)
  fc       <- fit[["forecast"]]

  # Joint posterior covariance of intercept, covariates and temporal effects;
  # diagonal when the fitted object does not carry it.
  fx    <- colnames(X)
  psi_n <- if (has_psi) paste0("psi_", psi_t)
  V     <- fc[["lincomb_cov"]]
  if (is.null(V) || !all(c(fx, psi_n) %in% rownames(V))) {
    V <- diag(c(intercept_var, beta_sd_vec[covariate_terms]^2,
                if (has_psi) psi_sd^2), length(fx) + length(psi_n))
    dimnames(V) <- list(c(fx, psi_n), c(fx, psi_n))
  }
  eta_total     <- drop(X %*% c(intercept_val, beta_mean_vec[covariate_terms]))
  eta_var_total <- rowSums((X %*% V[fx, fx, drop = FALSE]) * X)

  # 4b. temporal effect: each period is a weighted sum of the fitted effects,
  # plus innovation variance ahead of the sample
  t_max  <- if (has_psi) max(psi_t, na.rm = TRUE) else Inf
  steps  <- pmax(t_vec - t_max, 0)
  future <- !is.na(steps) & steps > 0

  if (has_psi) {
    ut      <- unique(t_vec)
    h       <- pmax(ut - t_max, 0)
    ahead   <- which(h > 0)
    model_t <- tolower(temporal_model %||% "rw1")
    rho     <- fc[["temporal_rho"]] %||% NA_real_
    s2      <- fc[["temporal_var"]] %||% NA_real_

    w <- outer(ut, psi_t, function(a, b) as.numeric(a == b))
    w[!(ut %in% psi_t), ] <- NA_real_
    innov <- rep(0, length(ut))
    if (length(ahead) > 0L) {
      ha       <- h[ahead]
      last     <- match(t_max, psi_t)
      w[ahead, ] <- 0
      w[ahead, last] <- switch(model_t, rw2 = 1 + ha, ar1 = rho^ha,
                               iid_time = 0, 1)
      if (model_t == "rw2") w[ahead, match(t_max - 1L, psi_t)] <- -ha
      innov[ahead] <- s2 * switch(
        model_t,
        rw2 = ha * (ha + 1) * (2 * ha + 1) / 6,   # sum of squares 1..h
        ar1 = 1 - rho^(2 * ha),                   # s2 is the marginal variance
        iid_time = 1,
        ha
      )
      if (verbose) {
        cli::cli_progress_step(
          .prl("step_horizon", lang, horizon = max(ha), model = toupper(model_t))
        )
      }
      if (include_ci && anyNA(innov)) {
        cli::cli_warn(.prl("warn_no_forecast_var", lang))
      }
    }
    k <- match(t_vec, ut)
    eta_total     <- eta_total + drop(w %*% psi_mean)[k]
    cross         <- w %*% V[psi_n, fx, drop = FALSE]
    eta_var_total <- eta_var_total + 2 * rowSums(X * cross[k, , drop = FALSE]) +
      rowSums((w %*% V[psi_n, psi_n, drop = FALSE]) * w)[k] + innov[k]
  }

  # 4c. spatial effect: NA outside the fitted municipalities
  if (!is.null(spatial_re) && "code_muni" %in% names(spatial_re)) {
    sp_match <- match(pred_grid[["code_muni"]], spatial_re[["code_muni"]])
    if (anyNA(sp_match)) {
      new_muni_vals <- unique(pred_grid[["code_muni"]][is.na(sp_match)])
      cli::cli_warn(
        .prl("warn_new_muni", lang,
             n_new = length(new_muni_vals),
             munis = paste(utils::head(new_muni_vals, 5L), collapse = ", "))
      )
    }
    eta_total <- eta_total + spatial_re[["phi_mean"]][sp_match]
    if ("phi_sd" %in% names(spatial_re)) {
      eta_var_total <- eta_var_total + spatial_re[["phi_sd"]][sp_match]^2
    }
  }

  # 4d. space-time interaction. Types II and IV are random walks in time and
  # carry their last value forward; I and III are independent between periods.
  inter <- fit[["interaction_re"]]
  if (is.data.frame(inter)) {
    carry <- isTRUE(fit[["model_spec"]][["interaction_type"]] %in% c("II", "IV"))
    pos   <- match(paste(pred_grid[["code_muni"]], pmin(t_vec, t_max)),
                   paste(inter[["code_muni"]], inter[["time_idx"]]))
    use   <- !future | carry
    eta_total[use]     <- eta_total[use] + inter[["gamma_mean"]][pos[use]]
    eta_var_total[use] <- eta_var_total[use] + inter[["gamma_sd"]][pos[use]]^2
    d_var <- fc[["interaction_var"]]
    d_var <- d_var[["var"]][match(pred_grid[["code_muni"]], d_var[["code_muni"]])]
    if (any(future)) {
      eta_var_total[future] <- eta_var_total[future] +
        if (is.null(d_var)) NA_real_ else
          d_var[future] * (if (carry) steps[future] else 1)
    }
  }

  if (anyNA(eta_total)) {
    cli::cli_warn(.prl("warn_na_pred", lang, n = sum(is.na(eta_total))))
  }

  # -- 5. credible intervals ----------------------------------------------------
  if (verbose) cli::cli_progress_step(.prl("step_ci", lang))

  use_log_link <- model_family %in% c(
    "poisson", "nbinomial", "negative.binomial",
    "zeroinflatednbinomial0", "zeroinflatednbinomial1",
    "zeroinflatedpoisson0", "zeroinflatedpoisson1"
  )

  inv_link <- if (use_log_link) exp else
    if (model_family == "binomial") stats::plogis else identity
  se_vec        <- sqrt(eta_var_total)
  pred_mean_vec <- inv_link(eta_total)
  pred_lo_vec   <- inv_link(eta_total - 1.96 * se_vec)
  pred_hi_vec   <- inv_link(eta_total + 1.96 * se_vec)

  # -- 6. assemble predictions data.frame ---------------------------------------
  out_df <- data.frame(
    code_muni = pred_grid[["code_muni"]],
    time_idx  = pred_grid[["time_idx"]],
    pred_mean = pred_mean_vec,
    stringsAsFactors = FALSE,
    row.names = NULL
  )

  if (include_ci) {
    out_df[["pred_lower95"]] <- pred_lo_vec
    out_df[["pred_upper95"]] <- pred_hi_vec
  }

  # -- 7. posterior samples (optional) ------------------------------------------
  samples_list <- NULL
  if (isTRUE(return_samples)) {
    ask_install_inla <- NULL
    rlang::check_installed(
      "INLA",
      reason = paste0(
        "for posterior predictive sampling. ",
        "Install via: install.packages('INLA', ",
        "repos='https://inla.r-inla-download.org/R/stable')"
      ),
      action = ask_install_inla
    )
    samples_list <- tryCatch(
      {
        samp <- INLA::inla.posterior.sample(1000L, fit[["inla_fit"]])
        samp
      },
      error = function(e) {
        cli::cli_alert_warning(
          "Posterior sampling failed: {conditionMessage(e)}. Returning NULL."
        )
        NULL
      }
    )
  }

  # -- 8. done message ----------------------------------------------------------
  if (verbose) {
    cli::cli_alert_warning(.prl("warn_approx", lang))
    cli::cli_alert_success(
      .prl("done", lang, n_pred = n_pred, horizon = horizon)
    )
  }

  # -- 9. return ----------------------------------------------------------------
  result <- structure(
    list(
      predictions = out_df,
      n_predicted = n_pred,
      horizon     = horizon,
      call        = .call
    ),
    class = c("climasus_spacetime_pred", "list")
  )

  if (!is.null(samples_list)) {
    result[["samples"]] <- samples_list
  }

  result
}

# =============================================================================
# S3 METHODS
# =============================================================================

#' Print method for climasus_spacetime_pred objects
#'
#' Displays a formatted summary of space-time predictions, including the
#' number of predicted observations, the forward horizon, municipality and
#' time-index range, and a preview of the predictions table.
#'
#' @param x A `climasus_spacetime_pred` object from
#'   [sus_mod_spacetime_predict()].
#' @param n_rows Integer. Maximum number of prediction rows to display in the
#'   preview. Default `6L`.
#' @param ... Additional arguments (ignored).
#'
#' @return Invisibly returns `x`.
#'
#' @export
print.climasus_spacetime_pred <- function(x, n_rows = 6L, ...) {
  cli::cli_h1(
    "climasus4r -- Space-Time Predictions ({.cls climasus_spacetime_pred})"
  )

  has_ci   <- all(c("pred_lower95", "pred_upper95") %in% names(x$predictions))
  n_munis  <- length(unique(x$predictions[["code_muni"]]))
  t_range  <- if (x$n_predicted > 0L) {
    paste0(
      min(x$predictions[["time_idx"]], na.rm = TRUE),
      " - ",
      max(x$predictions[["time_idx"]], na.rm = TRUE)
    )
  } else {
    "none"
  }

  cli::cli_dl(c(
    "Predicted observations" = as.character(x$n_predicted),
    "Horizon"                = as.character(x$horizon),
    "Municipalities"         = as.character(n_munis),
    "Time indices"           = t_range,
    "Credible intervals"     = if (has_ci) "95% CrI (approximate)" else "not computed"
  ))

  cli::cli_rule(left = "Predictions preview")

  if (x$n_predicted == 0L) {
    cli::cli_text("{.emph (no predictions)}")
  } else {
    n_show <- min(as.integer(n_rows), x$n_predicted)
    pd     <- x$predictions[seq_len(n_show), , drop = FALSE]
    for (i in seq_len(n_show)) {
      muni    <- pd[["code_muni"]][i]
      tidx    <- pd[["time_idx"]][i]
      pmean_s <- formatC(pd[["pred_mean"]][i], digits = 4, format = "f")
      if (has_ci) {
        plo_s <- formatC(pd[["pred_lower95"]][i], digits = 4, format = "f")
        phi_s <- formatC(pd[["pred_upper95"]][i], digits = 4, format = "f")
        cli::cli_text(
          "{.field {muni}} t={tidx}: {pmean_s}  [{plo_s}, {phi_s}]"
        )
      } else {
        cli::cli_text("{.field {muni}} t={tidx}: {pmean_s}")
      }
    }
    if (x$n_predicted > n_show) {
      cli::cli_text(
        "... {x$n_predicted - n_show} more prediction(s) not shown."
      )
    }
  }

  cli::cli_rule()
  cli::cli_alert_info(
    "Approximate linear predictor. ",
    "For exact posterior predictive distributions, ",
    "refit with {.fn sus_mod_spacetime_bayes} on the full dataset."
  )

  invisible(x)
}

#' Summary method for climasus_spacetime_pred objects
#'
#' Alias for [print.climasus_spacetime_pred()].
#'
#' @param object A `climasus_spacetime_pred` object.
#' @param ... Additional arguments passed to [print.climasus_spacetime_pred()].
#'
#' @return Invisibly returns `object`.
#'
#' @export
summary.climasus_spacetime_pred <- function(object, ...) {
  print(object, ...)
  invisible(object)
}
