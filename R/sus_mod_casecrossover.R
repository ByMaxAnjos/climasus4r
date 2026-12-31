# =============================================================================
# sus_mod_casecrossover.R
# Time-Stratified Case-Crossover Analysis for Climate-Health Data
#
# Theory:
#   Conditional Poisson: Armstrong et al. (2014, BMC Med Res Methodol);
#                        Whitaker et al. (2006, Stat Med)
#   Case-crossover: Maclure (1991, Am J Epidemiol); Levy et al. (2001, Epidemiology)
# Input : climasus_df at stage "aggregate" or "climate", or plain data.frame
#         with a date column, an outcome count column, and an exposure column.
# Output: climasus_casecrossover object (list with model, OR table, diagnostics)
# =============================================================================

# ── NSE variable declarations ─────────────────────────────────────────────────
utils::globalVariables(c(
  "date", "outcome_val", "exposure_val", "exposure_raw", "stratum_id",
  "is_case", "year_val", "week_val", "month_val",
  "term", "lag_spec", "or", "or_lo", "or_hi", "p_value", "estimate"
))

# ── Local i18n ────────────────────────────────────────────────────────────────
.scc_labels <- list(
  step_validate = list(
    pt = "Validando entradas...",
    en = "Validating inputs...",
    es = "Validando entradas..."
  ),
  step_data = list(
    pt = "Preparando dataset ({n_obs} obs, lag(s): {lags_str}, {n_strata} estratos)...",
    en = "Preparing dataset ({n_obs} obs, lag(s): {lags_str}, {n_strata} strata)...",
    es = "Preparando dataset ({n_obs} obs, lag(s): {lags_str}, {n_strata} estratos)..."
  ),
  step_fit = list(
    pt = "Ajustando case-crossover ({method})...",
    en = "Fitting case-crossover ({method})...",
    es = "Ajustando case-crossover ({method})..."
  ),
  done = list(
    pt = "Concluido. {meas} = {or} [{or_lo}, {or_hi}] (p = {pval})",
    en = "Done. {meas} = {or} [{or_lo}, {or_hi}] (p = {pval})",
    es = "Listo. {meas} = {or} [{or_lo}, {or_hi}] (p = {pval})"
  ),
  err_no_date = list(
    pt = "Coluna 'date' nao encontrada nos dados.",
    en = "Column 'date' not found in data.",
    es = "Columna 'date' no encontrada en los datos."
  ),
  err_no_outcome = list(
    pt = "Coluna de desfecho {.val {outcome_col}} nao encontrada. Disponiveis: {.val {avail}}.",
    en = "Outcome column {.val {outcome_col}} not found. Available: {.val {avail}}.",
    es = "Columna de resultado {.val {outcome_col}} no encontrada. Disponibles: {.val {avail}}."
  ),
  err_no_exposure = list(
    pt = "Coluna de exposicao {.val {exposure_col}} nao encontrada. Disponiveis: {.val {avail}}.",
    en = "Exposure column {.val {exposure_col}} not found. Available: {.val {avail}}.",
    es = "Columna de exposicion {.val {exposure_col}} no encontrada. Disponibles: {.val {avail}}."
  ),
  err_bad_method = list(
    pt = "{.arg method} deve ser 'conditional_poisson' ou 'clogit'.",
    en = "{.arg method} must be 'conditional_poisson' or 'clogit'.",
    es = "{.arg method} debe ser 'conditional_poisson' o 'clogit'."
  ),
  err_bad_family = list(
    pt = "{.arg family} deve ser 'quasipoisson' ou 'poisson'.",
    en = "{.arg family} must be 'quasipoisson' or 'poisson'.",
    es = "{.arg family} debe ser 'quasipoisson' o 'poisson'."
  ),
  err_bad_lag = list(
    pt = "{.arg lag} deve conter apenas inteiros >= 0.",
    en = "{.arg lag} must contain only integers >= 0.",
    es = "{.arg lag} debe contener solo enteros >= 0."
  ),
  err_no_estimate = list(
    pt = "O efeito da exposi\u00e7\u00e3o n\u00e3o p\u00f4de ser estimado: ela n\u00e3o varia dentro dos estratos, ou os estratos s\u00e3o grandes demais para {.val clogit}.",
    en = "The exposure effect could not be estimated: it does not vary within the strata, or the strata are too large for {.val clogit}.",
    es = "No se pudo estimar el efecto de la exposici\u00f3n: no var\u00eda dentro de los estratos, o los estratos son demasiado grandes para {.val clogit}."
  ),
  warn_gaps = list(
    pt = "[METODOLOGIA] {n} dia(s) ausente(s) na s\u00e9rie. Se forem dias sem nenhum caso, inclua-os com contagem 0: sem eles o resultado fica enviesado.",
    en = "[METODOLOGIA] {n} day(s) missing from the series. If they are days with no cases, add them with a count of 0: without them the result is biased.",
    es = "[METODOLOGIA] {n} d\u00eda(s) ausente(s) en la serie. Si son d\u00edas sin casos, incl\u00fayalos con conteo 0: sin ellos el resultado queda sesgado."
  ),
  err_bad_stratum = list(
    pt = "{.arg stratum} deve ser 'month_dow', 'month', 'week', ou o nome de uma coluna existente ({.val {stratum}}).",
    en = "{.arg stratum} must be 'month_dow', 'month', 'week', or an existing column name ({.val {stratum}}).",
    es = "{.arg stratum} debe ser 'month_dow', 'month', 'week', o el nombre de una columna existente ({.val {stratum}})."
  ),
  err_no_cases = list(
    pt = "Nenhum caso encontrado ({outcome_col} > 0) apos remocao de missings.",
    en = "No cases found ({outcome_col} > 0) after removing missing values.",
    es = "Ningun caso encontrado ({outcome_col} > 0) tras eliminar valores faltantes."
  ),
  err_survival = list(
    pt = "Pacote {.pkg survival} necessario para {.arg method = 'clogit'}. Instale com install.packages('survival').",
    en = "Package {.pkg survival} required for {.arg method = 'clogit'}. Install with install.packages('survival').",
    es = "Paquete {.pkg survival} necesario para {.arg method = 'clogit'}. Instale con install.packages('survival')."
  ),
  warn_lang = list(
    pt = "Idioma {.val {lang}} nao suportado. Usando {.val pt}.",
    en = "Unsupported language {.val {lang}}. Using {.val pt}.",
    es = "Idioma {.val {lang}} no soportado. Usando {.val pt}."
  ),
  warn_few_strata = list(
    pt = "[METODOLOGIA] Apenas {n_strata} estrato(s). Recomenda-se >= 12 estratos para estimativas estaveis.",
    en = "[METODOLOGIA] Only {n_strata} strata. At least 12 recommended for stable estimates.",
    es = "[METODOLOGIA] Solo {n_strata} estratos. Se recomiendan >= 12 para estimaciones estables."
  ),
  warn_clogit_binary = list(
    pt = "method='clogit' trata o desfecho como binario (is_case = count > 0). Para dados de contagem, considere method='conditional_poisson'.",
    en = "method='clogit' treats outcome as binary (is_case = count > 0). For count data, consider method='conditional_poisson'.",
    es = "method='clogit' trata el resultado como binario (is_case = count > 0). Para datos de conteo, considere method='conditional_poisson'."
  )
)

#' @keywords internal
#' @noRd
.sccl <- function(key, lang, ...) {
  entry <- .scc_labels[[key]]
  if (is.null(entry)) return(key)
  msg <- entry[[lang]] %||% entry[["pt"]]
  # Plain substitution: glue() cannot parse messages that carry cli markup ({.val ...})
  args <- list(...)
  for (nm in names(args))
    msg <- gsub(paste0("{", nm, "}"), as.character(args[[nm]]), msg, fixed = TRUE)
  msg
}


# ── Exported function ─────────────────────────────────────────────────────────

#' Time-Stratified Case-Crossover Analysis for Climate-Health Data
#'
#' Fits a time-stratified case-crossover model to quantify the association
#' between a climate exposure and a daily health outcome. Days are compared only
#' with other days of the same stratum: by default the same weekday of the same
#' month and year, the usual time-stratified design (Levy et al., 2001), which
#' removes long-term trends, seasonality and weekly patterns by design. Two fitting methods are supported:
#' `"conditional_poisson"` (GLM with stratum fixed effects, default) for
#' aggregate count data, and `"clogit"` (conditional logistic regression) for
#' binary outcomes or rare events.
#'
#' @section Statistical framework:
#'
#' **`"conditional_poisson"` method** (Armstrong et al., 2014):
#'
#' \deqn{\log(E[Y_t]) = \alpha_s + \beta X_t + \mathbf{z}_t^\top \boldsymbol{\gamma}}
#'
#' where \eqn{\alpha_s} is a stratum-specific intercept (absorbed as
#' `factor(stratum_id)` in the GLM), \eqn{X_t} is the (possibly lagged or
#' averaged) exposure on day \eqn{t}, and \eqn{\mathbf{z}_t} are optional
#' time-varying covariates. The rate ratio is \eqn{RR = e^\beta}. With the same
#' strata this is the estimate of a case-crossover analysis in which every case
#' is one matched set. Strata without cases carry no information and are left
#' out of the fit. Confidence intervals allow for overdispersion
#' (`"quasipoisson"`) but not for autocorrelation left in the residuals.
#'
#' **`"clogit"` method** (Maclure, 1991; Levy et al., 2001):
#'
#' Uses `survival::clogit()` with the binary indicator
#' \eqn{D_t = \mathbf{1}(Y_t > 0)} as the outcome and the exact conditional
#' likelihood. Days with cases are compared with days without cases in the same
#' stratum; a day with several cases counts once. The odds ratio approximates
#' the rate ratio only when days with cases are rare; otherwise use
#' `"conditional_poisson"`.
#'
#' @section Lag specification:
#'
#' The `lag` argument controls how the daily exposure is lagged before the
#' association is estimated:
#' - **Single integer** (e.g., `lag = 0`): uses the exposure exactly `lag` days
#'   before the outcome day.
#' - **Integer vector** (e.g., `lag = 0:6`): uses the arithmetic mean of
#'   exposures at all specified lags — a moving average common for temperature
#'   (e.g., `lag = 0:6` is the "lag 0-6" or "mean temperature over 7 days").
#'
#' @param data A `climasus_df`, tibble or `data.frame` with one row per day
#'   (typically the output of [sus_climate_aggregate()] or [sus_grid_join()]),
#'   or one row per day and municipality (`code_muni`). With several
#'   municipalities, lags are taken within each one and each is compared only
#'   with itself, in the same month. Must contain a column named exactly `date`,
#'   the outcome column and the exposure column. Lags are taken by calendar
#'   date: a day whose lagged exposure is absent is dropped. Days without cases
#'   must be present with a count of 0; missing days raise a message. Other
#'   classes error.
#' @param outcome_col Character scalar. Name of the daily outcome count
#'   column (e.g. `"n_obitos"`, `"n_internacoes"`). Default `"n_obitos"`.
#'   When the argument is omitted and there is no `"n_obitos"`, the first known
#'   count column is used. A given name that is absent errors, and so does a
#'   column with no value > 0.
#' @param exposure_col Character scalar. Name of the exposure column. Required
#'   (no default, no auto-detection, unlike [sus_mod_dlnm()]); errors if
#'   missing or absent. Examples: `"tair_dry_bulb_c"`, `"pm25_mean"`,
#'   `"precip_mm"`.
#' @param covariates Character vector or `NULL` (default). Names of extra
#'   columns entered linearly, e.g. `c("rh_mean", "holiday")`. They should vary
#'   within strata (day-of-week dummies, holidays, humidity); long-term trend
#'   and seasonality are already handled by the strata. Errors if any name is
#'   not in `data`. Rows with `NA` in any used column are dropped.
#' @param stratum Character scalar. Defines the matching strata:
#'   - `"month_dow"` (default): same year, month and day of the week.
#'   - `"month"`: calendar year-month (e.g. `"2021-07"`). Days of the week are
#'     mixed: with a weekly pattern in the outcome the estimate can be biased.
#'     It was the default up to version 1.0.1.
#'   - `"week"`: ISO year-week (e.g. `"2021-W27"`). Also mixes weekdays.
#'   - the name of any column in `data`: its values are used as stratum IDs. Keep
#'     the year in them, otherwise years are pooled.
#'
#'   A value that is neither keyword nor column errors. A warning is issued
#'   when fewer than 12 strata remain.
#' @param lag Non-negative integer scalar or vector, default `0L`.
#'   - Scalar (`0`, `3L`): exposure `lag` days before the outcome day.
#'   - Vector (`0:6`, `c(0, 1, 2)`): the arithmetic mean of the exposure at all
#'     listed lags (moving average, e.g. `0:6` = lag 0-6). A vector is a set,
#'     not a range: `c(0, 6)` averages only lags 0 and 6.
#'
#'   The first `max(lag)` days become `NA` and are dropped. Negative or missing
#'   values error. Repeated values count once.
#' @param method Character scalar. Fitting method:
#'   - `"conditional_poisson"` (default): GLM with stratum fixed effects
#'     (`stats::glm()` with `family`); preferred for aggregate counts. The
#'     returned `or` columns are rate ratios (RR).
#'   - `"clogit"`: conditional logistic regression with
#'     `survival::clogit()` (requires \pkg{survival}; errors if missing).
#'     Outcome is binarised (`count > 0`); suited to rare events. A warning
#'     about the binarisation is always issued.
#'
#'   Other values error.
#' @param family Character scalar. GLM family for `"conditional_poisson"`:
#'   `"quasipoisson"` (default; handles overdispersion) or `"poisson"`. Other
#'   values error. Ignored for `"clogit"`.
#' @param alpha Numeric scalar in (0, 1). Significance level; CI use
#'   `qnorm(1 - alpha / 2)` on the log scale. Default `0.05` (95% CI).
#' @param lang Character scalar: `"pt"` (default), `"en"`, `"es"`. Language of
#'   messages; unsupported values warn and fall back to `"pt"`.
#' @param verbose Logical scalar. If `TRUE` (default) prints progress messages.
#'
#' @return A `climasus_casecrossover` list with:
#'   \describe{
#'     \item{`$model`}{The fitted model object: a `glm` for
#'       `"conditional_poisson"` or a `clogit` object for `"clogit"`.}
#'     \item{`$or_table`}{One-row tibble for the exposure term:
#'       `term`, `lag_spec`, `estimate` (log scale), `or` (odds ratio for
#'       `"clogit"`, rate ratio for `"conditional_poisson"`) per 1-unit increase
#'       of exposure, `or_lo`, `or_hi`, `p_value`.}
#'     \item{`$data`}{The analysis dataset after lag creation and NA removal:
#'       columns `date`, `outcome_val`, `exposure_val`, `stratum_id`, and
#'       any covariates.}
#'     \item{`$diagnostics`}{List: `n_obs`, `n_cases` (number of days with at
#'       least one case, not the number of cases), `n_strata`, `disp_ratio`
#'       (Pearson dispersion, for `"conditional_poisson"`, whichever the
#'       `family`), `method`, `family`.}
#'     \item{`$meta`}{List of analysis parameters: `outcome_col`,
#'       `exposure_col`, `covariates`, `stratum`, `lag`, `method`,
#'       `family`, `alpha`, `call_time`.}
#'   }
#'
#' @references
#' Maclure, M. (1991). The case-crossover design: a method for studying
#' transient effects on the risk of acute events. *American Journal of
#' Epidemiology*, 133(2), 144-153. \doi{10.1093/oxfordjournals.aje.a115853}
#'
#' Levy, D., Lumley, T., Sheppard, L., Kaufman, J., & Checkoway, H. (2001).
#' Referent selection in case-crossover analyses of acute health effects of
#' air pollution. *Epidemiology*, 12(2), 186-192.
#' \doi{10.1097/00001648-200103000-00010}
#'
#' Whitaker, H.J., Farrington, C.P., Spiessens, B., & Musonda, P. (2006).
#' Tutorial in biostatistics: the self-controlled case series method.
#' *Statistics in Medicine*, 25(10), 1768-1797. \doi{10.1002/sim.2302}
#'
#' Armstrong, B.G., Gasparrini, A., & Tobias, A. (2014). Conditional
#' Poisson models: a flexible alternative to conditional logistic case
#' crossover analysis. *BMC Medical Research Methodology*, 14, 122.
#' \doi{10.1186/1471-2288-14-122}
#'
#' @examples
#' \dontrun{
#' # Conditional Poisson with lag-0 temperature
#' cc <- sus_mod_casecrossover(
#'   df_daily,
#'   outcome_col  = "n_obitos",
#'   exposure_col = "tair_dry_bulb_c",
#'   stratum      = "month_dow",
#'   lag          = 0L,
#'   lang         = "pt"
#' )
#' print(cc)
#' tidy(cc)
#'
#' # Moving-average lag 0-6
#' cc_lag06 <- sus_mod_casecrossover(
#'   df_daily,
#'   outcome_col  = "n_obitos",
#'   exposure_col = "tair_dry_bulb_c",
#'   lag          = 0L:6L,
#'   lang         = "en"
#' )
#' }
#'
#' @seealso [sus_mod_dlnm()], [sus_mod_its()], [sus_mod_excess()],
#'   [sus_mod_af()], [sus_climate_aggregate()]
#'
#' @export
#' @importFrom cli cli_h1 cli_alert_info cli_alert_success cli_alert_warning cli_abort
#' @importFrom rlang check_installed .data
#' @importFrom dplyr mutate select arrange filter rename all_of any_of pick
#' @importFrom tidyr drop_na
#' @importFrom tibble tibble
#' @importFrom glue glue
sus_mod_casecrossover <- function(
    data,
    outcome_col  = "n_obitos",
    exposure_col,
    covariates   = NULL,
    stratum      = "month_dow",
    lag          = 0L,
    method       = "conditional_poisson",
    family       = "quasipoisson",
    alpha        = 0.05,
    lang         = "pt",
    verbose      = TRUE
) {
  # 1. Language
  if (!lang %in% c("pt", "en", "es")) {
    cli::cli_alert_warning(.sccl("warn_lang", "pt", lang = lang))
    lang <- "pt"
  }

  if (verbose) cli::cli_h1("climasus4r \u2014 Case-Crossover")

  # 2. Validate method
  if (!method %in% c("conditional_poisson", "clogit"))
    cli::cli_abort(.sccl("err_bad_method", lang))

  if (method == "conditional_poisson" && !family %in% c("quasipoisson", "poisson"))
    cli::cli_abort(.sccl("err_bad_family", lang))

  if (method == "clogit" && !requireNamespace("survival", quietly = TRUE))
    cli::cli_abort(.sccl("err_survival", lang))

  # 3. Extract data frame
  df <- if (inherits(data, "climasus_df")) {
    as.data.frame(data)
  } else if (inherits(data, "data.frame")) {
    data
  } else {
    cli::cli_abort("'data' must be a {.cls climasus_df} or a {.cls data.frame}.")
  }

  if (verbose) cli::cli_alert_info(.sccl("step_validate", lang))

  # 4. Check required columns
  if (!"date" %in% names(df))
    cli::cli_abort(.sccl("err_no_date", lang))

  if (missing(outcome_col)) outcome_col <- .resolve_outcome_col(df, outcome_col, verbose)
  if (!outcome_col %in% names(df)) {
    avail <- paste(names(df), collapse = ", ")
    cli::cli_abort(.sccl("err_no_outcome", lang,
                         outcome_col = outcome_col, avail = avail))
  }

  if (missing(exposure_col) || !exposure_col %in% names(df)) {
    avail <- paste(names(df), collapse = ", ")
    cli::cli_abort(.sccl("err_no_exposure", lang,
                         exposure_col = if (missing(exposure_col)) "(missing)" else exposure_col,
                         avail = avail))
  }

  if (!stratum %in% .scc_strata && !stratum %in% names(df))
    cli::cli_abort(.sccl("err_bad_stratum", lang, stratum = stratum))

  if (!is.null(covariates)) {
    bad_cov <- setdiff(covariates, names(df))
    if (length(bad_cov) > 0L)
      cli::cli_abort("Covariates not found in data: {.val {bad_cov}}.")
  }

  lag <- sort(unique(as.integer(lag)), na.last = TRUE)
  if (length(lag) == 0L || anyNA(lag) || lag[[1L]] < 0L)
    cli::cli_abort(.sccl("err_bad_lag", lang))
  # Several municipalities: each one is compared with itself in the same month
  place <- NULL
  if (anyDuplicated(df$date)) {
    place <- intersect(c("code_muni", resolve_geo_col(names(df), NULL)), names(df))[1L]
    if (is.na(place) || anyDuplicated(df[c("date", place)])) {
      place <- NULL
      .tag_warn(.chk("many_rows", "why", lang))
    }
  }

  n_gaps <- sum(tapply(as.numeric(as.Date(df$date)), if (is.null(place)) rep(1L, nrow(df)) else df[[place]],
                       function(z) { z <- unique(z[!is.na(z)]); if (length(z)) diff(range(z)) + 1 - length(z) else 0 }),
                na.rm = TRUE)
  if (n_gaps > 0) cli::cli_alert_warning(.sccl("warn_gaps", lang, n = n_gaps))

  if (method == "clogit")
    cli::cli_alert_warning(.sccl("warn_clogit_binary", lang))

  # 5. Build analysis dataset
  df_analysis <- .scc_build_dataset(
    df, outcome_col, exposure_col, covariates, stratum, lag, place
  )

  n_obs    <- nrow(df_analysis)
  n_strata <- length(unique(df_analysis$stratum_id))
  n_cases  <- sum(df_analysis$outcome_val > 0L, na.rm = TRUE)

  if (n_cases == 0L)
    cli::cli_abort(.sccl("err_no_cases", lang, outcome_col = outcome_col))

  # checked here because the fits may return rounding noise instead of failing
  varies <- tapply(df_analysis$exposure_val, df_analysis$stratum_id, function(z) max(z) > min(z))
  if (!any(varies)) cli::cli_abort(.sccl("err_no_estimate", lang))

  if (n_strata < 12L)
    cli::cli_alert_warning(.sccl("warn_few_strata", lang, n_strata = n_strata))

  lags_str <- .scc_lag_label(lag)

  if (verbose)
    cli::cli_alert_info(.sccl("step_data", lang,
                              n_obs = n_obs, lags_str = lags_str,
                              n_strata = n_strata))

  # 6. Fit model
  if (verbose) cli::cli_alert_info(.sccl("step_fit", lang, method = method))

  model <- if (!is.null(place) && method == "conditional_poisson") {
    .scc_fit_conditional(df_analysis, covariates, family)
  } else {
    .scc_fit(df_analysis, covariates, method, family)
  }

  # 7. Extract OR table
  z_crit  <- stats::qnorm(1 - alpha / 2)
  or_tbl  <- .scc_extract_or(model, method, lag, z_crit)
  if (nrow(or_tbl) == 0L || is.na(or_tbl$estimate) || !is.finite(or_tbl$or_hi))
    cli::cli_abort(.sccl("err_no_estimate", lang))

  # 8. Diagnostics
  # (summary(glm)$dispersion is 1 by definition for "poisson", so it is computed)
  disp_ratio <- if (inherits(model, "climasus_condpois")) {
    round(model$pearson_dispersion, 3)
  } else if (method == "conditional_poisson") {
    round(sum(stats::residuals(model, "pearson")^2) / stats::df.residual(model), 3)
  } else {
    NA_real_
  }

  diagnostics <- list(
    n_obs      = n_obs,
    n_cases    = n_cases,
    n_strata   = n_strata,
    disp_ratio = disp_ratio,
    method     = method,
    family     = if (method == "conditional_poisson") family else "binomial"
  )

  # 9. Report
  if (verbose && nrow(or_tbl) > 0L) {
    r <- or_tbl[1L, ]
    cli::cli_alert_success(
      .sccl("done", lang, meas = if (method == "clogit") "OR" else "RR",
            or    = round(r$or, 3),
            or_lo = round(r$or_lo, 3),
            or_hi = round(r$or_hi, 3),
            pval  = signif(r$p_value, 3))
    )
  }

  # 10. Return
  structure(
    list(
      model       = model,
      or_table    = or_tbl,
      data        = df_analysis,
      diagnostics = diagnostics,
      meta        = list(
        outcome_col  = outcome_col,
        exposure_col = exposure_col,
        covariates   = covariates,
        stratum      = stratum,
        lag          = lag,
        method       = method,
        family       = family,
        alpha        = alpha,
        call_time    = Sys.time()
      )
    ),
    class = c("climasus_casecrossover", "list")
  )
}


# =============================================================================
# INTERNAL HELPERS
# =============================================================================

.scc_strata <- c("month_dow", "month", "week")

#' @keywords internal
#' @noRd
.scc_build_dataset <- function(df, outcome_col, exposure_col, covariates,
                                stratum, lag, place = NULL) {
  # Include the custom stratum column when it is not a keyword
  extra_cols <- c(
    place,
    covariates %||% character(0),
    if (!stratum %in% .scc_strata) stratum else character(0)
  )

  df <- df |>
    dplyr::select(
      date,
      outcome_val  = dplyr::all_of(outcome_col),
      exposure_raw = dplyr::all_of(exposure_col),
      dplyr::any_of(extra_cols)
    ) |>
    dplyr::arrange(date) |>
    dplyr::mutate(
      date         = as.Date(date),
      outcome_val  = as.numeric(outcome_val),
      exposure_raw = as.numeric(exposure_raw)
    )

  # Lag creation, by calendar date: a missing day must not shift the others
  x   <- df$exposure_raw
  key <- function(k) paste(if (is.null(place)) "" else df[[place]], as.numeric(df$date) - k)
  make_lag_vec <- function(v, k) v[match(key(k), key(0))]

  if (length(lag) == 1L) {
    df$exposure_val <- make_lag_vec(x, lag)
  } else {
    lag_mat <- matrix(NA_real_, nrow = nrow(df), ncol = length(lag))
    for (i in seq_along(lag))
      lag_mat[, i] <- make_lag_vec(x, lag[[i]])
    df$exposure_val <- rowMeans(lag_mat, na.rm = FALSE)
  }

  # Stratum definition
  d <- as.Date(df$date)
  df$stratum_id <- if (stratum == "month_dow") {
    format(d, "%Y-%m-%u")
  } else if (stratum == "month") {
    paste(format(d, "%Y"), format(d, "%m"), sep = "-")
  } else if (stratum == "week") {
    paste(format(d, "%G"), sprintf("%02d", as.integer(format(d, "%V"))), sep = "-W")
  } else {
    as.character(df[[stratum]])
  }
  if (!is.null(place))
    df$stratum_id <- ifelse(is.na(df[[place]]) | is.na(df$stratum_id), NA_character_,
                            paste(df[[place]], df$stratum_id))

  # Drop exposure_raw and NAs; keep only needed columns
  keep <- c("date", "outcome_val", "exposure_val", "stratum_id",
            covariates %||% character(0))
  df |>
    dplyr::select(dplyr::all_of(keep)) |>
    tidyr::drop_na()
}

#' @keywords internal
#' @noRd
.scc_fit <- function(df_analysis, covariates, method, family) {
  # The exposure enters last: if it does not vary within the strata (or repeats a
  # covariate), it is the term R drops, instead of a stratum
  terms <- paste(c(covariates, "exposure_val"), collapse = " + ")

  if (method == "conditional_poisson") {
    glm_family <- if (family == "poisson") stats::poisson() else stats::quasipoisson()
    # Strata without cases carry no information, but their days would count as
    # degrees of freedom and make the intervals too narrow
    total <- rowsum(df_analysis$outcome_val, df_analysis$stratum_id)[, 1L]
    df_analysis <- df_analysis[df_analysis$stratum_id %in% names(total)[total > 0], ]
    fml <- stats::as.formula(
      paste("outcome_val ~", if (sum(total > 0) > 1L) "factor(stratum_id) +", terms)
    )
    tryCatch(
      stats::glm(fml, data = df_analysis, family = glm_family),
      error = function(e)
        cli::cli_abort("GLM fitting failed: {conditionMessage(e)}")
    )
  } else {
    # clogit -- binary outcome
    df_analysis$is_case <- as.integer(df_analysis$outcome_val > 0L)
    # clogit() looks these up here, and fails when survival is not attached
    coxph  <- survival::coxph
    Surv   <- survival::Surv
    strata <- survival::strata
    fml <- stats::as.formula(paste("is_case ~", terms, "+ strata(stratum_id)"))
    tryCatch(
      # exact: a stratum has many case days, and "efron" shrinks the estimate
      survival::clogit(fml, data = df_analysis, method = "exact"),
      error = function(e)
        cli::cli_abort("clogit fitting failed: {conditionMessage(e)}")
    )
  }
}

#' Conditional Poisson with many strata
#'
#' Same estimates as a Poisson model with one term per stratum, without
#' estimating those terms (142 municipalities x 132 months would be 18,744
#' coefficients). Strata without cases carry no information and are dropped.
#' Armstrong et al. (2014), BMC Med Res Methodol 14:122.
#' @keywords internal
#' @noRd
.scc_fit_conditional <- function(d, covariates, family) {
  total <- rowsum(d$outcome_val, d$stratum_id)[, 1L]
  d <- d[d$stratum_id %in% names(total)[total > 0], ]
  s <- match(d$stratum_id, unique(d$stratum_id))
  y <- d$outcome_val
  n <- rowsum(y, s)[, 1L]
  vars <- c("exposure_val", covariates)
  if (!all(vapply(d[vars], is.numeric, logical(1L)))) cli::cli_abort("With several municipalities, {.arg covariates} must be numeric.")
  x <- scale(as.matrix(d[vars]), scale = FALSE)
  beta <- rep(0, ncol(x))
  for (i in seq_len(50L)) {
    eta  <- drop(x %*% beta)
    w    <- exp(eta - stats::ave(eta, s, FUN = max))
    p    <- w / rowsum(w, s)[s, 1L]
    mu   <- n[s] * p
    xbar <- rowsum(p * x, s)
    info <- crossprod(x, mu * x) - crossprod(xbar, n * xbar)
    step <- tryCatch(drop(solve(info, crossprod(x, y - mu))), error = function(e) {
      cli::cli_abort("The exposure does not vary within the strata: nothing to compare.")
    })
    beta <- beta + step
    if (max(abs(step)) < 1e-9) break
  }
  if (i == 50L) .tag_warn("sus_mod_casecrossover(): no convergence")
  df_res <- length(y) - length(n) - length(beta)
  pearson <- sum((y - mu)^2 / mu) / df_res
  phi <- if (identical(family, "poisson")) 1 else pearson
  se  <- sqrt(diag(solve(info)) * phi)
  t   <- beta / se
  pv  <- if (identical(family, "poisson")) 2 * stats::pnorm(-abs(t)) else 2 * stats::pt(-abs(t), df_res)
  coefs <- cbind(Estimate = beta, `Std. Error` = se, `t value` = t, `Pr(>|t|)` = pv)
  rownames(coefs) <- vars
  structure(list(coefficients = coefs, dispersion = phi, pearson_dispersion = pearson, df.residual = df_res,
                 n_strata_with_cases = length(n), n_events = sum(y)), class = "climasus_condpois")
}

.scc_lag_label <- function(lag) {
  if (length(lag) > 1L && all(diff(lag) == 1L)) paste0(min(lag), "-", max(lag))
  else paste(lag, collapse = ",")
}

#' @keywords internal
#' @noRd
.scc_extract_or <- function(model, method, lag, z_crit) {
  lag_spec <- .scc_lag_label(lag)

  if (method == "conditional_poisson") {
    sm      <- if (inherits(model, "climasus_condpois")) model$coefficients else summary(model)$coefficients
    p_col   <- if ("Pr(>|t|)" %in% colnames(sm)) "Pr(>|t|)" else "Pr(>|z|)"
    if (!"exposure_val" %in% rownames(sm)) return(tibble::tibble())
    est     <- sm["exposure_val", "Estimate"]
    se      <- sm["exposure_val", "Std. Error"]
    p_val   <- sm["exposure_val", p_col]
  } else {
    sm      <- summary(model)$coefficients
    if (!"exposure_val" %in% rownames(sm)) return(tibble::tibble())
    est     <- sm["exposure_val", "coef"]
    se      <- sm["exposure_val", "se(coef)"]
    p_val   <- sm["exposure_val", "Pr(>|z|)"]
  }

  tibble::tibble(
    term     = "exposure_val",
    lag_spec = lag_spec,
    estimate = est,
    or       = exp(est),
    or_lo    = exp(est - z_crit * se),
    or_hi    = exp(est + z_crit * se),
    p_value  = p_val
  )
}


# =============================================================================
# S3 METHODS
# =============================================================================

#' Print a climasus_casecrossover object
#'
#' @param x A `climasus_casecrossover` object from `sus_mod_casecrossover()`.
#' @param ... Unused.
#' @return `x` invisibly.
#' @export
print.climasus_casecrossover <- function(x, ...) {
  m  <- x$meta
  dg <- x$diagnostics
  tt <- x$or_table

  cli::cli_h2("climasus_casecrossover")
  cli::cli_text("{.strong Method}    : {m$method} ({dg$family})")
  cli::cli_text("{.strong Outcome}   : {m$outcome_col}")
  cli::cli_text("{.strong Exposure}  : {m$exposure_col}")
  cli::cli_text("{.strong Lag}       : {paste(m$lag, collapse = ', ')}")
  cli::cli_text("{.strong Stratum}   : {m$stratum}")
  cli::cli_text("{.strong N obs}     : {dg$n_obs} ({dg$n_cases} case days, {dg$n_strata} strata)")
  if (!is.na(dg$disp_ratio))
    cli::cli_text("{.strong Dispersion}: {dg$disp_ratio}")
  cli::cli_rule()

  if (nrow(tt) > 0L) {
    r <- tt[1L, ]
    meas <- if (m$method == "clogit") "OR" else "RR"
    cli::cli_text(
      "{.strong {meas}} = {round(r$or, 4)} [{round(r$or_lo, 4)}, {round(r$or_hi, 4)}]  p = {signif(r$p_value, 3)}"
    )
  } else {
    cli::cli_text("No exposure coefficient extracted.")
  }

  invisible(x)
}

#' Summarise a climasus_casecrossover object
#'
#' @param object A `climasus_casecrossover` object from `sus_mod_casecrossover()`.
#' @param ... Unused.
#' @return `object` invisibly.
#' @export
summary.climasus_casecrossover <- function(object, ...) {
  print(object)
  cat("\n-- OR table --\n")
  print(object$or_table)
  cat("\n-- Model summary --\n")
  print(summary(object$model))
  invisible(object)
}

#' Tidy a climasus_casecrossover object
#'
#' Returns the OR table as a tibble, with analysis metadata columns prepended.
#' Suitable for row-binding across multiple analyses with [dplyr::bind_rows()].
#'
#' @param x A `climasus_casecrossover` object from `sus_mod_casecrossover()`.
#' @param ... Unused.
#' @return A tibble with one row per exposure term.
#' @export
#' @importFrom generics tidy
tidy.climasus_casecrossover <- function(x, ...) {
  m <- x$meta
  dg <- x$diagnostics
  dplyr::bind_cols(
    tibble::tibble(
      outcome_col  = m$outcome_col,
      exposure_col = m$exposure_col,
      method       = m$method,
      stratum      = m$stratum,
      n_obs        = dg$n_obs,
      n_cases      = dg$n_cases,
      n_strata     = dg$n_strata
    ),
    x$or_table
  )
}
