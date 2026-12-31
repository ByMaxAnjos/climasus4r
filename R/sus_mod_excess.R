# =============================================================================
# sus_mod_excess.R
# Excess Mortality / Morbidity Estimation for Climate-Health Time Series
#
# Theory:
#   Spline baseline : Serfling (1963); Viboud et al. (2004, PNAS);
#                     Gasparrini et al. (2017, Nat Commun)
#   Serfling model  : Serfling (1963, Public Health Reports)
#   DLNM counterfact: Gasparrini & Armstrong (2013, Epidemiology)
# Input : climasus_dlnm (from sus_mod_dlnm()) OR climasus_df / data.frame
#         with date and outcome count columns
# Output: climasus_excess object with daily excess series, CI, period summaries
#
# Methods:
#   "from_dlnm"  - Counterfactual baseline from a fitted DLNM: removes
#                   cumulative RR from fitted values to recover the expected
#                   counts at the reference exposure level.
#   "spline"     - Quasi-Poisson GLM fitted on the control period: calendar
#                   spline inside it, seasonal spline + trend outside.
#   "serfling"   - Serfling periodic regression (time trend + harmonic terms)
#                   fit on reference season, predicts epidemic/heat-wave excess.
# =============================================================================

# -- NSE variable declarations ------------------------------------------------
utils::globalVariables(c(
  "date", "observed", "expected", "excess",
  "expected_lo", "expected_hi", "excess_lo", "excess_hi",
  "z_score", "is_excess", "cum_excess",
  "year", "month_num", "season",
  "t_num", "sin1", "cos1", "sin2", "cos2"
))

# -- Local i18n ---------------------------------------------------------------
.exc_labels <- list(
  step_validate = list(
    pt = "Validando entradas...",
    en = "Validating inputs...",
    es = "Validando entradas..."
  ),
  step_baseline = list(
    pt = "Estimando baseline ({method}) com {n_ctrl} dias de controle...",
    en = "Estimating baseline ({method}) using {n_ctrl} control days...",
    es = "Estimando linea base ({method}) con {n_ctrl} dias de control..."
  ),
  step_excess = list(
    pt = "Calculando excesso para {n_study} dias em estudo...",
    en = "Computing excess for {n_study} study days...",
    es = "Calculando exceso para {n_study} dias en estudio..."
  ),
  done = list(
    pt = "Concluido. Excesso total: {exc} [{exc_lo}, {exc_hi}] | Pico: {pk} em {pk_date}",
    en = "Done. Total excess: {exc} [{exc_lo}, {exc_hi}] | Peak: {pk} on {pk_date}",
    es = "Listo. Exceso total: {exc} [{exc_lo}, {exc_hi}] | Pico: {pk} en {pk_date}"
  ),
  err_not_dlnm = list(
    pt = "Para method='from_dlnm', {.arg data} deve ser um {.cls climasus_dlnm}.",
    en = "For method='from_dlnm', {.arg data} must be a {.cls climasus_dlnm}.",
    es = "Para method='from_dlnm', {.arg data} debe ser un {.cls climasus_dlnm}."
  ),
  err_no_date = list(
    pt = "Coluna de data {.val {date_col}} nao encontrada.",
    en = "Date column {.val {date_col}} not found.",
    es = "Columna de fecha {.val {date_col}} no encontrada."
  ),
  err_no_outcome = list(
    pt = "Coluna de desfecho {.val {outcome_col}} nao encontrada. Disponivel: {.val {avail}}.",
    en = "Outcome column {.val {outcome_col}} not found. Available: {.val {avail}}.",
    es = "Columna de resultado {.val {outcome_col}} no encontrada. Disponibles: {.val {avail}}."
  ),
  err_no_control = list(
    pt = "Nenhum dado no periodo de controle. Verifique {.arg control_period}.",
    en = "No data in control period. Check {.arg control_period}.",
    es = "Sin datos en el periodo de control. Verifique {.arg control_period}."
  ),
  err_bad_method = list(
    pt = "{.arg method} deve ser um de: 'from_dlnm', 'spline', 'serfling'.",
    en = "{.arg method} must be one of: 'from_dlnm', 'spline', 'serfling'.",
    es = "{.arg method} debe ser uno de: 'from_dlnm', 'spline', 'serfling'."
  ),
  err_short_series = list(
    pt = "Serie muito curta ({n} dias) para estimar baseline com {dof_per_year} gl/ano.",
    en = "Series too short ({n} days) to estimate baseline with {dof_per_year} df/year.",
    es = "Serie muy corta ({n} dias) para estimar la linea base con {dof_per_year} gl/ano."
  ),
  err_one_year = list(
    pt = "Para estimar dias fora do periodo de controle e preciso pelo menos um ano completo de controle, para conhecer a sazonalidade.",
    en = "Predicting days outside the control period needs at least one full control year, to know the seasonality.",
    es = "Para estimar dias fuera del periodo de control se necesita al menos un ano completo de control, para conocer la estacionalidad."
  ),
  warn_two_years = list(
    pt = "Controle com menos de dois anos: tendencia e sazonalidade nao podem ser separadas. Interprete o excesso com cautela.",
    en = "Less than two control years: trend and seasonality cannot be told apart. Interpret the excess with caution.",
    es = "Control con menos de dos anos: tendencia y estacionalidad no se pueden separar. Interprete el exceso con cautela."
  ),
  info_summed = list(
    pt = "Varias linhas por data: contagens somadas por dia.",
    en = "Several rows per date: counts were added up by day.",
    es = "Varias filas por fecha: conteos sumados por dia."
  ),
  warn_no_dlnm = list(
    pt = "Pacote {.pkg dlnm} necessario para method='from_dlnm'. Usando 'spline' como alternativa.",
    en = "Package {.pkg dlnm} required for method='from_dlnm'. Falling back to 'spline'.",
    es = "Paquete {.pkg dlnm} necesario para method='from_dlnm'. Usando 'spline' como alternativa."
  ),
  warn_lang = list(
    pt = "Idioma {.val {lang}} nao suportado. Usando {.val pt}.",
    en = "Unsupported language {.val {lang}}. Using {.val pt}.",
    es = "Idioma {.val {lang}} no soportado. Usando {.val pt}."
  )
)

#' @keywords internal
#' @noRd
.sexl <- function(key, lang, ...) {
  entry <- .exc_labels[[key]]
  if (is.null(entry)) return(key)
  msg <- entry[[lang]] %||% entry[["pt"]]
  # Plain substitution: glue() cannot parse messages that carry cli markup ({.val ...})
  args <- list(...)
  for (nm in names(args))
    msg <- gsub(paste0("{", nm, "}"), as.character(args[[nm]]), msg, fixed = TRUE)
  msg
}


# -- Exported function --------------------------------------------------------

#' Excess Mortality and Morbidity from Climate-Health Time Series
#'
#' Estimates excess counts (observed minus expected baseline) for daily health
#' outcome series in the context of climate-health research. Supports three
#' baseline methods: counterfactual extraction from a fitted DLNM
#' (`"from_dlnm"`), quasi-Poisson GLM with natural splines (`"spline"`), and
#' Serfling sinusoidal regression (`"serfling"`). Confidence intervals are
#' derived from the baseline model's prediction standard errors. A z-score
#' flag identifies statistically significant excess events.
#'
#' @section Statistical framework:
#'
#' **`"spline"` and `"serfling"` methods**: A quasi-Poisson GLM is fitted on
#' the `control_period`:
#'
#' \deqn{\log(\mu_t) = \alpha + f(t)}
#'
#' where \eqn{f(t)} depends on the method. With `"spline"`, it is a natural spline
#' over calendar date when the study days are inside the control period; when they
#' are outside, which is the usual case, it is a periodic spline of the day of the
#' year plus a linear trend (the trend needs two control years), because a
#' calendar spline cannot be extrapolated. With `"serfling"` it is \eqn{\beta_1 t + \beta_2 t^2 +
#' \sum_{k=1}^{H}[\gamma_k \sin(2\pi k t/365.25) + \delta_k \cos(2\pi k t/365.25)]}
#' . Expected counts for the study period are predicted from this model. Days
#' outside the control period need at least one full control year. The quadratic
#' trend of `"serfling"` is unreliable far from the control period.
#'
#' **Intervals.** `expected_lo`/`expected_hi`, for days, periods and the total, are
#' for the expected mean (delta method): they leave out the natural variability of
#' the counts and assume independent residuals. The z-score of each day includes
#' that variability, the overdispersion and the uncertainty of the baseline.
#'
#' **`"from_dlnm"` method**: Given a `climasus_dlnm` object, the counterfactual
#' expected mortality without the climate-exposure effect is:
#'
#' \deqn{\hat\mu_t^{(0)} = \hat\mu_t / \widehat{RR}_t}
#'
#' where \eqn{\hat\mu_t} are fitted values and \eqn{\widehat{RR}_t} is the
#' relative risk of the exposures that occurred on day \eqn{t} and at every lag,
#' against the reference. The excess (observed minus expected) also contains
#' whatever the model does not explain, such as an outbreak, so it is not the
#' burden attributable to the exposure: use [sus_mod_af()] for that. The model is
#' fitted on the study days too, so it absorbs part of any excess.
#'
#' @param data A `climasus_dlnm` object from [sus_mod_dlnm()] (required for
#'   `method = "from_dlnm"`; its `$data_daily` is used), or any `data.frame` /
#'   `climasus_df` / tibble with a date column and a numeric count column. Several
#'   rows per day (e.g. municipalities) are added up. Rows are sorted by date; the code does not check the
#'   pipeline stage, but daily aggregated data (see [sus_data_aggregate()]) is
#'   expected. Other classes error.
#' @param outcome_col Character scalar. Name of the outcome count column
#'   (e.g. `"n_obitos"`). Required for data frames (errors if `NULL` or
#'   absent). For a `climasus_dlnm`, `NULL` (default) uses
#'   `data$meta$outcome_col`.
#' @param date_col Character scalar. Name of the date column in `data`
#'   (coerced with `as.Date()`). Default `"date"`. Ignored for
#'   `climasus_dlnm` (always `"date"`).
#' @param control_period Length-2 vector of dates `c(from, to)` (inclusive),
#'   `Date` or coercible by `as.Date()` (e.g. `c("2018-01-01", "2019-12-31")`).
#'   Days used to fit the baseline model. `NULL` (default): all days before
#'   `study_period[1]` if `study_period` is given, otherwise the whole series
#'   (baseline is then fitted on the same days it is evaluated on). Errors when
#'   no day falls in the period. The control period is not required to precede
#'   the study period.
#' @param study_period Length-2 vector of dates `c(from, to)` (inclusive),
#'   `Date` or coercible. Days for which expected/excess are reported.
#'   `NULL` (default) uses the full date range of `data`. If `study_period`
#'   starts at the first day of the data and `control_period` is `NULL`, there
#'   are no control days and the call errors.
#' @param method Character scalar or `NULL` (default). Baseline method, one of:
#'   - `"from_dlnm"`: counterfactual from a DLNM fit (`data` must be a
#'     `climasus_dlnm`; falls back to `"spline"` with a warning if \pkg{dlnm}
#'     is missing).
#'   - `"spline"`: quasi-Poisson GLM with splines (see above).
#'   - `"serfling"`: Serfling harmonic regression.
#'
#'   `NULL` picks `"from_dlnm"` for a `climasus_dlnm` and `"spline"` for a data
#'   frame. Other values error.
#' @param dof_per_year Positive integer. Spline degrees of freedom per control
#'   year, or of the seasonal curve when the study days are outside the control
#'   period. Default `8L`. Used only by `method = "spline"`.
#' @param harmonics Positive integer. Number of sine/cosine pairs of the Serfling
#'   model (e.g. `2L` = annual + semi-annual). Default `2L`. Used only by
#'   `method = "serfling"`.
#' @param family Character scalar. GLM family of the baseline model:
#'   `"quasipoisson"` (default) or `"poisson"`. Ignored for
#'   `method = "from_dlnm"`.
#' @param threshold_z Numeric scalar. A day is flagged `is_excess = TRUE` when
#'   its z-score exceeds this value.
#'   Default `1.96` (one-sided ~97.5th percentile of N(0,1)). Independent of
#'   `alpha`.
#' @param by Character scalar or `NULL` (default). Temporal grouping of
#'   `$by_period`: `"year"`, `"month"` (year x month) or `"season"`
#'   (DJF/MAM/JJA/SON; December counts in the summer of the next year). `NULL` skips it. Other values error.
#' @param alpha Numeric scalar in (0, 1). Significance level for the CI of the
#'   expected counts (default `0.05` = 95% CI).
#' @param lang Character scalar: `"pt"` (default), `"en"`, `"es"`. Language of
#'   messages; unsupported values warn and fall back to `"pt"`.
#' @param verbose Logical scalar. If `TRUE` (default) prints progress messages.
#'
#' @return A `climasus_excess` object (named list) with:
#'   \describe{
#'     \item{`$daily`}{Tibble with one row per study day: `date`, `observed`,
#'       `expected`, `expected_lo`, `expected_hi`, `excess`, `excess_lo`,
#'       `excess_hi`, `z_score`, `is_excess`, `cum_excess`.}
#'     \item{`$total`}{One-row tibble: `n_days`, `observed`, `expected` (+
#'       `_lo`/`_hi`), `excess` (+ `_lo`/`_hi`), `excess_pct`,
#'       `n_excess_days`, `peak_excess`, `peak_date`.}
#'     \item{`$by_period`}{Temporal breakdown tibble; `NULL` when `by = NULL`.}
#'     \item{`$model`}{The fitted baseline GLM (`NULL` for
#'       `method = "from_dlnm"`).}
#'     \item{`$meta`}{Named list: `method`, `outcome_col`, `date_col`,
#'       `control_period`, `study_period`, `family`, `dof_per_year`,
#'       `harmonics`, `threshold_z`, `n_obs`, `n_study`, `n_control`,
#'       `call_time`.}
#'   }
#'
#' @examples
#' \dontrun{
#' # From a fitted DLNM
#' exc <- sus_mod_excess(fit_dlnm, method = "from_dlnm", lang = "en")
#'
#' # Standalone spline baseline for a heat wave period
#' exc <- sus_mod_excess(
#'   df_daily,
#'   outcome_col    = "n_obitos",
#'   control_period = c(as.Date("2018-01-01"), as.Date("2021-12-31")),
#'   study_period   = c(as.Date("2022-01-01"), as.Date("2022-12-31")),
#'   method         = "spline",
#'   lang           = "pt"
#' )
#' print(exc)
#' tidy(exc)
#' }
#'
#' @seealso [sus_mod_dlnm()], [sus_mod_af()], [sus_mod_burden()],
#'   [sus_mod_its()], [sus_mod_plot_dlnm()]
#'
#' @export
#' @importFrom cli cli_h1 cli_alert_info cli_alert_success cli_alert_warning cli_abort
#' @importFrom rlang check_installed
#' @importFrom tibble tibble
#' @importFrom dplyr mutate arrange summarise all_of
#' @importFrom purrr map list_rbind
#' @importFrom glue glue
sus_mod_excess <- function(
    data,
    outcome_col    = NULL,
    date_col       = "date",
    control_period = NULL,
    study_period   = NULL,
    method         = NULL,
    dof_per_year   = 8L,
    harmonics      = 2L,
    family         = "quasipoisson",
    threshold_z    = 1.96,
    by             = NULL,
    alpha          = 0.05,
    lang           = "pt",
    verbose        = TRUE
) {
  # 1. Language
  if (!lang %in% c("pt", "en", "es")) {
    cli::cli_alert_warning(.sexl("warn_lang", "pt", lang = lang))
    lang <- "pt"
  }

  if (verbose) cli::cli_h1("climasus4r \u2014 Excess Mortality / Morbidity")

  # 2. Detect input type and default method
  is_dlnm  <- inherits(data, "climasus_dlnm")
  is_df    <- inherits(data, "data.frame")

  if (!is_dlnm && !is_df)
    cli::cli_abort("'data' must be a {.cls climasus_dlnm} or a {.cls data.frame}.")

  if (is.null(method)) method <- if (is_dlnm) "from_dlnm" else "spline"

  if (!method %in% c("from_dlnm", "spline", "serfling"))
    cli::cli_abort(.sexl("err_bad_method", lang))

  if (method == "from_dlnm" && !is_dlnm)
    cli::cli_abort(.sexl("err_not_dlnm", lang))

  if (method == "from_dlnm" && !requireNamespace("dlnm", quietly = TRUE)) {
    cli::cli_alert_warning(.sexl("warn_no_dlnm", lang))
    method <- "spline"
  }

  if (!is.null(by) && !by %in% c("year", "month", "season"))
    cli::cli_abort("`by` must be NULL, 'year', 'month', or 'season'.")

  if (!family %in% c("quasipoisson", "poisson"))
    cli::cli_abort("{.arg family} must be 'quasipoisson' or 'poisson'.")

  if (verbose) cli::cli_alert_info(.sexl("step_validate", lang))

  # 3. Extract time series -------------------------------------------------------
  if (is_dlnm) {
    df_ts       <- data$data_daily
    outcome_col <- outcome_col %||% data$meta$outcome_col
    date_col    <- "date"

    # outcome column in data_daily is "y"
    if ("y" %in% names(df_ts) && !outcome_col %in% names(df_ts))
      outcome_col_ts <- "y"
    else
      outcome_col_ts <- outcome_col
  } else {
    df_ts          <- data
    outcome_col_ts <- outcome_col
  }

  if (!date_col %in% names(df_ts))
    cli::cli_abort(.sexl("err_no_date", lang, date_col = date_col))

  if (is.null(outcome_col_ts) || !outcome_col_ts %in% names(df_ts)) {
    avail <- paste(names(df_ts), collapse = ", ")
    cli::cli_abort(.sexl("err_no_outcome", lang,
                         outcome_col = outcome_col_ts %||% "NULL",
                         avail = avail))
  }

  df_ts <- df_ts |>
    dplyr::rename(date = dplyr::all_of(date_col)) |>
    dplyr::mutate(
      date     = as.Date(date),
      observed = as.numeric(.data[[outcome_col_ts]])
    ) |>
    dplyr::arrange(date)

  # the models need one row per day; a day with no value at all stays missing
  if (anyDuplicated(df_ts$date)) {
    cli::cli_alert_info(.sexl("info_summed", lang))
    df_ts <- tibble::as_tibble(as.data.frame(df_ts)[c("date", "observed")]) |>
      dplyr::summarise(
        observed = if (all(is.na(observed))) NA_real_ else sum(observed, na.rm = TRUE),
        .by = date
      )
  }

  # 4. Define control and study masks --------------------------------------------
  all_dates <- df_ts$date
  date_min  <- min(all_dates, na.rm = TRUE)
  date_max  <- max(all_dates, na.rm = TRUE)

  if (!is.null(control_period)) {
    ctrl_from <- as.Date(control_period[[1L]])
    ctrl_to   <- as.Date(control_period[[2L]])
  } else if (!is.null(study_period)) {
    ctrl_from <- date_min
    ctrl_to   <- as.Date(study_period[[1L]]) - 1L
  } else {
    ctrl_from <- date_min
    ctrl_to   <- date_max
  }

  if (!is.null(study_period)) {
    stdy_from <- as.Date(study_period[[1L]])
    stdy_to   <- as.Date(study_period[[2L]])
  } else {
    stdy_from <- date_min
    stdy_to   <- date_max
  }

  ctrl_mask <- df_ts$date >= ctrl_from & df_ts$date <= ctrl_to
  stdy_mask <- df_ts$date >= stdy_from & df_ts$date <= stdy_to

  n_ctrl  <- sum(ctrl_mask)
  n_study <- sum(stdy_mask)

  if (n_study == 0L) cli::cli_abort("No data in {.arg study_period}.")
  if (n_ctrl == 0L)
    cli::cli_abort(.sexl("err_no_control", lang))

  # 5. Baseline estimation -------------------------------------------------------
  if (method == "from_dlnm") {
    base <- .sex_baseline_dlnm(data, stdy_mask)
  } else {
    if (verbose)
      cli::cli_alert_info(.sexl("step_baseline", lang,
                                method = method, n_ctrl = n_ctrl))
    base <- .sex_baseline_glm(df_ts, ctrl_mask, stdy_mask, method, dof_per_year,
                              harmonics, family, lang)
  }

  # 6. Compute excess series -----------------------------------------------------
  if (verbose)
    cli::cli_alert_info(.sexl("step_excess", lang, n_study = n_study))

  z_crit <- stats::qnorm(1 - alpha / 2)

  daily_tbl <- df_ts |>
    dplyr::filter(stdy_mask) |>
    dplyr::mutate(
      expected    = base$expected,
      expected_lo = base$expected * exp(-z_crit * base$se_log),
      expected_hi = base$expected * exp(z_crit * base$se_log),
      excess      = observed - expected,
      excess_lo   = observed - expected_hi,
      excess_hi   = observed - expected_lo,
      z_score     = dplyr::if_else(
        expected > 0,
        # daily noise, with overdispersion, plus the uncertainty of the baseline
        (observed - expected) /
          sqrt(base$dispersion * expected + (expected * base$se_log)^2),
        NA_real_
      ),
      is_excess   = !is.na(z_score) & z_score > threshold_z
    ) |>
    dplyr::mutate(
      cum_excess = cumsum(dplyr::coalesce(excess, 0))
    ) |>
    dplyr::select(
      date, observed, expected, expected_lo, expected_hi,
      excess, excess_lo, excess_hi,
      z_score, is_excess, cum_excess
    )

  # 7. Total summary -------------------------------------------------------------
  # days without an observed count say nothing about the excess
  counted    <- !is.na(daily_tbl$observed)
  if (!any(counted)) cli::cli_abort("No observed count in {.arg study_period}.")
  obs_tot    <- sum(daily_tbl$observed[counted])
  sums       <- .sex_sum(base, counted, alpha)
  exp_tot    <- sums[["expected"]]
  exp_lo_tot <- sums[["lo"]]
  exp_hi_tot <- sums[["hi"]]
  exc_tot    <- obs_tot - exp_tot
  exc_lo     <- obs_tot - exp_hi_tot
  exc_hi     <- obs_tot - exp_lo_tot
  exc_pct    <- if (exp_tot > 0) round(exc_tot / exp_tot * 100, 2) else NA_real_
  n_events   <- sum(daily_tbl$is_excess, na.rm = TRUE)
  peak_idx   <- which.max(daily_tbl$excess)
  peak_exc   <- round(daily_tbl$excess[[peak_idx]])
  peak_date  <- daily_tbl$date[[peak_idx]]

  total_tbl <- tibble::tibble(
    n_days      = n_study,
    observed    = obs_tot,
    expected    = round(exp_tot,    1),
    expected_lo = round(exp_lo_tot, 1),
    expected_hi = round(exp_hi_tot, 1),
    excess      = round(exc_tot,    1),
    excess_lo   = round(exc_lo,     1),
    excess_hi   = round(exc_hi,     1),
    excess_pct  = exc_pct,
    n_excess_days = n_events,
    peak_excess   = peak_exc,
    peak_date     = peak_date
  )

  # 8. Temporal breakdown --------------------------------------------------------
  by_period <- NULL
  if (!is.null(by)) {
    by_period <- .sex_by_period(daily_tbl, by, base, alpha)
  }

  # 9. Done message --------------------------------------------------------------
  if (verbose) {
    cli::cli_alert_success(
      .sexl("done", lang,
            exc    = round(exc_tot),
            exc_lo = round(exc_lo),
            exc_hi = round(exc_hi),
            pk     = peak_exc,
            pk_date = format(peak_date, "%Y-%m-%d"))
    )
  }

  # 10. Return -------------------------------------------------------------------
  structure(
    list(
      daily     = daily_tbl,
      total     = total_tbl,
      by_period = by_period,
      model     = base$model,
      meta      = list(
        method         = method,
        outcome_col    = outcome_col %||% outcome_col_ts,
        date_col       = date_col,
        control_period = c(ctrl_from, ctrl_to),
        study_period   = c(stdy_from, stdy_to),
        family         = if (method == "from_dlnm") "from_dlnm" else family,
        dof_per_year   = dof_per_year,
        harmonics      = harmonics,
        threshold_z    = threshold_z,
        n_obs          = nrow(df_ts),
        n_study        = n_study,
        n_control      = n_ctrl,
        call_time      = Sys.time()
      )
    ),
    class = c("climasus_excess", "list")
  )
}


# =============================================================================
# INTERNAL HELPERS — baseline methods
# =============================================================================

# Expected counts and the pieces of their variance. `x` is the design matrix of
# the study days, so any sum of days gets its own delta-method interval.
#' @noRd
.sex_expected <- function(model, x) {
  beta <- stats::coef(model)
  use  <- names(beta)[!is.na(beta)]
  v    <- stats::vcov(model)[use, use, drop = FALSE]
  x    <- x[, use, drop = FALSE]
  eta  <- drop(x %*% beta[use])
  if (!is.null(model$offset)) cli::cli_abort("Models with an offset are not supported.")
  list(expected = unname(exp(eta)), x = x, vcov = v, model = model,
       se_log = unname(sqrt(pmax(rowSums((x %*% v) * x), 0))),
       dispersion = summary(model)$dispersion)
}

# Expected total of some days and its interval, on the log scale
#' @noRd
.sex_sum <- function(base, days, alpha) {
  total <- sum(base$expected[days])
  g  <- colSums(base$expected[days] * base$x[days, , drop = FALSE])
  se <- sqrt(max(drop(g %*% base$vcov %*% g), 0))
  half <- stats::qnorm(1 - alpha / 2) * se / total
  c(expected = total, lo = total * exp(-half), hi = total * exp(half))
}

# Periodic cubic B-spline of the day of the year: the 31st of December joins the
# 1st of January
#' @noRd
.sex_season_basis <- function(dates, df) {
  day <- (as.POSIXlt(dates)$yday + 0.5) / 366
  b <- splines::splineDesign(seq(-3, df + 3) / df, day, ord = 4L, outer.ok = TRUE)
  b[, 1:3] <- b[, 1:3] + b[, df + 1:3]
  b <- b[, seq_len(df), drop = FALSE]
  # the columns add up to 1: one is left out because the model has an intercept
  colnames(b) <- paste0("season", seq_len(df))
  b[, -1L, drop = FALSE]
}

#' Baseline fitted on the control days, for `"spline"` and `"serfling"`
#'
#' A calendar spline has no meaning beyond the days it was fitted on (it goes on
#' as a straight line), so study days outside the control range are predicted
#' from season and trend instead.
#'
#' @keywords internal
#' @noRd
.sex_baseline_glm <- function(df_ts, ctrl_mask, stdy_mask, method, dof_per_year,
                              harmonics, family, lang) {
  ctrl  <- df_ts[ctrl_mask, ]
  stdy  <- df_ts[stdy_mask, ]
  start <- min(ctrl$date)
  years <- as.numeric(max(ctrl$date) - start + 1) / 365.25
  outside <- any(stdy$date < start | stdy$date > max(ctrl$date))
  if (outside && years < 0.99) cli::cli_abort(.sexl("err_one_year", lang))
  if (outside && years < 1.99) cli::cli_warn(.sexl("warn_two_years", lang))

  spline_df <- max(dof_per_year, round(dof_per_year * years))
  predictors <- function(dates) {
    t <- as.numeric(dates - start) / 365.25
    if (method == "serfling") {
      out <- data.frame(t = t, t2 = t^2)
      for (k in seq_len(harmonics)) {
        out[[paste0("sin", k)]] <- sin(2 * pi * k * t)
        out[[paste0("cos", k)]] <- cos(2 * pi * k * t)
      }
      out
    } else if (outside) {
      out <- as.data.frame(.sex_season_basis(dates, max(dof_per_year, 4L)))
      if (years >= 1.99) out$t <- t
      out
    } else {
      data.frame(t = t)
    }
  }
  data <- predictors(ctrl$date)
  form <- if (method == "spline" && !outside) {
    stats::as.formula(sprintf("y ~ splines::ns(t, df = %d)", as.integer(spline_df)))
  } else {
    stats::reformulate(names(data), "y")
  }
  n_par <- if (method == "spline" && !outside) spline_df + 1 else ncol(data) + 1
  data$y <- ctrl$observed
  if (sum(!is.na(data$y)) < 2 * n_par) {
    cli::cli_abort(.sexl("err_short_series", lang, n = nrow(ctrl), dof_per_year = dof_per_year))
  }
  model <- tryCatch(
    stats::glm(form, data = data,
               family = if (family == "poisson") stats::poisson() else stats::quasipoisson()),
    error = function(e) cli::cli_abort("Baseline model failed: {conditionMessage(e)}")
  )
  terms <- stats::delete.response(stats::terms(model))
  .sex_expected(model, stats::model.matrix(terms, stats::model.frame(terms, predictors(stdy$date))))
}

#' Counterfactual of a DLNM: the model with every exposure at the reference
#' @keywords internal
#' @noRd
.sex_baseline_dlnm <- function(fit, stdy_mask) {
  model <- fit$model
  nms   <- .dlnm_coef_names(model)
  x     <- stats::model.matrix(model)
  x[, nms] <- x[, nms] - .dlnm_history_matrix(fit$crossbasis, .dlnm_history(fit),
                                              fit$meta$ref_value)
  out <- .sex_expected(model, x[stdy_mask, , drop = FALSE])
  out["model"] <- list(NULL)
  out
}

#' @keywords internal
#' @noRd
.sex_by_period <- function(daily_tbl, by, base, alpha) {
  key  <- .mod_period_key(daily_tbl$date, by)
  rows <- split(seq_len(nrow(daily_tbl)), do.call(paste, key))
  out <- lapply(rows, function(i) {
    ok   <- i[!is.na(daily_tbl$observed[i])]
    obs  <- if (length(ok) > 0) sum(daily_tbl$observed[ok]) else NA_real_
    sums <- if (length(ok) > 0) .sex_sum(base, ok, alpha) else c(expected = NA, lo = NA, hi = NA)
    dplyr::bind_cols(key[i[1L], , drop = FALSE], tibble::tibble(
      n_days     = length(i),
      observed   = obs,
      expected   = round(sums[["expected"]], 1),
      excess     = round(obs - sums[["expected"]], 1),
      excess_lo  = round(obs - sums[["hi"]], 1),
      excess_hi  = round(obs - sums[["lo"]], 1),
      excess_pct = round((obs / sums[["expected"]] - 1) * 100, 2),
      n_excess_days = sum(daily_tbl$is_excess[i], na.rm = TRUE)
    ))
  })
  out <- dplyr::bind_rows(out)
  dplyr::arrange(out, dplyr::across(dplyr::all_of(names(key))))
}


# =============================================================================
# S3 METHODS
# =============================================================================

#' Print a climasus_excess object
#'
#' @param x A `climasus_excess` object from `sus_mod_excess()`.
#' @param ... Unused.
#' @return `x` invisibly.
#' @export
print.climasus_excess <- function(x, ...) {
  m  <- x$meta
  tt <- x$total

  cli::cli_h2("climasus_excess")
  cli::cli_text("{.strong Method}         : {m$method}")
  cli::cli_text("{.strong Outcome}        : {m$outcome_col}")
  cli::cli_text("{.strong Control period} : {format(m$control_period[[1]], '%Y-%m-%d')} to {format(m$control_period[[2]], '%Y-%m-%d')} ({m$n_control} days)")
  cli::cli_text("{.strong Study period}   : {format(m$study_period[[1]],  '%Y-%m-%d')} to {format(m$study_period[[2]],  '%Y-%m-%d')} ({m$n_study} days)")
  cli::cli_rule()

  cli::cli_text(
    "{.strong Observed}  : {tt$observed}"
  )
  cli::cli_text(
    "{.strong Expected}  : {round(tt$expected, 1)} [{round(tt$expected_lo, 1)}, {round(tt$expected_hi, 1)}]"
  )
  cli::cli_text(
    "{.strong Excess}    : {round(tt$excess, 1)} [{round(tt$excess_lo, 1)}, {round(tt$excess_hi, 1)}]"
  )
  cli::cli_text(
    "{.strong Excess %}  : {tt$excess_pct}%"
  )
  cli::cli_text(
    "{.strong Excess days} : {tt$n_excess_days} / {tt$n_days} (z > {m$threshold_z})"
  )
  cli::cli_text(
    "{.strong Peak excess} : {tt$peak_excess} on {format(tt$peak_date, '%Y-%m-%d')}"
  )

  invisible(x)
}

#' Summarise a climasus_excess object
#'
#' @param object A `climasus_excess` object from `sus_mod_excess()`.
#' @param ... Unused.
#' @return `object` invisibly.
#' @export
summary.climasus_excess <- function(object, ...) {
  print(object)
  cat("\n-- Daily excess (first 10 rows) --\n")
  print(utils::head(object$daily, 10L))
  if (!is.null(object$by_period)) {
    cat("\n-- By-period breakdown --\n")
    print(object$by_period)
  }
  if (!is.null(object$model)) {
    cat("\n-- Baseline model --\n")
    print(summary(object$model))
  }
  invisible(object)
}

#' Tidy a climasus_excess object into a one-row summary tibble
#'
#' Returns a one-row tibble summarising the excess result, suitable for
#' combining across multiple analyses with [dplyr::bind_rows()].
#'
#' @param x A `climasus_excess` object from `sus_mod_excess()`.
#' @param ... Unused.
#' @return A one-row tibble.
#' @export
#' @importFrom generics tidy
tidy.climasus_excess <- function(x, ...) {
  m  <- x$meta
  tt <- x$total

  tibble::tibble(
    method          = m$method,
    outcome_col     = m$outcome_col,
    study_from      = m$study_period[[1L]],
    study_to        = m$study_period[[2L]],
    n_study_days    = tt$n_days,
    observed        = tt$observed,
    expected        = round(tt$expected,    1),
    expected_lo     = round(tt$expected_lo, 1),
    expected_hi     = round(tt$expected_hi, 1),
    excess          = round(tt$excess,    1),
    excess_lo       = round(tt$excess_lo, 1),
    excess_hi       = round(tt$excess_hi, 1),
    excess_pct      = tt$excess_pct,
    n_excess_days   = tt$n_excess_days,
    peak_excess     = tt$peak_excess,
    peak_date       = tt$peak_date
  )
}
