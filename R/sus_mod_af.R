# =============================================================================
# sus_mod_af.R
# Attributable Fraction and Attributable Number from a DLNM fit
#
# Theory: Gasparrini & Leone (2014, BMC Med Res Methodol)
# Input : climasus_dlnm object from sus_mod_dlnm()
# Output: climasus_af object with AF/AN + Monte Carlo CI
#
# Methodology:
#   Backward attributable risk (Gasparrini & Leone, 2014): the RR of each day
#   comes from the exposure that occurred at every lag.
#   CI: Monte Carlo simulation drawing nsim coefficient vectors from
#       N(coef_cb, vcov_cb) via MASS::mvrnorm; the log-RR is linear in the
#       coefficients, so all draws are one matrix product. Falls back to
#       delta-method bounds when MASS is unavailable.
# =============================================================================

# -- NSE variable declarations ------------------------------------------------
utils::globalVariables(c(
  "period", "an", "cases", "af",
  "month_num", "season",
  "component", "quantile_label", "threshold_val",
  "quantile_prob", "af_pct", "an_lo", "an_hi", "n", "total"
))

# -- Local i18n ---------------------------------------------------------------
.af_labels <- list(
  step_check = list(
    pt = "Verificando entradas...",
    en = "Checking inputs...",
    es = "Verificando entradas..."
  ),
  step_total = list(
    pt = "Calculando FA total ({nsim} simulacoes MC)...",
    en = "Computing total AF ({nsim} MC simulations)...",
    es = "Calculando FA total ({nsim} simulaciones MC)..."
  ),
  step_components = list(
    pt = "Calculando componentes calor/frio (limiar = {thr})...",
    en = "Computing heat/cold components (threshold = {thr})...",
    es = "Calculando componentes calor/frio (umbral = {thr})..."
  ),
  step_quantiles = list(
    pt = "Calculando FA por faixa de percentil...",
    en = "Computing AF by percentile range...",
    es = "Calculando FA por rango de percentil..."
  ),
  step_period = list(
    pt = "Calculando FA por {by}...",
    en = "Computing AF by {by}...",
    es = "Calculando FA por {by}..."
  ),
  done = list(
    pt = "FA total: {af_pct}% [{lo_pct}%, {hi_pct}%] | NA: {an_val} [{an_lo}, {an_hi}]",
    en = "Total AF: {af_pct}% [{lo_pct}%, {hi_pct}%] | AN: {an_val} [{an_lo}, {an_hi}]",
    es = "FA total: {af_pct}% [{lo_pct}%, {hi_pct}%] | NA: {an_val} [{an_lo}, {an_hi}]"
  ),
  warn_autocorr = list(
    pt = "O modelo tem autocorrelacao residual: os intervalos da FA sao estreitos demais e nao devem ser publicados. Em doencas de surto, trate a FA como exploratoria.",
    en = "The model has residual autocorrelation: the AF intervals are too narrow and should not be published. For epidemic diseases, treat the AF as exploratory.",
    es = "El modelo tiene autocorrelacion residual: los intervalos de la FA son demasiado estrechos y no deben publicarse. En enfermedades epidemicas, trate la FA como exploratoria."
  ),
  warn_mc_fallback = list(
    pt = "Pacote MASS nao encontrado. CI calculado pelo metodo delta (aproximacao normal).",
    en = "MASS not found. CI computed via delta method (normal approximation).",
    es = "Paquete MASS no encontrado. IC calculado por metodo delta (aproximacion normal)."
  ),
  err_not_dlnm = list(
    pt = "{.arg fit} deve ser um {.cls climasus_dlnm} de {.fn sus_mod_dlnm}.",
    en = "{.arg fit} must be a {.cls climasus_dlnm} from {.fn sus_mod_dlnm}.",
    es = "{.arg fit} debe ser un {.cls climasus_dlnm} de {.fn sus_mod_dlnm}."
  ),
  err_no_dlnm_pkg = list(
    pt = "Pacote {.pkg dlnm} necessario. Instale com install.packages('dlnm').",
    en = "Package {.pkg dlnm} required. Install with install.packages('dlnm').",
    es = "Paquete {.pkg dlnm} requerido. Instale con install.packages('dlnm')."
  ),
  err_bad_by = list(
    pt = "{.arg by} deve ser NULL, {.val month}, {.val year} ou {.val season}.",
    en = "{.arg by} must be NULL, {.val month}, {.val year}, or {.val season}.",
    es = "{.arg by} debe ser NULL, {.val month}, {.val year} o {.val season}."
  )
)

.mdafl <- function(key, lang, ...) {
  entry <- .af_labels[[key]]
  if (is.null(entry)) return(key)
  txt <- entry[[lang]] %||% entry[["pt"]]
  if (length(list(...)) > 0L) glue::glue(txt, .envir = list2env(list(...))) else txt
}


# =============================================================================
# EXPORTED FUNCTION
# =============================================================================

#' Attributable Fraction and Number from a DLNM Fit
#'
#' Computes population attributable fractions (AF) and attributable numbers (AN)
#' from a `climasus_dlnm` object returned by [sus_mod_dlnm()]. Decomposes the
#' total burden into heat and cold components, reports AF at user-defined
#' exposure percentile ranges, and optionally breaks the burden down by month,
#' year, or season.
#'
#' @section Methodology:
#' Backward attributable risk (Gasparrini & Leone, 2014). The RR of day \eqn{t}
#' comes from its own exposure history,
#' \eqn{\log RR_t = \sum_{l=0}^{L} [f(x_{t-l}, l) - f(x_0, l)]}, so its cases are
#' attributed to the exposures of the previous \eqn{L} days, computing \eqn{AN_t = n_t \times (1 - 1/RR_t)} for each
#' day. Confidence intervals use Monte Carlo simulation: `nsim` coefficient
#' vectors are drawn from \eqn{N(\hat{\beta}_{cb}, \widehat{V}_{cb})} via
#' `MASS::mvrnorm`, the RR is re-evaluated for each draw, and AF quantiles
#' yield the CI. When \pkg{MASS} is unavailable the function falls back to
#' the delta method (normal approximation). Monte Carlo limits vary slightly
#' between runs: call `set.seed()` to reproduce them.
#'
#' The intervals assume independent residuals and ignore the uncertainty of the
#' reference. When [sus_mod_dlnm()] found residual autocorrelation, common in
#' epidemic diseases, they are too narrow: a warning is given and
#' `meta$residual_autocorr` is `TRUE`. The AF depends on the reference: with the
#' median, it compares with the median day and may be negative; with `"mmt"` it is
#' positive by construction. It covers only the days in the model.
#'
#' For a component (heat, cold, percentile band, `range`), only the exposures in
#' that range count, at any lag; the others are set to the reference. AN is not
#' linear in the exposures, so heat and cold do not add up exactly to the total.
#' "Heat" and "cold" mean above and below the reference, whatever the variable.
#' The AF is a causal quantity only if the model is: with wide intervals or
#' residual autocorrelation it should not be reported.
#'
#' @param fit A `climasus_dlnm` object produced by [sus_mod_dlnm()]. Any other
#'   class errors. Uses `fit$crossbasis`, `fit$model`, `fit$data_daily` and
#'   `fit$meta`.
#' @param threshold Numeric scalar or `NULL`. Exposure value that (a) splits the
#'   heat (>= threshold) and cold (<= threshold) components and (b) is used as
#'   the centring value (`cen`) of `dlnm::crosspred()`, i.e. the RR = 1
#'   reference. `NULL` (default) uses `fit$meta$ref_value` (the reference chosen
#'   in [sus_mod_dlnm()]). Example: `threshold = 24.5`.
#' @param range Numeric vector of length 2, `c(low, high)`, or `NULL`
#'   (default). When given, AF/AN are also computed for the exposures, at any
#'   lag, that lie in `[low, high]` (both ends inclusive); use `-Inf`/`Inf` for
#'   open ends, e.g. `c(30, Inf)` or `c(-Inf, 10)`. Returned in `$custom`.
#'   `NULL` skips it.
#' @param pred_at Numeric vector of probabilities in (0, 1), default
#'   `c(0.75, 0.90, 0.95, 0.99)`. Accepts a scalar (`0.95`) or vector
#'   (`c(0.90, 0.99)`). For each `q`, `$by_quantile` reports the AF of exposures
#'   above the `q`-th quantile (`"hot"`) and of those below the
#'   `(1 - q)`-th quantile (`"cold"`). Quantiles are taken from the observed
#'   lag-0 exposure.
#' @param by Character scalar or `NULL` (default). Temporal grouping of the
#'   `$by_period` table: `"month"` (year x month), `"year"`, or `"season"`
#'   (DJF/MAM/JJA/SON; December counts in the summer of the next year).
#'   `NULL` skips the breakdown. Any other value errors. Period tables are
#'   point estimates only (no CI).
#' @param nsim Integer scalar >= 0. Number of Monte Carlo coefficient draws used
#'   for the CI. Default `1000L`; `200L` for quick runs, `5000L` for
#'   publication. `0` (or the \pkg{MASS} package being absent, with a warning)
#'   switches to delta-method bounds (`meta$ci_method = "delta"`).
#' @param alpha Numeric scalar in (0, 1). Significance level; CI covers
#'   `alpha/2` to `1 - alpha/2` quantiles. Default `0.05` (95% CI); `0.10` gives
#'   a 90% CI.
#' @param lang Character scalar, one of `"pt"` (default), `"en"`, `"es"`.
#'   Language of CLI messages. Invalid values error (`match.arg`).
#' @param verbose Logical scalar. If `TRUE` (default) prints progress messages.
#'
#' @return A `climasus_af` object (named list) with:
#'   \describe{
#'     \item{`$total`}{One-row-per-component tibble (total/heat/cold) with AF,
#'       AN, and CI at level `1 - alpha`.}
#'     \item{`$by_quantile`}{AF/AN at each percentile band in `pred_at`.}
#'     \item{`$by_period`}{Monthly/yearly/seasonal point estimates; `NULL` when
#'       `by = NULL`.}
#'     \item{`$daily`}{Per-day date + exposure + cases + AN + AF for mapping.}
#'     \item{`$custom`}{AF/AN for the custom `range`; `NULL` when not provided.}
#'     \item{`$meta`}{Named list of all parameters used.}
#'   }
#'
#' @references
#' Gasparrini, A., & Leone, M. (2014). Attributable risk from distributed lag
#' models. *BMC Medical Research Methodology*, 14, 55.
#' \doi{10.1186/1471-2288-14-55}
#'
#' @examples
#' \dontrun{
#' fit <- sus_mod_dlnm(df_dl, outcome_col = "n_obitos", lang = "pt")
#'
#' # Total burden with heat/cold split
#' af <- sus_mod_af(fit, lang = "pt")
#' print(af)
#' tidy(af)
#'
#' # Monthly temporal breakdown
#' af_m <- sus_mod_af(fit, by = "month", nsim = 200L, lang = "en")
#' af_m$by_period
#'
#' # Pool across multiple cities
#' dplyr::bind_rows(tidy(af_city1), tidy(af_city2))
#' }
#'
#' @seealso [sus_mod_dlnm()], [sus_mod_plot_dlnm()], [sus_mod_plot_af()],
#'   [sus_mod_burden()]
#'
#' @export
#' @importFrom cli cli_h1 cli_alert_info cli_alert_success cli_alert_warning cli_abort
#' @importFrom tibble tibble
#' @importFrom dplyr mutate summarise arrange across all_of any_of if_else
#' @importFrom purrr map list_rbind
#' @importFrom glue glue
sus_mod_af <- function(
    fit,
    threshold = NULL,
    range     = NULL,
    pred_at   = c(0.75, 0.90, 0.95, 0.99),
    by        = NULL,
    nsim      = 1000L,
    alpha     = 0.05,
    lang      = c("pt", "en", "es"),
    verbose   = TRUE
) {
  lang <- match.arg(lang)

  # -- Package checks ----------------------------------------------------------
  if (!requireNamespace("dlnm", quietly = TRUE))
    cli::cli_abort(.mdafl("err_no_dlnm_pkg", lang))

  if (!is.null(by) && !by %in% c("month", "year", "season"))
    cli::cli_abort(.mdafl("err_bad_by", lang))

  # -- Validate input ----------------------------------------------------------
  if (verbose) cli::cli_h1("climasus4r \u2014 Attributable Fraction (DLNM)")
  if (verbose) cli::cli_alert_info(.mdafl("step_check", lang))

  if (!inherits(fit, "climasus_dlnm"))
    cli::cli_abort(.mdafl("err_not_dlnm", lang))

  if (!is.numeric(nsim) || length(nsim) != 1 || is.na(nsim) || nsim < 0)
    cli::cli_abort("{.arg nsim} must be a single non-negative integer.")
  if (!is.numeric(alpha) || length(alpha) != 1 || is.na(alpha) || alpha <= 0 || alpha >= 1)
    cli::cli_abort("{.arg alpha} must be a number between 0 and 1.")
  if (!is.null(range) && (!is.numeric(range) || length(range) != 2 || anyNA(range) ||
                          range[[1L]] >= range[[2L]]))
    cli::cli_abort("{.arg range} must be {.code c(low, high)} with low < high.")

  # -- Extract model components ------------------------------------------------
  cb      <- fit$crossbasis
  model   <- fit$model
  meta    <- fit$meta
  cen     <- threshold %||% meta$ref_value
  lag0    <- paste0(meta$climate_col, "_lag0")
  df_agg  <- fit$data_daily
  x       <- df_agg[[lag0]]
  cases   <- df_agg$y
  n_cases <- sum(cases, na.rm = TRUE)

  cb_nms  <- .dlnm_coef_names(model)
  coef_cb <- stats::coef(model)[cb_nms]
  vcov_cb <- stats::vcov(model)[cb_nms, cb_nms]
  history <- .dlnm_history(fit)
  if (cen < min(history) || cen > max(history))
    cli::cli_warn("The reference ({round(cen, 2)}) is outside the observed exposures: the AF is an extrapolation.")

  # the intervals assume independent residuals
  autocorr <- isTRUE(fit$diagnostics$has_autocorr)
  if (autocorr) cli::cli_warn(.mdafl("warn_autocorr", lang))

  draws <- NULL
  if (nsim > 0L && requireNamespace("MASS", quietly = TRUE)) {
    draws <- matrix(MASS::mvrnorm(nsim, coef_cb, vcov_cb), nrow = nsim)
  } else if (nsim > 0L) {
    cli::cli_alert_warning(.mdafl("warn_mc_fallback", lang))
  }
  component <- function(range) {
    .saf_component(cb, history, cases, cen, range, coef_cb, vcov_cb, draws, alpha)
  }

  # -- 1. Total AF/AN ----------------------------------------------------------
  if (verbose)
    cli::cli_alert_info(.mdafl("step_total", lang, nsim = nsim))

  tot  <- component(NULL)

  # -- 2. Heat / cold split ----------------------------------------------------
  if (verbose)
    cli::cli_alert_info(
      .mdafl("step_components", lang, thr = round(cen, 2L))
    )

  heat <- component(c(cen, Inf))
  cold <- component(c(-Inf, cen))

  total_tbl <- tibble::tibble(
    component = c("total", "heat", "cold"),
    threshold = c(NA_real_, cen, cen),
    af        = c(tot$af,  heat$af,  cold$af),
    af_lo     = c(tot$lo,  heat$lo,  cold$lo),
    af_hi     = c(tot$hi,  heat$hi,  cold$hi),
    af_pct    = round(c(tot$af,  heat$af,  cold$af)  * 100, 2L),
    af_pct_lo = round(c(tot$lo,  heat$lo,  cold$lo)  * 100, 2L),
    af_pct_hi = round(c(tot$hi,  heat$hi,  cold$hi)  * 100, 2L),
    an        = c(tot$an,  heat$an,  cold$an),
    an_lo     = c(tot$an_lo,  heat$an_lo,  cold$an_lo),
    an_hi     = c(tot$an_hi,  heat$an_hi,  cold$an_hi),
    n_cases   = n_cases
  )

  # -- 3. Percentile-band table ------------------------------------------------
  if (verbose) cli::cli_alert_info(.mdafl("step_quantiles", lang))

  qtl_hot  <- stats::quantile(x, pred_at,     na.rm = TRUE)
  qtl_cold <- stats::quantile(x, 1 - pred_at, na.rm = TRUE)

  by_qtl <- purrr::map(seq_along(pred_at), function(i) {
    q     <- pred_at[[i]]
    qh    <- as.numeric(qtl_hot[[i]])
    qc    <- as.numeric(qtl_cold[[i]])
    hot_c <- component(c(qh, Inf))
    cld_c <- component(c(-Inf, qc))
    tibble::tibble(
      component      = c("hot",  "cold"),
      quantile_prob  = c(q,      1 - q),
      quantile_label = c(
        paste0("Above P", round(q * 100)),
        paste0("Below P", round((1 - q) * 100))
      ),
      threshold_val  = c(round(qh, 3L), round(qc, 3L)),
      af             = c(hot_c$af,    cld_c$af),
      af_lo          = c(hot_c$lo,    cld_c$lo),
      af_hi          = c(hot_c$hi,    cld_c$hi),
      af_pct         = round(c(hot_c$af, cld_c$af) * 100, 2L),
      an             = c(hot_c$an,    cld_c$an),
      an_lo          = c(hot_c$an_lo, cld_c$an_lo),
      an_hi          = c(hot_c$an_hi, cld_c$an_hi)
    )
  }) |> purrr::list_rbind()

  # -- 4. Custom range ---------------------------------------------------------
  custom_tbl <- NULL
  if (!is.null(range)) {
    cust <- component(range)
    custom_tbl <- tibble::tibble(
      range_lo = range[[1L]], range_hi = range[[2L]],
      af    = cust$af, af_lo = cust$lo,    af_hi = cust$hi,
      af_pct = round(cust$af * 100, 2L),
      an    = cust$an, an_lo = cust$an_lo, an_hi = cust$an_hi
    )
  }

  # -- 5. Daily obs-level AN (for mapping / temporal breakdown) ----------------
  an_daily <- tot$daily
  af_daily <- an_daily / cases
  af_daily[cases == 0L] <- NA_real_

  daily_tbl <- tibble::tibble(
    date     = df_agg$date,
    exposure = x,
    cases    = cases,
    an       = an_daily,
    af       = af_daily
  )

  # -- 6. Temporal period breakdown (point estimates only) ----------------------
  period_tbl <- NULL
  if (!is.null(by)) {
    if (verbose)
      cli::cli_alert_info(.mdafl("step_period", lang, by = by))
    period_tbl <- .saf_by_period(daily_tbl, by)
  }

  # -- Verbose summary ---------------------------------------------------------
  if (verbose) {
    cli::cli_alert_success(
      .mdafl("done", lang,
             af_pct = round(tot$af * 100, 2L),
             lo_pct = round(tot$lo * 100, 2L),
             hi_pct = round(tot$hi * 100, 2L),
             an_val = round(tot$an),
             an_lo  = round(tot$an_lo),
             an_hi  = round(tot$an_hi))
    )
  }

  # -- Build result ------------------------------------------------------------
  structure(
    list(
      total       = total_tbl,
      by_quantile = by_qtl,
      by_period   = period_tbl,
      daily       = daily_tbl,
      custom      = custom_tbl,
      meta        = list(
        climate_col = meta$climate_col,
        outcome_col = meta$outcome_col,
        family      = meta$family,
        lag_max     = meta$lag_max,
        ref_value   = meta$ref_value,
        threshold   = cen,
        n_cases     = n_cases,
        n_obs       = nrow(df_agg),
        pred_at     = pred_at,
        nsim        = nsim,
        alpha       = alpha,
        by          = by,
        residual_autocorr = autocorr,
        ci_method   = if (!is.null(draws)) "monte_carlo" else "delta",
        call_time   = Sys.time()
      )
    ),
    class = c("climasus_af", "list")
  )
}


# =============================================================================
# INTERNAL HELPERS
# =============================================================================

# Cross-basis coefficients, not covariates that happen to start with "cb"
#' @noRd
.dlnm_coef_names <- function(model) {
  grep("^cb(v[0-9]+\\.l[0-9]+)?$", names(stats::coef(model)), value = TRUE)
}

#' Exposure history of each modelled day: one column per lag, from 0
#' @keywords internal
#' @noRd
.dlnm_history <- function(fit) {
  lags <- seq(0L, fit$meta$lag_max)
  as.matrix(fit$data_daily[paste0(fit$meta$climate_col, "_lag", lags)])
}

#' Matrix giving the log-RR of each day from its own exposure history
#'
#' `X %*% coef` is the sum over lags of `f(x[t - l], l) - f(cen, l)`, which equals
#' `dlnm::crosspred(at = history)$allfit`. It is linear in the coefficients, so
#' one matrix serves the estimate, its variance and every simulation.
#' Exposures outside `range` are taken as `cen`, i.e. they add no risk.
#'
#' @keywords internal
#' @noRd
.dlnm_history_matrix <- function(cb, history, cen, range = NULL) {
  basis <- function(x, arg) {
    unclass(do.call(dlnm::onebasis, c(list(x = x), attr(cb, arg))))
  }
  # cen goes with the exposures: some bases depend on having several values
  var_basis <- basis(c(as.numeric(history), cen), "argvar")
  lag_basis <- basis(seq(attr(cb, "lag")[1], attr(cb, "lag")[2]), "arglag")
  last <- nrow(var_basis)
  keep <- if (is.null(range)) 1 else history >= range[[1L]] & history <= range[[2L]]
  # same column order as crossbasis(): v1.l1, v1.l2, ..., v2.l1, ...
  do.call(cbind, lapply(seq_len(ncol(var_basis)), function(v) {
    effect <- matrix(var_basis[-last, v] - var_basis[last, v], nrow(history))
    (effect * keep) %*% lag_basis
  }))
}

#' AF, AN and CI attributable to exposures in `range`
#'
#' Backward perspective (Gasparrini & Leone, 2014): the cases of day t are
#' attributed to the exposures of days t, t-1, ..., t-L. CI from the simulated
#' coefficients (`draws`) or, without them, from the delta-method bounds.
#'
#' @keywords internal
#' @noRd
.saf_component <- function(cb, history, cases, cen, range, coef_cb, vcov_cb, draws, alpha) {
  n_cases <- sum(cases, na.rm = TRUE)
  design  <- .dlnm_history_matrix(cb, history, cen, range)
  log_rr  <- drop(design %*% coef_cb)
  daily   <- cases * (1 - exp(-log_rr))
  if (!is.null(draws)) {
    has   <- which(cases > 0)
    total <- colSums(cases[has] * (1 - exp(-tcrossprod(design[has, , drop = FALSE], draws))))
    bounds <- as.numeric(stats::quantile(total, c(alpha / 2, 1 - alpha / 2), na.rm = TRUE))
  } else {
    # delta method: the variance of the sum, not the sum of the daily bounds
    gradient <- colSums(cases * exp(-log_rr) * design)
    se <- sqrt(drop(gradient %*% vcov_cb %*% gradient))
    bounds <- sum(daily) + c(-1, 1) * stats::qnorm(1 - alpha / 2) * se
  }
  an <- sum(daily, na.rm = TRUE)
  list(af = an / n_cases, lo = bounds[1] / n_cases, hi = bounds[2] / n_cases,
       an = an, an_lo = bounds[1], an_hi = bounds[2], daily = daily)
}


# Period of each date. December belongs to the summer (DJF) of the next year
#' @noRd
.mod_period_key <- function(dates, by) {
  year  <- as.integer(format(dates, "%Y"))
  month <- as.integer(format(dates, "%m"))
  switch(by,
    year   = tibble::tibble(year = year),
    month  = tibble::tibble(year = year, month_num = month),
    season = tibble::tibble(
      year   = year + (month == 12L),
      season = c("DJF", "MAM", "JJA", "SON")[(month %% 12L) %/% 3L + 1L]
    )
  )
}

#' Temporal period breakdown of AN/AF (point estimates)
#' @keywords internal
#' @noRd
.saf_by_period <- function(daily_tbl, by) {
  key <- .mod_period_key(daily_tbl$date, by)
  group_col <- names(key)
  dt <- dplyr::bind_cols(daily_tbl, key)

  dt |>
    dplyr::summarise(
      .by    = dplyr::all_of(group_col),
      n      = sum(cases, na.rm = TRUE),
      total  = sum(an, na.rm = TRUE)
    ) |>
    dplyr::mutate(
      cases  = n,
      an     = round(total, 1L),
      af     = dplyr::if_else(n > 0, total / n, NA_real_),
      af_pct = round(af * 100, 2L),
      n      = NULL,
      total  = NULL
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(group_col)))
}


# =============================================================================
# S3 METHODS
# =============================================================================

#' Print a climasus_af object
#'
#' @param x A `climasus_af` object.
#' @param ... Unused.
#' @return `x` invisibly.
#' @export
print.climasus_af <- function(x, ...) {
  m <- x$meta
  cat("\n-- climasus_af: Attributable Fraction (DLNM) --\n")
  cat(sprintf("  Climate var  : %s\n", m$climate_col))
  cat(sprintf("  Outcome var  : %s\n", m$outcome_col))
  cat(sprintf("  Family       : %s  |  lag max: %d\n", m$family, m$lag_max))
  cat(sprintf("  N obs        : %d  |  N cases: %d\n", m$n_obs, m$n_cases))
  cat(sprintf("  Threshold    : %.3f (heat/cold split)\n", m$threshold))
  cat(sprintf("  CI method    : %s  |  nsim: %d  |  alpha: %.3f\n\n",
              m$ci_method, m$nsim, m$alpha))

  if (isTRUE(m$residual_autocorr))
    cat("  WARNING: residual autocorrelation, intervals are too narrow\n\n")

  t <- x$total
  cat(sprintf("  %-9s  %s\n", "Component",
              "AF (%)             AN (cases)"))
  cat(sprintf("  %s\n", strrep("-", 56)))
  for (i in seq_len(nrow(t))) {
    cat(sprintf("  %-9s  %6.2f [%6.2f, %6.2f]  %8.0f [%8.0f, %8.0f]\n",
                t$component[i],
                t$af_pct[i], t$af_pct_lo[i], t$af_pct_hi[i],
                t$an[i],     t$an_lo[i],     t$an_hi[i]))
  }
  cat("\n")
  invisible(x)
}

#' Summarise a climasus_af object
#'
#' @param object A `climasus_af` object.
#' @param ... Unused.
#' @return `object` invisibly.
#' @export
summary.climasus_af <- function(object, ...) {
  print(object)
  cat("-- AF by Percentile Band --\n")
  print(object$by_quantile[, c("quantile_label", "threshold_val",
                                "af_pct", "an")])
  if (!is.null(object$by_period)) {
    cat("\n-- AN/AF by Period --\n")
    print(object$by_period)
  }
  invisible(object)
}

#' Reduce climasus_af to a tidy one-row tibble
#'
#' Returns a single-row tibble suitable for `dplyr::bind_rows()` pooling
#' across multiple cities or time periods.
#'
#' @param x A `climasus_af` object.
#' @param ... Unused.
#' @return A one-row tibble with key attributable fraction statistics.
#' @export
#' @importFrom generics tidy
tidy.climasus_af <- function(x, ...) {
  t <- x$total
  m <- x$meta
  r <- function(comp) t[t$component == comp, ]
  tibble::tibble(
    climate_col  = m$climate_col,
    outcome_col  = m$outcome_col,
    family       = m$family,
    lag_max      = m$lag_max,
    threshold    = m$threshold,
    n_cases      = m$n_cases,
    ci_method    = m$ci_method,
    nsim         = m$nsim,
    af_total     = r("total")$af,
    af_total_lo  = r("total")$af_lo,
    af_total_hi  = r("total")$af_hi,
    af_pct       = r("total")$af_pct,
    af_pct_lo    = r("total")$af_pct_lo,
    af_pct_hi    = r("total")$af_pct_hi,
    an_total     = r("total")$an,
    an_total_lo  = r("total")$an_lo,
    an_total_hi  = r("total")$an_hi,
    af_heat      = r("heat")$af,
    af_cold      = r("cold")$af,
    an_heat      = r("heat")$an,
    an_cold      = r("cold")$an
  )
}
