# =============================================================================
# sus_mod_burden.R
# Ranked Attributable-Fraction / Excess-Count Table Across Cities or Strata
#
# Theory:
#   Gasparrini et al. (2015, Lancet) \u2014 multi-city burden approach
#   Gasparrini & Leone (2014, BMC Med Res Methodol) \u2014 attributable fraction
# Input : Named list of climasus_af, climasus_excess, or climasus_dlnm objects
# Output: climasus_burden with ranked burden table, concentration curve,
#         and aggregate burden statistics
# =============================================================================

# ── NSE variable declarations ─────────────────────────────────────────────────
utils::globalVariables(c(
  "city", "component",
  "rank", "pct_of_total", "cumulative_pct"
))

# ── Local i18n ────────────────────────────────────────────────────────────────
.burd_labels <- list(
  step_validate = list(
    pt = "Validando {n_cities} ajuste(s) ({input_type})...",
    en = "Validating {n_cities} fit(s) ({input_type})...",
    es = "Validando {n_cities} ajuste(s) ({input_type})..."
  ),
  step_auto_af = list(
    pt = "Calculando FA automaticamente para {n_cities} ajustes DLNM...",
    en = "Auto-computing AF for {n_cities} DLNM fits...",
    es = "Calculando FA automaticamente para {n_cities} ajustes DLNM..."
  ),
  step_rank = list(
    pt = "Classificando por '{rank_by}'...",
    en = "Ranking by '{rank_by}'...",
    es = "Clasificando por '{rank_by}'..."
  ),
  done_af = list(
    pt = "Concluido. AN total = {an_total} | FA geral = {af_pct_total}% | Cidade lider: {top_city}",
    en = "Done. Total AN = {an_total} | Overall AF = {af_pct_total}% | Top city: {top_city}",
    es = "Listo. AN total = {an_total} | FA global = {af_pct_total}% | Ciudad principal: {top_city}"
  ),
  done_excess = list(
    pt = "Concluido. Excesso total = {exc_total} | Geral = {excess_pct_total}% | Cidade lider: {top_city}",
    en = "Done. Total excess = {exc_total} | Overall = {excess_pct_total}% | Top city: {top_city}",
    es = "Listo. Exceso total = {exc_total} | Global = {excess_pct_total}% | Ciudad principal: {top_city}"
  ),
  warn_mixed = list(
    pt = "{.field {mixed}} difere entre os ajustes: somar ou ordenar a carga dessas cidades pode nao fazer sentido.",
    en = "{.field {mixed}} differs across fits: adding up or ranking the burden of these cities may be meaningless.",
    es = "{.field {mixed}} difiere entre los ajustes: sumar u ordenar la carga de estas ciudades puede no tener sentido."
  ),
  warn_negative = list(
    pt = "Carga negativa em: {.val {negative}}. {.field pct_of_total} e a curva de concentracao nao sao proporcoes e nao devem ser interpretadas (NA se o total nao for positivo).",
    en = "Negative burden in: {.val {negative}}. {.field pct_of_total} and the concentration curve are not proportions and should not be interpreted (NA if the total is not positive).",
    es = "Carga negativa en: {.val {negative}}. {.field pct_of_total} y la curva de concentracion no son proporciones y no deben interpretarse (NA si el total no es positivo)."
  )
)

#' @keywords internal
#' @noRd
.sbrl <- function(key, lang) {
  entry <- .burd_labels[[key]]
  if (is.null(entry)) return(key)
  entry[[lang]] %||% entry[["pt"]]
}


# =============================================================================
# EXPORTED FUNCTION
# =============================================================================

#' Ranked Disease Burden Table Across Cities or Strata
#'
#' Aggregates city-level attributable fraction or excess mortality/morbidity
#' results into a ranked burden table showing each city's contribution to the
#' total population burden. Accepts `climasus_af`, `climasus_excess`, or
#' `climasus_dlnm` objects (DLNM fits are automatically converted to AF via
#' [sus_mod_af()]). Produces a concentration curve suitable for Lorenz-style
#' inequality analysis: how unevenly burden is distributed across cities.
#'
#' @param fits Named list of `climasus_af`, `climasus_excess`, or
#'   `climasus_dlnm` objects, e.g. `list(sp = af_sp, rj = af_rj)`. Names become
#'   city/stratum labels (`city` column) and must be unique; fits without a name
#'   are labelled by position (`"city_1"`, `"city_2"`, ...). All elements must be
#'   the same class (mixing errors) and the list must be non-empty. A single
#'   object must still be wrapped in a list. A warning is given when the exposure,
#'   outcome, lags, CI level or method differ across fits. The totals are only
#'   meaningful for populations that do not overlap.
#' @param component Character scalar. For `climasus_af` (and `climasus_dlnm`)
#'   inputs: which component to display, one of `"total"` (default), `"heat"`,
#'   `"cold"`, or `"all"` (three rows per city). Ranking, `$concentration` and
#'   `$total_burden` refer to the chosen component (`"total"` when `"all"`).
#'   Ignored for `climasus_excess` inputs. Other values error.
#' @param rank_by Character scalar or `NULL`. Ranking metric. AF inputs:
#'   `"an"` (attributable number; default) or `"af_pct"` (attributable fraction,
#'   percent). Excess inputs: `"excess"` (default) or `"excess_pct"`. `NULL`
#'   picks the default for the detected input. A metric that does not match the
#'   input type falls back to the default with a warning; any other value
#'   errors.
#' @param top_n Positive integer or `NULL` (default). Keep only the `top_n`
#'   highest-ranked cities (e.g. `5L`) in the tables; percentages and
#'   `$total_burden` still refer to all cities. Values larger than the number of
#'   cities keep all. `NULL`, non-numeric or non-positive values keep all cities
#'   (no error).
#' @param nsim Non-negative integer. Monte Carlo draws passed to [sus_mod_af()]
#'   when `fits` are `climasus_dlnm` objects; ignored for AF/excess inputs.
#'   Default `0L` (fast delta-method CI); use e.g. `1000L` for Monte Carlo CI.
#' @param alpha Numeric scalar in (0, 1). Significance level used when
#'   auto-computing AF from `climasus_dlnm` inputs (default `0.05`, 95% CI);
#'   ignored for AF/excess inputs, whose CI are already fixed.
#' @param lang Character scalar: `"pt"` (default), `"en"` or `"es"`. Language of
#'   messages. An unsupported value gives a warning and falls back to `"pt"`.
#' @param verbose Logical scalar. If `TRUE` (default) prints progress messages.
#'
#' @return A `climasus_burden` object (named list) with:
#'   \describe{
#'     \item{`$burden_table`}{Tibble with one row per city (three rows per city
#'       when `component = "all"`). For AF inputs: `city`, `component`,
#'       `n_cases`, `an`, `an_lo`, `an_hi`, `af_pct`, `af_pct_lo`,
#'       `af_pct_hi`, `rank`, `pct_of_total`. For excess inputs: `city`,
#'       `n_days`, `observed`, `expected`, `excess`, `excess_lo`,
#'       `excess_hi`, `excess_pct`, `rank`, `pct_of_total`. `pct_of_total` is
#'       the share of the attributable number (or excess count) of all cities,
#'       whatever `rank_by` is. The CI limits belong to each city: their sum is
#'       not the CI of the total.}
#'     \item{`$concentration`}{City-level tibble with `city`, `rank`,
#'       `pct_of_total`, and `cumulative_pct` for Lorenz-style concentration
#'       analysis. Always one row per city.}
#'     \item{`$total_burden`}{Named list with statistics of all cities:
#'       `an_total`, `af_pct_total` (overall AF, sum of AN / sum of cases) and
#'       `af_pct_avg` (unweighted mean of the city AFs) for AF inputs;
#'       `excess_total`, `excess_pct_total` (sum of excess / sum of expected) and
#'       `excess_pct_avg` for excess inputs. Also contains `top_city` and the top
#'       city's metric. Point estimates only.}
#'     \item{`$meta`}{Named list of all parameters used in this call.}
#'   }
#'
#' @examples
#' \dontrun{
#' # Rank cities by attributable number (AN)
#' af_list <- list(
#'   fortaleza = sus_mod_af(fit_fortaleza, verbose = FALSE),
#'   recife    = sus_mod_af(fit_recife,    verbose = FALSE),
#'   salvador  = sus_mod_af(fit_salvador,  verbose = FALSE)
#' )
#' burden <- sus_mod_burden(af_list, lang = "pt")
#' print(burden)
#' tidy(burden)
#'
#' # Show heat/cold split, keep top 5 cities
#' sus_mod_burden(af_list, component = "all", top_n = 5L)
#'
#' # From DLNM fits directly (AF auto-computed via delta method)
#' burden2 <- sus_mod_burden(dlnm_list, nsim = 0L, lang = "en")
#'
#' # Excess-based ranking
#' exc_list <- list(
#'   sp  = sus_mod_excess(fit_sp,  method = "from_dlnm", verbose = FALSE),
#'   rj  = sus_mod_excess(fit_rj,  method = "from_dlnm", verbose = FALSE)
#' )
#' sus_mod_burden(exc_list, rank_by = "excess_pct")
#' }
#'
#' @references
#' Gasparrini, A., & Leone, M. (2014). Attributable risk from distributed lag
#' models. *BMC Medical Research Methodology*, 14, 55.
#' \doi{10.1186/1471-2288-14-55}
#'
#' Gasparrini, A., et al. (2015). Mortality risk attributable to high and low
#' ambient temperature: a multicountry observational study. *The Lancet*,
#' 386(9991), 369-375. \doi{10.1016/S0140-6736(14)62114-0}
#'
#' @seealso [sus_mod_af()], [sus_mod_excess()], [sus_mod_pool()],
#'   [sus_mod_metaregression()], [sus_mod_dlnm()], [sus_mod_plot_burden()]
#'
#' @export
#' @importFrom cli cli_h1 cli_h2 cli_alert_info cli_alert_success
#' @importFrom cli cli_alert_warning cli_abort cli_text cli_rule
#' @importFrom tibble tibble
#' @importFrom dplyr arrange desc mutate left_join select n
#' @importFrom purrr imap list_rbind
#' @importFrom glue glue
#' @importFrom utils head
sus_mod_burden <- function(
    fits,
    component  = "total",
    rank_by    = NULL,
    top_n      = NULL,
    nsim       = 0L,
    alpha      = 0.05,
    lang       = "pt",
    verbose    = TRUE
) {
  # 1. Language
  if (!lang %in% c("pt", "en", "es")) {
    cli::cli_alert_warning(
      "Unsupported language {.val {lang}}. Using {.val pt}."
    )
    lang <- "pt"
  }

  # 2. Validate fits list
  if (!is.list(fits))
    cli::cli_abort("{.arg fits} must be a named list of climasus objects.")
  if (length(fits) == 0L)
    cli::cli_abort("{.arg fits} cannot be empty.")

  names(fits) <- city_names <- .mc_names(fits, lang)
  n_cities <- length(fits)

  if (verbose)
    cli::cli_h1("climasus4r \u2014 Disease Burden Ranking ({n_cities} cities)")

  # 3. Detect and validate input class
  allowed <- c("climasus_af", "climasus_excess", "climasus_dlnm")

  obj_type <- vapply(fits, function(f) {
    cls <- intersect(class(f), allowed)
    if (length(cls) == 0L) NA_character_ else cls[[1L]]
  }, character(1L))

  if (any(is.na(obj_type))) {
    bad <- names(obj_type)[is.na(obj_type)]
    cli::cli_abort(
      "Elements of {.arg fits} must be {.cls climasus_af}, {.cls climasus_excess}, or {.cls climasus_dlnm}. Invalid: {.val {bad}}."
    )
  }

  unique_types <- unique(obj_type)
  if (length(unique_types) > 1L)
    cli::cli_abort(
      "{.arg fits} contains mixed types ({.val {unique_types}}). All elements must be the same class."
    )

  input_type <- unique_types[[1L]]

  # 4. Auto-compute AF from DLNM inputs
  if (input_type == "climasus_dlnm") {
    if (verbose)
      cli::cli_alert_info(glue::glue(.sbrl("step_auto_af", lang)))
    fits <- lapply(fits, function(f) {
      sus_mod_af(f, nsim = as.integer(nsim), alpha = alpha,
                 lang = lang, verbose = FALSE)
    })
    names(fits) <- city_names
    input_type  <- "climasus_af"
  }

  fields <- c("climate_col", "outcome_col", "lag_max", "alpha", "method")
  mixed  <- fields[vapply(fields, function(k) {
    length(unique(lapply(fits, function(f) as.character(f$meta[[k]])))) > 1L
  }, logical(1L))]
  if (length(mixed) > 0L) cli::cli_alert_warning(.sbrl("warn_mixed", lang))

  # 5. Validate component
  if (!component %in% c("total", "heat", "cold", "all"))
    cli::cli_abort(
      "{.arg component} must be {.val total}, {.val heat}, {.val cold}, or {.val all}."
    )

  # 6. Validate and resolve rank_by
  rank_af_ok  <- c("an", "af_pct")
  rank_exc_ok <- c("excess", "excess_pct")

  if (is.null(rank_by)) {
    rank_by <- if (input_type == "climasus_af") "an" else "excess"
  } else if (!rank_by %in% c(rank_af_ok, rank_exc_ok)) {
    cli::cli_abort(
      "{.arg rank_by} must be {.val an}, {.val af_pct}, {.val excess}, or {.val excess_pct}."
    )
  } else if (input_type == "climasus_af" && rank_by %in% rank_exc_ok) {
    cli::cli_alert_warning(
      "{.arg rank_by} = {.val {rank_by}} is not applicable for AF inputs. Using {.val an}."
    )
    rank_by <- "an"
  } else if (input_type == "climasus_excess" && rank_by %in% rank_af_ok) {
    cli::cli_alert_warning(
      "{.arg rank_by} = {.val {rank_by}} is not applicable for excess inputs. Using {.val excess}."
    )
    rank_by <- "excess"
  }

  if (verbose)
    cli::cli_alert_info(glue::glue(.sbrl("step_validate", lang)))

  # 7. Build raw burden table
  if (input_type == "climasus_af") {
    burden_tbl <- .sbrd_from_af(fits, component)
  } else {
    burden_tbl <- .sbrd_from_excess(fits)
  }

  # 8. Rank cities and compute concentration curve
  if (verbose)
    cli::cli_alert_info(glue::glue(.sbrl("step_rank", lang)))

  ranked     <- .sbrd_rank(burden_tbl, rank_by, component, input_type)
  burden_tbl <- ranked$burden
  conc_tbl   <- ranked$concentration

  count    <- if (input_type == "climasus_af") "an" else "excess"
  # the component that was ranked; $total_burden always refers to all cities
  all_rows <- if (component == "all" && input_type == "climasus_af") {
    burden_tbl[burden_tbl$component == "total", ]
  } else {
    burden_tbl
  }
  negative <- all_rows$city[which(all_rows[[count]] < 0)]
  if (length(negative) > 0L) cli::cli_alert_warning(.sbrl("warn_negative", lang))

  # 9. Apply top_n filter
  if (!is.null(top_n) && is.numeric(top_n) && top_n > 0L) {
    top_n_int   <- as.integer(top_n)
    keep_cities <- conc_tbl$city[seq_len(min(top_n_int, nrow(conc_tbl)))]
    burden_tbl  <- burden_tbl[burden_tbl$city %in% keep_cities, ]
    conc_tbl    <- conc_tbl[seq_len(min(top_n_int, nrow(conc_tbl))), ]
  }

  # 10. Compute aggregate totals and top-city summary
  if (input_type == "climasus_af") {
    an_total <- round(sum(all_rows$an,      na.rm = TRUE))
    af_avg   <- round(mean(all_rows$af_pct, na.rm = TRUE), 2L)
    af_pct_total <- round(sum(all_rows$an) / sum(all_rows$n_cases) * 100, 2L)
    top_city <- conc_tbl$city[[1L]]
    top_an   <- all_rows$an[match(top_city, all_rows$city)][[1L]]

    total_burden <- list(
      an_total    = an_total,
      af_pct_total = af_pct_total,
      af_pct_avg  = af_avg,
      top_city    = top_city,
      top_city_an = round(top_an)
    )

    if (verbose)
      cli::cli_alert_success(glue::glue(.sbrl("done_af", lang)))

  } else {
    exc_total <- round(sum(all_rows$excess,     na.rm = TRUE))
    exc_avg   <- round(mean(all_rows$excess_pct, na.rm = TRUE), 2L)
    excess_pct_total <- round(sum(all_rows$excess) / sum(all_rows$expected) * 100, 2L)
    top_city  <- conc_tbl$city[[1L]]
    top_exc   <- all_rows$excess[match(top_city, all_rows$city)][[1L]]

    total_burden <- list(
      excess_total    = exc_total,
      excess_pct_total = excess_pct_total,
      excess_pct_avg  = exc_avg,
      top_city        = top_city,
      top_city_excess = round(top_exc)
    )

    if (verbose)
      cli::cli_alert_success(glue::glue(.sbrl("done_excess", lang)))
  }

  # 11. Return
  structure(
    list(
      burden_table  = burden_tbl,
      concentration = conc_tbl,
      total_burden  = total_burden,
      meta          = list(
        input_type = input_type,
        component  = component,
        rank_by    = rank_by,
        n_cities   = n_cities,
        top_n      = top_n,
        nsim       = nsim,
        alpha      = alpha,
        call_time  = Sys.time()
      )
    ),
    class = c("climasus_burden", "list")
  )
}


# =============================================================================
# INTERNAL HELPERS
# =============================================================================

#' Extract burden table from a list of climasus_af objects
#' @keywords internal
#' @noRd
.sbrd_from_af <- function(fits, component) {
  purrr::imap(fits, function(af, nm) {
    t <- af$total
    rows <- if (component == "all") t else t[t$component == component, ]
    tibble::tibble(
      city      = nm,
      component = rows$component,
      n_cases   = rows$n_cases,
      an        = rows$an,
      an_lo     = rows$an_lo,
      an_hi     = rows$an_hi,
      af_pct    = rows$af_pct,
      af_pct_lo = if ("af_pct_lo" %in% names(rows)) rows$af_pct_lo else NA_real_,
      af_pct_hi = if ("af_pct_hi" %in% names(rows)) rows$af_pct_hi else NA_real_
    )
  }) |> purrr::list_rbind()
}

#' Extract burden table from a list of climasus_excess objects
#' @keywords internal
#' @noRd
.sbrd_from_excess <- function(fits) {
  purrr::imap(fits, function(ex, nm) {
    tt <- ex$total
    tibble::tibble(
      city       = nm,
      n_days     = tt$n_days,
      observed   = tt$observed,
      expected   = round(tt$expected,    1L),
      excess     = round(tt$excess,      1L),
      excess_lo  = round(tt$excess_lo,   1L),
      excess_hi  = round(tt$excess_hi,   1L),
      excess_pct = tt$excess_pct
    )
  }) |> purrr::list_rbind()
}

#' Rank burden table and compute concentration curve
#'
#' For component = "all", ranking is derived from the "total" component and
#' spread to all three component rows of the same city. The concentration curve
#' is always city-level (one row per city). pct_of_total is the share of the
#' counts (AN or excess) even when ranking by a percentage, because percentages
#' of different cities do not add up; NA when the total is not positive.
#' @keywords internal
#' @noRd
.sbrd_rank <- function(burden_tbl, rank_by, component, input_type) {
  count <- if (input_type == "climasus_af") "an" else "excess"

  .pct <- function(vals) {
    s <- sum(vals, na.rm = TRUE)
    if (s <= 0) rep(NA_real_, length(vals)) else vals / s * 100
  }

  if (input_type == "climasus_af" && component == "all") {
    total_rows <- burden_tbl[burden_tbl$component == "total", ] |>
      dplyr::arrange(dplyr::desc(.data[[rank_by]])) |>
      dplyr::mutate(rank = seq_len(dplyr::n()))
    total_rows$pct_of_total <- .pct(total_rows[[count]])

    burden_out <- dplyr::left_join(
      burden_tbl,
      total_rows[, c("city", "rank", "pct_of_total")],
      by = "city"
    ) |>
      dplyr::arrange(rank, component)

    conc <- total_rows[, c("city", "rank", "pct_of_total")] |>
      dplyr::mutate(cumulative_pct = cumsum(pct_of_total))

  } else {
    burden_out <- burden_tbl |>
      dplyr::arrange(dplyr::desc(.data[[rank_by]])) |>
      dplyr::mutate(rank = seq_len(dplyr::n()))
    burden_out$pct_of_total <- .pct(burden_out[[count]])

    conc <- burden_out[, c("city", "rank", "pct_of_total")] |>
      dplyr::mutate(cumulative_pct = cumsum(pct_of_total))
  }

  list(burden = burden_out, concentration = conc)
}


# =============================================================================
# S3 METHODS
# =============================================================================

#' Print a climasus_burden object
#'
#' @param x A `climasus_burden` object from [sus_mod_burden()].
#' @param ... Unused.
#' @return `x` invisibly.
#' @export
print.climasus_burden <- function(x, ...) {
  m  <- x$meta
  tb <- x$total_burden

  cli::cli_h2("climasus_burden")
  cli::cli_text("{.strong Input type} : {m$input_type}")
  cli::cli_text("{.strong Cities}     : {m$n_cities}")
  cli::cli_text("{.strong Component}  : {m$component}")
  cli::cli_text("{.strong Ranked by}  : {m$rank_by}")
  if (!is.null(m$top_n))
    cli::cli_text("{.strong Top N}      : {m$top_n}")
  cli::cli_rule()

  if (m$input_type == "climasus_af") {
    cli::cli_text("{.strong Total AN}    : {tb$an_total}")
    cli::cli_text("{.strong Overall AF}  : {tb$af_pct_total}%  (unweighted city mean: {tb$af_pct_avg}%)")
    cli::cli_text("{.strong Top city}    : {tb$top_city} (AN = {tb$top_city_an})")
  } else {
    cli::cli_text("{.strong Total excess}: {tb$excess_total}")
    cli::cli_text("{.strong Overall excess%}: {tb$excess_pct_total}%  (unweighted city mean: {tb$excess_pct_avg}%)")
    cli::cli_text("{.strong Top city}    : {tb$top_city} (excess = {tb$top_city_excess})")
  }

  cli::cli_rule()
  n_show <- min(10L, nrow(x$burden_table))
  cli::cli_text("Burden table (top {n_show} of {nrow(x$burden_table)} rows):")
  print(utils::head(x$burden_table, n_show))
  invisible(x)
}

#' Summarise a climasus_burden object
#'
#' @param object A `climasus_burden` object from [sus_mod_burden()].
#' @param ... Unused.
#' @return `object` invisibly.
#' @export
summary.climasus_burden <- function(object, ...) {
  print(object)
  cat("\n-- Concentration curve (cumulative burden by city rank) --\n")
  print(object$concentration)
  invisible(object)
}

#' Tidy a climasus_burden object into a flat tibble
#'
#' Returns the full ranked burden table with the cumulative concentration
#' percentage joined. Each row is one city (one row per component when
#' `component = "all"` was used). Suitable for `dplyr::bind_rows()` across
#' multiple analyses or for plotting.
#'
#' @param x A `climasus_burden` object from [sus_mod_burden()].
#' @param ... Unused.
#' @return A tibble with all burden-table columns plus `cumulative_pct`.
#' @export
#' @importFrom generics tidy
tidy.climasus_burden <- function(x, ...) {
  cn <- x$concentration[, c("city", "cumulative_pct")]
  dplyr::left_join(x$burden_table, cn, by = "city")
}
