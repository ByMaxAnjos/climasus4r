# =============================================================================
# sus_mod_spatial_scan.R
# Kulldorff Circular Scan Statistic for Spatial Cluster Detection
#
# Theory:
#   Kulldorff, M. & Nagarwalla, N. (1995). Spatial disease clusters: detection
#     and inference. Statistics in Medicine, 14(8), 799-810.
#   Kulldorff, M. (1997). A spatial scan statistic. Communications in
#     Statistics - Theory and Methods, 26(6), 1481-1496.
# Input : data.frame with cases + population per municipality + sf geometry
# Output: climasus_spatial_scan (list) with most-likely cluster,
#         secondary clusters, and diagnostics
# =============================================================================

# -- NSE variable declarations ------------------------------------------------
utils::globalVariables(c(
  "code_muni", ".row_idx"
))

# -- Local i18n ---------------------------------------------------------------
.scan_msgs <- list(

  title = list(
    pt = "climasus4r \u2014 Varredura Espacial de Kulldorff",
    en = "climasus4r \u2014 Kulldorff Spatial Scan",
    es = "climasus4r \u2014 Exploraci\u00f3n Espacial de Kulldorff"
  ),

  step_check_pkgs = list(
    pt = "Verificando pacotes necess\u00e1rios...",
    en = "Checking required packages...",
    es = "Verificando paquetes necesarios..."
  ),

  step_join = list(
    pt = "Unindo dados tabulares \u00e0 geometria ({n} munic\u00edpios)...",
    en = "Joining tabular data to geometry ({n} municipalities)...",
    es = "Uniendo datos tabulares a la geometr\u00eda ({n} municipios)..."
  ),

  step_centroids = list(
    pt = "Calculando centr\u00f3ides dos munic\u00edpios...",
    en = "Computing municipality centroids...",
    es = "Calculando centroides de los municipios..."
  ),

  step_scan = list(
    pt = "Executando varredura circular ({n_sim} simula\u00e7\u00f5es, frac. m\u00e1x. pop. = {pop_frac})...",
    en = "Running circular scan ({n_sim} simulations, max pop. frac. = {pop_frac})...",
    es = "Ejecutando exploraci\u00f3n circular ({n_sim} simulaciones, frac. m\u00e1x. pob. = {pop_frac})..."
  ),

  step_parse = list(
    pt = "Analisando resultados e mapeando c\u00f3digos de munic\u00edpio...",
    en = "Parsing results and mapping municipality codes...",
    es = "Analizando resultados y mapeando c\u00f3digos de municipio..."
  ),

  done = list(
    pt = "Conclu\u00eddo. {n_sig} aglomerado(s) significativo(s) detectado(s) (alpha = {alpha}).",
    en = "Done. {n_sig} significant cluster(s) detected (alpha = {alpha}).",
    es = "Listo. {n_sig} aglomerado(s) significativo(s) detectado(s) (alpha = {alpha})."
  ),

  warn_no_secondary = list(
    pt = "Nenhum aglomerado secund\u00e1rio significativo encontrado.",
    en = "No significant secondary clusters found.",
    es = "No se encontraron aglomerados secundarios significativos."
  ),

  warn_expected_null = list(
    pt = "Coluna {.arg expected} n\u00e3o encontrada; usando NULL (modelo binomial com a popula\u00e7\u00e3o).",
    en = "Column {.arg expected} not found; using NULL (binomial model on the population).",
    es = "Columna {.arg expected} no encontrada; usando NULL (modelo binomial con la poblaci\u00f3n)."
  ),

  warn_missing_muni = list(
    pt = "{n_miss} munic\u00edpio(s) em {.arg df} sem correspond\u00eancia em {.arg municipalities}; removido(s) com seus {n_cases} caso(s).",
    en = "{n_miss} municipality(ies) in {.arg df} without match in {.arg municipalities}; removed along with their {n_cases} case(s).",
    es = "{n_miss} municipio(s) en {.arg df} sin correspondencia en {.arg municipalities}; eliminado(s) con sus {n_cases} caso(s)."
  ),

  warn_missing_data = list(
    pt = "{n_miss} pol\u00edgono(s) de {.arg municipalities} sem dados ou com {.val {col}} NA em {.arg df}; fora da varredura (ausente n\u00e3o \u00e9 zero).",
    en = "{n_miss} polygon(s) in {.arg municipalities} with no data or NA {.val {col}} in {.arg df}; left out of the scan (missing is not zero).",
    es = "{n_miss} pol\u00edgono(s) de {.arg municipalities} sin datos o con {.val {col}} NA en {.arg df}; fuera de la exploraci\u00f3n (ausente no es cero)."
  ),

  err_dup_muni = list(
    pt = "{n_dup} c\u00f3digo(s) {.val code_muni} repetido(s) em {.arg {where}}. Agregue para uma linha por munic\u00edpio antes da varredura.",
    en = "{n_dup} repeated {.val code_muni} code(s) in {.arg {where}}. Aggregate to one row per municipality before scanning.",
    es = "{n_dup} c\u00f3digo(s) {.val code_muni} repetido(s) en {.arg {where}}. Agregue a una fila por municipio antes de la exploraci\u00f3n."
  ),

  err_bad_values = list(
    pt = "Coluna {.val {col}} com valores inv\u00e1lidos em {n_bad} munic\u00edpio(s) (ex.: {.val {ids}}). Casos devem ser >= 0 com total > 0; popula\u00e7\u00e3o e esperados devem ser > 0 e sem NA.",
    en = "Column {.val {col}} has invalid values in {n_bad} municipality(ies) (e.g. {.val {ids}}). Cases must be >= 0 with total > 0; population and expected must be > 0 with no NA.",
    es = "Columna {.val {col}} con valores inv\u00e1lidos en {n_bad} municipio(s) (ej.: {.val {ids}}). Los casos deben ser >= 0 con total > 0; poblaci\u00f3n y esperados deben ser > 0 y sin NA."
  ),

  err_col_missing = list(
    pt = "Coluna {.val {col}} n\u00e3o encontrada em {.arg df}. Colunas dispon\u00edveis: {.val {cols}}.",
    en = "Column {.val {col}} not found in {.arg df}. Available columns: {.val {cols}}.",
    es = "Columna {.val {col}} no encontrada en {.arg df}. Columnas disponibles: {.val {cols}}."
  ),

  err_code_muni_missing = list(
    pt = "Coluna {.val code_muni} n\u00e3o encontrada em {.arg df} nem em {.arg municipalities}.",
    en = "Column {.val code_muni} not found in {.arg df} or {.arg municipalities}.",
    es = "Columna {.val code_muni} no encontrada en {.arg df} ni en {.arg municipalities}."
  ),

  err_not_sf = list(
    pt = "{.arg municipalities} deve ser um objeto {.cls sf}.",
    en = "{.arg municipalities} must be an {.cls sf} object.",
    es = "{.arg municipalities} debe ser un objeto {.cls sf}."
  ),

  err_no_rows = list(
    pt = "Nenhuma linha restante ap\u00f3s o join. Verifique se os c\u00f3digos de munic\u00edpio correspondem.",
    en = "No rows remaining after join. Check that municipality codes match.",
    es = "No quedan filas despu\u00e9s del join. Verifique que los c\u00f3digos municipales coincidan."
  )
)

#' @keywords internal
#' @noRd
.sscan_msg <- function(key, lang, ...) {
  entry <- .scan_msgs[[key]]
  if (is.null(entry)) return(key)
  txt <- entry[[lang]] %||% entry[["pt"]]
  dots <- list(...)
  if (length(dots) > 0L) {
    for (nm in names(dots)) txt <- gsub(sprintf("\\{%s\\}", nm), as.character(dots[[nm]]), txt)
  }
  txt
}


# =============================================================================
# EXPORTED FUNCTION
# =============================================================================

#' Kulldorff Circular Scan Statistic for Spatial Cluster Detection
#'
#' Applies the Kulldorff circular spatial scan statistic to detect geographic
#' clusters of disease excess. The most-likely cluster and any significant
#' secondary clusters are identified by Monte Carlo hypothesis testing. The
#' analysis requires a tabular dataset with case counts and population
#' denominators at the municipality level, plus an `sf` polygon layer
#' providing municipality boundaries.
#'
#' @section Methodology:
#' The scan statistic imposes circular windows of variable radius over the
#' map. For each window with more cases than expected (high-rate clusters
#' only; low-rate clusters are not searched) the likelihood ratio (LR) of the
#' window against the rest of the map is computed. The likelihood is
#' **binomial** (cases out of `population`) when `expected = NULL`, and
#' **Poisson** (cases against `expected`) when an expected column is given;
#' for rare outcomes both give nearly the same LR.
#' The window with the maximum LR is the most-likely cluster. Its p-value is
#' obtained by comparing to the empirical distribution of max-LR under
#' `n_simulations` Monte Carlo data sets with the same total number of cases:
#' `(1 + #{simulated max-LR >= observed}) / (n_simulations + 1)`, which already
#' accounts for the many windows tested. Secondary clusters do not overlap the
#' most-likely cluster nor each other, and their LR is compared with that same
#' max-LR distribution, so their p-values are conservative.
#'
#' Under the Poisson model the `expected` column is rescaled so that its total
#' over the scanned municipalities equals the total number of cases (the scan
#' is conditional on that total). This does not change the LR or the p-values;
#' it makes `expected` and `RR` relative to the study area rather than to the
#' external population the expected counts may come from.
#'
#' Computations are delegated to `SpatialEpi::kulldorff()`. Windows are grown
#' by distance between municipality centroids, measured in metres on an
#' azimuthal equidistant projection centred on the study area (in raw
#' longitude/latitude degrees a "circle" would be an ellipse on the ground,
#' ever more so away from the Equator). The simulations follow the session
#' seed: call [set.seed()] first for reproducible p-values.
#'
#' @param df A `data.frame` (or `climasus_df`) with one row per municipality
#'   and a `code_muni` column (character or numeric, 6 or 7 digits),
#'   plus the columns named by `cases`, `population` and optionally
#'   `expected`. Row order is irrelevant. Repeated codes error. Polygons
#'   without a row in `df`, and rows of `df` without a polygon, are dropped
#'   with a warning; if none match the function errors.
#' @param cases Character scalar. Column in `df` with case counts
#'   (non-negative numeric), e.g. `"deaths"`. Rows with `NA` cases are dropped.
#' @param population Character scalar. Column in `df` with the at-risk
#'   population (positive numeric), e.g. `"population"`.
#' @param municipalities An `sf` object (required) with POLYGON or
#'   MULTIPOLYGON geometry and a `code_muni` column used to join to `df`;
#'   errors if not `sf`, or if `code_muni` is missing or repeated. Needs a CRS.
#' @param expected Character scalar or `NULL`. Column in `df` with expected
#'   cases under the null. `NULL` (default) lets `SpatialEpi::kulldorff()`
#'   derive them from the overall rate. Use e.g. age-standardised expected
#'   counts to adjust for confounders. A name not found in `df` only warns
#'   and is ignored.
#' @param max_pop_frac Numeric scalar in (0, 1]. Maximum share of the total
#'   population a cluster window may contain (e.g. `0.25`). Default `0.5`.
#'   A municipality with more than this share cannot belong to any cluster.
#' @param n_simulations Positive integer scalar. Monte Carlo replications,
#'   e.g. `999L` (default); `9999L` for publication-quality p-values.
#' @param alpha Numeric scalar in (0, 1). Significance level used to retain
#'   secondary clusters (passed to `SpatialEpi::kulldorff()` as
#'   `alpha.level`). Default `0.05`.
#' @param lang Character scalar. Message language: `"pt"` (default, first
#'   option), `"en"`, or `"es"`; partial matching, other values error.
#' @param verbose Logical scalar. Print progress messages. Default `TRUE`.
#'
#' @return A `climasus_spatial_scan` object (named list) with:
#' \describe{
#'   \item{`$most_likely_cluster`}{Named list:
#'     `location_ids` (character vector of `code_muni` in the cluster),
#'     `observed` (numeric), `expected` (numeric),
#'     `RR` (observed / expected in the cluster, with the whole study area,
#'     cluster included, as reference; it is therefore closer to 1 than the
#'     inside-versus-outside relative risk that SaTScan calls RR),
#'     `log_lik` (log-likelihood ratio), `p_value` (Monte Carlo p-value).}
#'   \item{`$secondary_clusters`}{List of lists with the same structure as
#'     `most_likely_cluster`, one per significant secondary cluster. Empty
#'     list when no secondary cluster is significant.}
#'   \item{`$n_clusters`}{Integer. Total number of significant clusters
#'     (1 + length of `secondary_clusters`), or 0 if the most-likely cluster
#'     itself is not significant.}
#'   \item{`$data`}{Tibble with one row per municipality: `code_muni`,
#'     `cases`, `population`, `expected` (summing to the total cases), and a logical column `in_mlc`
#'     indicating membership in the most-likely cluster.}
#'   \item{`$meta`}{Named list of analysis parameters.}
#'   \item{`$call`}{The matched call.}
#' }
#'
#' @references
#' Kulldorff, M. & Nagarwalla, N. (1995). Spatial disease clusters:
#' detection and inference. *Statistics in Medicine*, 14(8), 799--810.
#' \doi{10.1002/sim.4780140809}
#'
#' Kulldorff, M. (1997). A spatial scan statistic. *Communications in
#' Statistics - Theory and Methods*, 26(6), 1481--1496.
#' \doi{10.1080/03610929708831995}
#'
#' Kim, A. Y. & Wakefield, J. (2010). R data and methods for spatial
#' epidemiology: the SpatialEpi package. University of Washington.
#'
#' @examples
#' \dontrun{
#' library(geobr)
#' library(dplyr)
#'
#' # Download municipality polygons for Minas Gerais (state code 31)
#' muni_sf <- geobr::read_municipality(code_muni = 31, year = 2020)
#'
#' # Build a synthetic data.frame
#' set.seed(42)
#' df_cases <- tibble::tibble(
#'   code_muni  = as.character(muni_sf$code_muni),
#'   cases      = rpois(nrow(muni_sf), lambda = 5),
#'   population = sample(5000:200000, nrow(muni_sf), replace = TRUE)
#' )
#'
#' result <- sus_mod_spatial_scan(
#'   df            = df_cases,
#'   cases         = "cases",
#'   population    = "population",
#'   municipalities = muni_sf,
#'   n_simulations = 199,
#'   lang          = "pt"
#' )
#'
#' print(result)
#' result$most_likely_cluster
#' result$secondary_clusters
#' }
#'
#' @seealso [sus_mod_plot_spatial_scan()] to map the clusters,
#'   [sus_mod_spatial_moran()], [sus_mod_spatial_weights()],
#'   [sus_spatial_join()]
#'
#' @export
#' @importFrom cli cli_h1 cli_alert_info cli_alert_success cli_alert_warning cli_abort
#' @importFrom dplyr left_join select mutate arrange all_of
#' @importFrom tibble tibble as_tibble
#' @importFrom glue glue
sus_mod_spatial_scan <- function(
    df,
    cases,
    population,
    municipalities,
    expected       = NULL,
    max_pop_frac   = 0.5,
    n_simulations  = 999L,
    alpha          = 0.05,
    lang           = c("pt", "en", "es"),
    verbose        = TRUE
) {
  lang    <- match.arg(lang)
  the_call <- match.call()

  # -- Package checks ----------------------------------------------------------
  if (verbose) cli::cli_h1(.sscan_msg("title", lang))
  if (verbose) cli::cli_alert_info(.sscan_msg("step_check_pkgs", lang))

  rlang::check_installed("SpatialEpi",
    reason = "for Kulldorff scan statistic")
  rlang::check_installed("sf",
    reason = "to compute municipality centroids")

  # -- Validate municipalities -------------------------------------------------
  if (!inherits(municipalities, "sf"))
    cli::cli_abort(.sscan_msg("err_not_sf", lang))

  if (!"code_muni" %in% names(df))
    cli::cli_abort(.sscan_msg("err_code_muni_missing", lang))

  if (!"code_muni" %in% names(municipalities))
    cli::cli_abort(.sscan_msg("err_code_muni_missing", lang))

  # -- Validate column names in df --------------------------------------------
  .check_col <- function(col_name, arg_name) {
    if (!col_name %in% names(df)) {
      cli::cli_abort(
        .sscan_msg("err_col_missing", lang,
                   col  = col_name,
                   cols = paste(names(df), collapse = ", "))
      )
    }
  }
  .check_col(cases,      "cases")
  .check_col(population, "population")

  expected_col <- NULL
  if (!is.null(expected)) {
    if (!expected %in% names(df)) {
      cli::cli_alert_warning(.sscan_msg("warn_expected_null", lang))
      expected_col <- NULL
    } else {
      expected_col <- expected
    }
  }

  # -- Coerce code_muni to character in both objects --------------------------
  df             <- tibble::as_tibble(df)
  df$code_muni   <- as.character(df$code_muni)
  municipalities$code_muni <- as.character(municipalities$code_muni)
  key_df   <- .muni_key(df$code_muni)
  key_muni <- .muni_key(municipalities$code_muni)
  for (where in c("df", "municipalities")) {
    n_dup <- sum(duplicated(if (where == "df") key_df else key_muni))
    if (n_dup > 0L)
      cli::cli_abort(.sscan_msg("err_dup_muni", lang, n_dup = n_dup, where = where))
  }

  # -- Join df to municipalities -----------------------------------------------
  n_df <- nrow(df)
  if (verbose)
    cli::cli_alert_info(.sscan_msg("step_join", lang, n = n_df))

  no_poly <- !key_df %in% key_muni
  if (any(no_poly) && !all(no_poly))
    cli::cli_alert_warning(
      .sscan_msg("warn_missing_muni", lang, n_miss = sum(no_poly),
                 n_cases = sum(as.numeric(df[[cases]][no_poly]), na.rm = TRUE))
    )

  # Keep only code + geometry from the polygons, so that their own attribute
  # columns can never shadow the ones in df
  muni_joined <- municipalities["code_muni"]
  row_df <- match(key_muni, key_df)
  for (col in c(cases, population, expected_col)) {
    v <- df[[col]][row_df]
    # as.numeric() on a factor would give level numbers, not values
    muni_joined[[col]] <- as.numeric(if (is.factor(v)) as.character(v) else v)
  }

  n_miss <- sum(is.na(muni_joined[[cases]]))
  if (n_miss > 0L && n_miss < nrow(muni_joined))
    cli::cli_alert_warning(
      .sscan_msg("warn_missing_data", lang, n_miss = n_miss, col = cases)
    )

  # Drop rows where cases is NA (municipalities in geometry not in df)
  muni_joined <- muni_joined[!is.na(muni_joined[[cases]]), ]

  if (nrow(muni_joined) == 0L)
    cli::cli_abort(.sscan_msg("err_no_rows", lang))

  # Sort consistently by code_muni so indices align
  muni_joined <- muni_joined[order(muni_joined$code_muni), ]

  # -- Compute centroids -------------------------------------------------------
  if (verbose) cli::cli_alert_info(.sscan_msg("step_centroids", lang))

  # kulldorff() ranks neighbours by Euclidean distance: use metres, not degrees
  bb <- sf::st_bbox(sf::st_transform(sf::st_geometry(muni_joined), 4326L))
  aeqd <- sprintf(
    "+proj=aeqd +lat_0=%.6f +lon_0=%.6f +datum=WGS84 +units=m",
    mean(bb[c("ymin", "ymax")]), mean(bb[c("xmin", "xmax")])
  )
  centroids <- sf::st_centroid(sf::st_transform(sf::st_geometry(muni_joined), aeqd))
  coords    <- sf::st_coordinates(centroids)   # matrix [x, y] in metres

  # -- Prepare vectors ---------------------------------------------------------
  cases_vec      <- as.numeric(muni_joined[[cases]])
  pop_vec        <- as.numeric(muni_joined[[population]])
  expected_vec   <- if (!is.null(expected_col)) {
    as.numeric(muni_joined[[expected_col]])
  } else {
    NULL
  }
  code_muni_vec  <- as.character(muni_joined$code_muni)

  .check_values <- function(bad, col) {
    if (any(bad))
      cli::cli_abort(
        .sscan_msg("err_bad_values", lang, col = col, n_bad = sum(bad),
                   ids = paste(utils::head(code_muni_vec[bad], 3L), collapse = ", "))
      )
  }
  .check_values(!is.finite(cases_vec) | cases_vec < 0 | sum(cases_vec) <= 0, cases)
  .check_values(!is.finite(pop_vec) | pop_vec <= 0, population)
  if (!is.null(expected_vec)) {
    .check_values(!is.finite(expected_vec) | expected_vec <= 0, expected_col)
    # The scan conditions on the total number of cases. kulldorff() truncates
    # sum(expected) to an integer: 1e-9 keeps 4483.9999... from becoming 4483
    expected_vec <- expected_vec * sum(cases_vec) / sum(expected_vec) * (1 + 1e-9)
  }

  # -- Run Kulldorff scan ------------------------------------------------------
  if (verbose)
    cli::cli_alert_info(
      .sscan_msg("step_scan", lang,
                 n_sim    = n_simulations,
                 pop_frac = max_pop_frac)
    )

  scan_result <- SpatialEpi::kulldorff(
    geo             = coords,
    cases           = cases_vec,
    population      = pop_vec,
    expected.cases  = expected_vec,
    pop.upper.bound = max_pop_frac,
    n.simulations   = as.integer(n_simulations),
    alpha.level     = alpha,
    plot            = FALSE
  )

  # -- Parse results -----------------------------------------------------------
  if (verbose) cli::cli_alert_info(.sscan_msg("step_parse", lang))

  mlc_raw <- scan_result$most.likely.cluster

  .parse_cluster <- function(cl) {
    idx      <- cl$location.IDs.included
    obs      <- cl$number.of.cases
    exp      <- cl$expected.cases
    rr       <- if (!is.null(cl$SMR)) cl$SMR else if (exp > 0) obs / exp else NA_real_
    log_lik  <- cl$log.likelihood.ratio
    p_val    <- cl$p.value

    list(
      location_ids = code_muni_vec[idx],
      observed     = as.numeric(obs),
      expected     = as.numeric(exp),
      RR           = as.numeric(rr),
      log_lik      = as.numeric(log_lik),
      p_value      = as.numeric(p_val)
    )
  }

  mlc <- .parse_cluster(mlc_raw)

  # Secondary clusters: filter to those with p < alpha
  sec_raw  <- scan_result$secondary.clusters
  sec_list <- list()
  if (length(sec_raw) > 0L) {
    for (i in seq_along(sec_raw)) {
      parsed <- .parse_cluster(sec_raw[[i]])
      if (!is.na(parsed$p_value) && parsed$p_value < alpha) {
        sec_list <- c(sec_list, list(parsed))
      }
    }
  }

  # Determine total significant cluster count
  mlc_sig   <- !is.na(mlc$p_value) && mlc$p_value < alpha
  n_sig     <- as.integer(mlc_sig) + length(sec_list)

  # -- Build data tibble -------------------------------------------------------
  in_mlc_flag <- code_muni_vec %in% mlc$location_ids

  exp_values <- if (!is.null(expected_vec)) {
    expected_vec
  } else {
    # Replicate what kulldorff uses internally: rate * pop
    total_rate <- sum(cases_vec, na.rm = TRUE) / sum(pop_vec, na.rm = TRUE)
    total_rate * pop_vec
  }

  data_tbl <- tibble::tibble(
    code_muni  = code_muni_vec,
    cases      = cases_vec,
    population = pop_vec,
    expected   = exp_values,
    in_mlc     = in_mlc_flag
  )

  # -- Verbose summary ---------------------------------------------------------
  if (verbose) {
    if (length(sec_list) == 0L)
      cli::cli_alert_warning(.sscan_msg("warn_no_secondary", lang))
    cli::cli_alert_success(
      .sscan_msg("done", lang, n_sig = n_sig, alpha = alpha)
    )
  }

  # -- Return ------------------------------------------------------------------
  structure(
    list(
      most_likely_cluster = mlc,
      secondary_clusters  = sec_list,
      n_clusters          = n_sig,
      data                = data_tbl,
      meta                = list(
        cases_col      = cases,
        population_col = population,
        expected_col   = expected_col,
        max_pop_frac   = max_pop_frac,
        n_simulations  = as.integer(n_simulations),
        alpha          = alpha,
        n_municipalities = nrow(muni_joined),
        call_time      = Sys.time()
      ),
      call = the_call
    ),
    class = c("climasus_spatial_scan", "list")
  )
}


# =============================================================================
# S3 METHODS
# =============================================================================

#' Print a climasus_spatial_scan object
#'
#' @param x A `climasus_spatial_scan` object returned by [sus_mod_spatial_scan()].
#' @param ... Unused.
#' @return `x` invisibly.
#' @export
print.climasus_spatial_scan <- function(x, ...) {
  m   <- x$meta
  mlc <- x$most_likely_cluster

  cat("\n-- climasus_spatial_scan: Kulldorff Circular Scan --\n")
  cat(sprintf("  Municipalities   : %d\n",   m$n_municipalities))
  cat(sprintf("  Cases column     : %s\n",   m$cases_col))
  cat(sprintf("  Population column: %s\n",   m$population_col))
  cat(sprintf("  Max pop. fraction: %.2f\n", m$max_pop_frac))
  cat(sprintf("  Simulations      : %d\n",   m$n_simulations))
  cat(sprintf("  Alpha            : %.3f\n", m$alpha))
  cat(sprintf("  Significant clusters: %d\n\n", x$n_clusters))

  cat("  Most-likely cluster:\n")
  cat(sprintf("    Municipalities : %d (%s%s)\n",
              length(mlc$location_ids),
              paste(utils::head(mlc$location_ids, 3L), collapse = ", "),
              if (length(mlc$location_ids) > 3L) ", ..." else ""))
  cat(sprintf("    Observed / Expected: %.1f / %.1f\n",
              mlc$observed, mlc$expected))
  cat(sprintf("    RR      : %.3f\n", mlc$RR))
  cat(sprintf("    Log-LR  : %.4f\n", mlc$log_lik))
  cat(sprintf("    p-value : %.4f\n", mlc$p_value))

  if (length(x$secondary_clusters) > 0L) {
    cat(sprintf("\n  Secondary significant clusters: %d\n",
                length(x$secondary_clusters)))
    for (i in seq_along(x$secondary_clusters)) {
      sc <- x$secondary_clusters[[i]]
      cat(sprintf("    [%d] n=%d  RR=%.3f  p=%.4f\n",
                  i, length(sc$location_ids), sc$RR, sc$p_value))
    }
  }

  cat("\n")
  invisible(x)
}


#' Summarise a climasus_spatial_scan object
#'
#' @param object A `climasus_spatial_scan` object.
#' @param ... Unused.
#' @return `object` invisibly.
#' @export
summary.climasus_spatial_scan <- function(object, ...) {
  print(object)
  cat("-- Municipality data --\n")
  print(object$data)
  invisible(object)
}
