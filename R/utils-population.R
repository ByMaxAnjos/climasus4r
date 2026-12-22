# =============================================================================
# utils-population.R (internal)
# Resident population by municipality and age group (IBGE Censuses 2010, 2022)
# interpolated to the study years. Denominator for rates and offsets.
# =============================================================================

# Five-year age groups and their SIDRA category codes in each Census table.
# Census 2010: table 200, classification c58 ("Grupo de idade").
# Census 2022: table 9514, classification c287 ("Idade").
.pop_age_groups <- data.frame(
  lo    = c(seq(0, 95, by = 5), 100),
  hi    = c(seq(4, 99, by = 5), Inf),
  c2010 = c(1140, 1141, 1142, 1143, 1144, 1145, 1146, 1147, 1148, 1149, 1150,
            1151, 1152, 1153, 1154, 1155, 6802, 6803, 92963, 92964, 92965),
  c2022 = c(93070, 93084, 93085, 93086, 93087, 93088, 93089, 93090, 93091,
            93092, 93093, 93094, 93095, 93096, 93097, 93098, 49108, 49109,
            60040, 60041, 6653)
)

.pop_uf_codes <- c(
  AC = 12L, AL = 27L, AP = 16L, AM = 13L, BA = 29L, CE = 23L, DF = 53L,
  ES = 32L, GO = 52L, MA = 21L, MT = 51L, MS = 50L, MG = 31L, PA = 15L,
  PB = 25L, PR = 41L, PE = 26L, PI = 22L, RJ = 33L, RN = 24L, RS = 43L,
  RO = 11L, RR = 14L, SC = 42L, SP = 35L, SE = 28L, TO = 17L
)

.pop_labels <- list(
  header = list(
    pt = "climasus4r - Populacao por idade (Censos IBGE 2010 e 2022)",
    en = "climasus4r - Population by age (IBGE Censuses 2010 and 2022)",
    es = "climasus4r - Poblacion por edad (Censos IBGE 2010 y 2022)"
  ),
  age = list(
    pt = "Faixa etaria: {age_txt}",
    en = "Age range: {age_txt}",
    es = "Rango de edad: {age_txt}"
  ),
  all_ages = list(pt = "todas as idades", en = "all ages", es = "todas las edades"),
  fetching = list(
    pt = "Baixando {census} (SIDRA tabela {tab}) para UF {uf}...",
    en = "Downloading {census} (SIDRA table {tab}) for UF {uf}...",
    es = "Descargando {census} (SIDRA tabla {tab}) para UF {uf}..."
  ),
  cache_hit = list(
    pt = "Cache: {census}, UF {uf}",
    en = "Cache: {census}, UF {uf}",
    es = "Cache: {census}, UF {uf}"
  ),
  extrapolate = list(
    pt = "Ano(s) fora de 2010-2022 ({yrs}): populacao extrapolada linearmente.",
    en = "Year(s) outside 2010-2022 ({yrs}): population linearly extrapolated.",
    es = "Ano(s) fuera de 2010-2022 ({yrs}): poblacion extrapolada linealmente."
  ),
  missing_2010 = list(
    pt = "{n} municipio(s) sem dado em 2010 (criados depois): usado o valor de 2022.",
    en = "{n} municipality(ies) without 2010 data (created later): 2022 value used.",
    es = "{n} municipio(s) sin dato en 2010 (creados despues): se usa el valor de 2022."
  ),
  done = list(
    pt = "{n} municipios; populacao {what}.",
    en = "{n} municipalities; {what} population.",
    es = "{n} municipios; poblacion {what}."
  ),
  what_mean = list(pt = "media do periodo", en = "period-mean", es = "media del periodo"),
  what_year = list(pt = "por ano", en = "yearly", es = "por ano"),
  err_age = list(
    pt = "{.arg age_range} deve ser {.code c(min, max)} com min multiplo de 5 e max = multiplo de 5 menos 1 (ex.: 4, 64) ou {.code Inf}. Recebido: {age_txt}.",
    en = "{.arg age_range} must be {.code c(min, max)} with min a multiple of 5 and max a multiple of 5 minus 1 (e.g. 4, 64) or {.code Inf}. Got: {age_txt}.",
    es = "{.arg age_range} debe ser {.code c(min, max)} con min multiplo de 5 y max = multiplo de 5 menos 1 (ej.: 4, 64) o {.code Inf}. Recibido: {age_txt}."
  ),
  err_uf = list(
    pt = "UF invalida: {.val {bad}}. Use siglas (ex.: {.val SP}) ou codigos IBGE (ex.: {.val 35}).",
    en = "Invalid UF: {.val {bad}}. Use abbreviations (e.g. {.val SP}) or IBGE codes (e.g. {.val 35}).",
    es = "UF invalida: {.val {bad}}. Use siglas (ej.: {.val SP}) o codigos IBGE (ej.: {.val 35})."
  ),
  err_api = list(
    pt = "Falha ao consultar a API SIDRA do IBGE ({census}, UF {uf}): {err}",
    en = "Failed to query the IBGE SIDRA API ({census}, UF {uf}): {err}",
    es = "Fallo al consultar la API SIDRA del IBGE ({census}, UF {uf}): {err}"
  )
)

# Returns the raw template; cli interpolates {var} and {.arg x} markup in the
# calling frame, so pass it straight to cli::cli_*().
.popl <- function(key, lang) {
  .pop_labels[[key]][[lang]] %||% .pop_labels[[key]][["en"]]
}

#' Resident population by municipality and age group (internal)
#'
#' Builds the population of each municipality for an age range from the 2010
#' (SIDRA table 200) and 2022 (SIDRA table 9514) Brazilian Censuses, linearly
#' interpolated to `years`: \eqn{P_y = P_{2010} + (P_{2022} - P_{2010})(y - 2010)/12}.
#' Years outside 2010-2022 are extrapolated (floored at zero). Municipalities
#' created after 2010 use their 2022 value. Used as the denominator of
#' age-specific rates by [sus_data_plot_aggregate_map()] (`age_range`).
#'
#' @param uf States, abbreviations (`"SP"`) or IBGE codes (`35`); `NULL` = all.
#' @param age_range `NULL` (all ages) or `c(min, max)` in years, ends inclusive,
#'   aligned to the five-year Census groups (`min` multiple of 5; `max` a
#'   multiple of 5 minus 1 or `Inf`; `max >= 100` is treated as `Inf`).
#' @param years Integer vector of study years.
#' @param by_year `FALSE`: mean population over `years` per municipality;
#'   `TRUE`: one row per municipality and year.
#' @return Tibble with `code_muni` (7 digits), `pop` and, if `by_year`, `year`.
#' @keywords internal
#' @noRd
.sus_population_age <- function(
    uf,
    age_range = NULL,
    years     = 2010:2019,
    by_year   = FALSE,
    use_cache = TRUE,
    cache_dir = "~/.climasus4r_cache/census",
    lang      = "pt",
    verbose   = TRUE
) {
  rlang::check_installed("jsonlite", reason = "to query the IBGE SIDRA API")
  if (!lang %in% c("pt", "en", "es")) lang <- "pt"

  # -- UF ----------------------------------------------------------------------
  if (is.null(uf)) uf <- names(.pop_uf_codes)
  uf_codes <- vapply(as.character(uf), function(u) {
    u <- toupper(trimws(u))
    if (u %in% names(.pop_uf_codes)) return(.pop_uf_codes[[u]])
    if (suppressWarnings(as.integer(u)) %in% .pop_uf_codes) return(as.integer(u))
    NA_integer_
  }, integer(1))
  if (anyNA(uf_codes)) {
    bad <- as.character(uf)[is.na(uf_codes)]
    cli::cli_abort(.popl("err_uf", lang))
  }
  uf_codes <- unique(uf_codes)

  # -- Age groups ----------------------------------------------------------------
  if (is.null(age_range)) {
    age_txt <- .popl("all_ages", lang)
    codes   <- list(c2010 = 0, c2022 = 100362)   # SIDRA "Total" category
  } else {
    age_txt <- paste(age_range, collapse = "-")
    ok <- is.numeric(age_range) && length(age_range) == 2L &&
      !anyNA(age_range) && age_range[1] >= 0 && age_range[1] <= age_range[2]
    if (ok) {
      lo <- age_range[1]
      hi <- if (age_range[2] >= 100) Inf else age_range[2]
      ok <- lo %% 5 == 0 && (is.infinite(hi) || (hi + 1) %% 5 == 0)
    }
    if (!ok) cli::cli_abort(.popl("err_age", lang))
    g <- .pop_age_groups[.pop_age_groups$lo >= lo & .pop_age_groups$hi <= hi, ]
    codes <- list(c2010 = g$c2010, c2022 = g$c2022)
  }

  if (verbose) {
    cli::cli_h1(.popl("header", lang))
    cli::cli_alert_info(.popl("age", lang))
  }

  # -- Download (or read from cache) ---------------------------------------------
  cache_dir <- path.expand(cache_dir)
  if (use_cache) dir.create(cache_dir, recursive = TRUE, showWarnings = FALSE)

  fetch <- function(census, tab, path, ufc) {
    key  <- digest::digest(path)
    file <- file.path(cache_dir, paste0("sidra_", tab, "_", ufc, "_", key, ".rds"))
    uf <- ufc
    if (use_cache && file.exists(file)) {
      if (verbose) cli::cli_alert_success(.popl("cache_hit", lang))
      return(readRDS(file))
    }
    if (verbose) cli::cli_alert_info(.popl("fetching", lang))
    x <- tryCatch(
      jsonlite::fromJSON(utils::URLencode(
        paste0("https://apisidra.ibge.gov.br/values/", path)
      )),
      error = function(e) {
        err <- conditionMessage(e)
        cli::cli_abort(.popl("err_api", lang))
      }
    )
    x <- x[-1, , drop = FALSE]                   # first row holds field labels
    v <- suppressWarnings(as.numeric(x$V))
    v[x$V == "-"] <- 0                           # "-" means zero in SIDRA
    out <- stats::aggregate(list(pop = v), list(code_muni = x$D1C), sum)
    if (use_cache) saveRDS(out, file)
    out
  }

  per_uf <- lapply(uf_codes, function(ufc) {
    p10 <- fetch(
      "Census 2010", 200,
      sprintf("t/200/n6/in n3 %d/v/93/p/2010/c1/0/c2/0/c58/%s",
              ufc, paste(codes$c2010, collapse = ",")),
      ufc
    )
    p22 <- fetch(
      "Census 2022", 9514,
      sprintf("t/9514/n6/in n3 %d/v/93/p/2022/c2/6794/c287/%s/c286/113635",
              ufc, paste(codes$c2022, collapse = ",")),
      ufc
    )
    merge(p10, p22, by = "code_muni", all.y = TRUE,
          suffixes = c("_2010", "_2022"))
  })
  m <- do.call(rbind, per_uf)

  n_missing <- sum(is.na(m$pop_2010))
  if (n_missing > 0L) {
    n <- n_missing
    if (verbose) cli::cli_alert_warning(.popl("missing_2010", lang))
    m$pop_2010[is.na(m$pop_2010)] <- m$pop_2022[is.na(m$pop_2010)]
  }

  # -- Interpolate to the study years --------------------------------------------
  years <- sort(unique(as.integer(years)))
  out_rng <- years[years < 2010L | years > 2022L]
  if (length(out_rng) > 0L && verbose) {
    yrs <- paste(out_rng, collapse = ", ")
    cli::cli_alert_warning(.popl("extrapolate", lang))
  }

  long <- do.call(rbind, lapply(years, function(y) {
    p <- m$pop_2010 + (m$pop_2022 - m$pop_2010) * (y - 2010) / 12
    data.frame(code_muni = m$code_muni, year = y, pop = pmax(p, 0))
  }))

  res <- if (by_year) {
    long[order(long$code_muni, long$year), ]
  } else {
    stats::aggregate(list(pop = long$pop), list(code_muni = long$code_muni), mean)
  }
  res <- dplyr::as_tibble(res)

  attr(res, "age_range") <- age_range
  attr(res, "years")     <- years
  attr(res, "source")    <- "IBGE, Censo Demografico 2010 (SIDRA 200) and 2022 (SIDRA 9514); linear interpolation"

  if (verbose) {
    n    <- length(unique(res$code_muni))
    what <- .popl(if (by_year) "what_year" else "what_mean", lang)
    cli::cli_alert_success(.popl("done", lang))
  }
  res
}
