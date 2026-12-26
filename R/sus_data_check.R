#' Check the consistency of DATASUS records before counting them
#'
#' Looks for the problems that most often distort counts and time series: hospital
#' stays billed more than once, dates outside the period, impossible dates and
#' ages, and invalid municipality codes. Nothing is changed in `df`: the result
#' is a table saying what was found and what [sus_data_aggregate()] does about it.
#'
#' @param df A `climasus_df` or a lazy Arrow table with one row per record,
#'   standardised ([sus_data_standardize()]) or not.
#' @param lang Character scalar, `"pt"` (default), `"en"` or `"es"`. Language of
#'   the result.
#' @param verbose Logical scalar, default `TRUE`. Print a summary.
#'
#' @details
#' **Long stays in SIH.** Each SIH record is a bill (AIH), not a person or a stay.
#' Long stays (psychiatry, chronic care) are billed again every month as AIH type
#' 5, repeating the original admission date. Counting them as admissions inflates
#' the counts (31% of the records of ICD-10 chapter F in Minas Gerais, 2015-2018)
#' and creates false peaks in old dates, such as 2008-01-01.
#'
#' **Billing delay in SIH.** Files are organised by billing month. Admissions of
#' the last two months requested are still incomplete, and some admissions from
#' before the first month appear, also incomplete.
#'
#' @return A tibble with one row per check: `check`, `n` (records affected), `pct`
#'   (% of the records), `status` (`"ok"`, `"corrected"`: handled by
#'   [sus_data_aggregate()], or `"review"`) and `explanation`.
#' @examples
#' \dontrun{
#' sus_data_import(uf = "MG", year = 2015, month = 1:12, system = "SIH-RD") |>
#'   sus_data_standardize() |>
#'   sus_data_check()
#' }
#' @export
sus_data_check <- function(df, lang = "pt", verbose = TRUE) {
  if (!lang %in% c("pt", "en", "es")) lang <- "pt"
  a <- .audit_records(df)
  if (is.null(a)) cli::cli_abort("{.arg df} must be a data frame or a lazy Arrow table with a date column.")
  rows <- lapply(names(a$found), function(k) {
    n <- a$found[[k]]
    tibble::tibble(
      check = .chk(k, "name", lang), n = n, pct = round(100 * n / max(a$n, 1), 2),
      status = if (n == 0) "ok" else if (k %in% c("continuation", "outside", "no_date")) "corrected" else "review",
      explanation = if (n == 0) "" else .chk(k, "why", lang)
    )
  })
  out <- dplyr::bind_rows(rows)
  late <- .incomplete_months(a$system, a$requested)
  if (length(late)) {
    out <- dplyr::bind_rows(out, tibble::tibble(
      check = .chk("late", "name", lang), n = NA_real_, pct = NA_real_, status = "review",
      explanation = glue::glue(.chk("late", "why", lang), months = paste(.fmt_ym(late), collapse = ", "))
    ))
  }
  if (verbose) {
    bad <- out[out$status != "ok", ]
    if (nrow(bad) == 0L) cli::cli_alert_success(.chk("none", "name", lang))
    for (i in seq_len(nrow(bad))) {
      txt <- paste0(bad$check[i], if (!is.na(bad$n[i])) paste0(": ", .fmt_n(bad$n[i], lang), " (", bad$pct[i], "%)"), ". ", bad$explanation[i])
      cli::cli_alert_warning("{txt}")
    }
  }
  out
}

# -- shared with sus_data_aggregate() -------------------------------------------

.principal_labels <- c("1", "01", "Principal", "Main")
.ident_cols <- c("identificador_aih", "aih_type_identifier", "identificador_tipo_aih", "IDENT")

.fmt_n <- function(n, lang) format(n, big.mark = if (lang == "en") "," else ".", decimal.mark = if (lang == "en") "." else ",", scientific = FALSE, trim = TRUE)
.fmt_ym <- function(ym) sprintf("%02d/%04d", ym %% 100L, ym %/% 100L)
.fmt_months <- function(ym) {
  ym <- sort(ym)
  paste0(paste(.fmt_ym(utils::head(ym, 6L)), collapse = ", "), if (length(ym) > 6L) paste0(" ... ", .fmt_ym(max(ym))))
}
.next_ym <- function(ym, k) { m <- (ym %/% 100L) * 12L + ym %% 100L - 1L + k; (m %/% 12L) * 100L + m %% 12L + 1L }

#' Months requested in sus_data_import(), as YYYYMM
#' @keywords internal
#' @noRd
.requested_months <- function(year, month = NULL) {
  g <- expand.grid(m = as.integer(month %||% 1:12), y = as.integer(year))
  sort(unique(g$y * 100L + g$m))
}

#' SIH months whose admissions are still being billed in months not requested
#' @keywords internal
#' @noRd
.incomplete_months <- function(system, requested) {
  if (!grepl("^SIH", system %||% "") || !length(requested)) return(integer(0))
  requested[!(.next_ym(requested, 1L) %in% requested & .next_ym(requested, 2L) %in% requested)]
}

.first_col <- function(cols, candidates) {
  hit <- candidates[candidates %in% cols]
  if (length(hit)) hit[[1L]] else NULL
}

#' Count problems in record-level data, in one pass (lazy inputs stay lazy)
#' @keywords internal
#' @noRd
.audit_records <- function(df, date_col = NULL) {
  meta <- if (is.data.frame(df)) attr(df, "sus_meta") else .lazy_meta(df)
  cols <- names(df)
  system <- meta$system %||% if (any(.ident_cols %in% cols)) "SIH" else ""
  auto_date <- is.null(date_col)
  if (auto_date) date_col <- tryCatch(detect_date_column_from_names(cols, system), error = function(e) NULL)
  if (is.null(date_col) || !date_col %in% cols) return(NULL)
  ident <- .first_col(cols, .ident_cols)
  birth <- .first_col(cols, c("data_nascimento", "birth_date", "fecha_nacimiento", "NASC", "DTNASC"))
  if (identical(birth, date_col)) birth <- NULL
  out_col <- .first_col(cols, c("data_saida", "discharge_date", "fecha_salida", "DT_SAIDA"))
  age <- .first_col(cols, c("age_years"))
  geo <- tryCatch(resolve_geo_col(cols, system), error = function(e) NULL)
  if (length(geo) != 1L || is.na(geo) || !geo %in% cols) geo <- NULL
  requested <- meta$requested
  today <- Sys.Date(); oldest <- as.Date("1979-01-01")

  # each check is a yes/no column, added up afterwards; a missing answer is not a finding
  d <- rlang::expr(as.Date(.data[[!!date_col]]))
  ex <- list(
    no_date = rlang::expr(is.na((!!d))),
    impossible_date = rlang::expr(((!!d) > !!today) | ((!!d) < !!oldest))
  )
  if (!is.null(ident)) {
    ex$continuation <- rlang::expr(!(as.character(.data[[!!ident]]) %in% !!.principal_labels) & !is.na(.data[[!!ident]]))
  }
  if (auto_date && length(requested)) {
    ex$outside <- rlang::expr(!((lubridate::year((!!d)) * 100 + lubridate::month((!!d))) %in% !!as.numeric(requested)) & !is.na((!!d)))
  }
  if (!is.null(ex$outside) && !is.null(ex$continuation)) {
    ex$outside_new <- rlang::expr((!!ex$outside) & !(!!ex$continuation)) # not already removed as continuation
  }
  if (!is.null(birth))   ex$birth_after <- rlang::expr(as.Date(.data[[!!birth]]) > (!!d))
  if (!is.null(out_col)) ex$discharge_before <- rlang::expr(as.Date(.data[[!!out_col]]) < (!!d))
  if (!is.null(age))     ex$age <- rlang::expr(.data[[!!age]] < 0 | .data[[!!age]] > 120)
  if (!is.null(geo)) {
    g <- rlang::expr(as.character(.data[[!!geo]]))
    ex$municipality <- rlang::expr(is.na((!!g)) | !grepl("^[1-5][0-9]{5,6}$", (!!g)) | grepl("^[1-5][0-9]0000", (!!g)))
  }

  x <- if (is.data.frame(df)) dplyr::as_tibble(df) else dplyr::ungroup(df)
  run <- function(e) {
    flags <- dplyr::transmute(x, !!!e)
    as.list(as.data.frame(dplyr::collect(dplyr::summarise(
      flags, n = dplyr::n(),
      dplyr::across(dplyr::all_of(names(e)), ~ sum(as.integer(.x), na.rm = TRUE))
    ))))
  }
  # one pass; if a column has an unexpected type, try the checks one at a time
  res <- tryCatch(run(ex), error = function(e) {
    one <- lapply(names(ex), function(k) tryCatch(run(ex[k]), error = function(e) NULL))
    out <- Reduce(c, one)
    out[!duplicated(names(out))]
  })
  if (is.null(res$n)) return(NULL)
  list(n = as.numeric(res$n), found = lapply(res[setdiff(names(res), c("n", "outside_new"))], as.numeric),
       outside_new = as.numeric(res$outside_new %||% res$outside %||% 0),
       system = system, date_col = date_col, ident = ident, requested = if (auto_date) requested)
}

.tag_warn <- function(...) warning("[METODOLOGIA] ", ..., call. = FALSE)

#' Rules applied before counting records, each one reported
#'
#' Corrected: continuation bills of long stays (not new admissions) and records
#' outside the period requested in the import (only a fraction of those months is
#' in the files). Everything else is only reported: it may be real.
#' @keywords internal
#' @noRd
.prepare_records <- function(df, fun, date_col, count_continuations, period, lang) {
  meta <- if (is.data.frame(df)) attr(df, "sus_meta") else .lazy_meta(df)
  if (!is_stage_at_least(meta$stage %||% "import", "stand") || meta$stage %in% c("aggregate", "climate", "census")) return(df)
  counting <- identical(fun, "count")
  a <- .audit_records(df, date_col)
  if (is.null(a)) return(df)
  f <- a$found
  has <- function(k) isTRUE(f[[k]] > 0)
  say <- function(k, n) paste0(.fmt_n(n, lang), " (", .fmt_n(round(100 * n / max(a$n, 1), 1), lang), "%) ", glue::glue(.chk(k, "did", lang)))
  history <- character(0)
  orig_class <- class(df)

  if (counting && grepl("^SIH", a$system)) {
    if (is.null(a$ident)) {
      .tag_warn(.chk("no_ident", "why", lang))
    } else if (has("continuation") && !isTRUE(count_continuations)) {
      df <- dplyr::filter(df, as.character(.data[[a$ident]]) %in% !!.principal_labels | is.na(.data[[a$ident]]))
      .tag_warn(say("continuation", f$continuation))
      f$outside <- a$outside_new
      history <- c(history, sprintf("Removed %s continuation bills of long stays (AIH type 3/5)", f$continuation))
    }
  }
  d <- rlang::expr(as.Date(.data[[!!a$date_col]]))
  if (!is.null(period) && !identical(period, "all")) {
    p <- tryCatch(as.Date(period), error = function(e) NULL)
    if (length(p) == 1L) p <- c(p, Sys.Date())
    if (length(p) != 2L || anyNA(p) || p[2] < p[1]) cli::cli_abort("{.arg period} must be c(start, end), \"all\" or NULL.")
    df <- dplyr::filter(df, !!d >= !!p[1], !!d <= !!p[2])
    history <- c(history, sprintf("Kept records from %s to %s", p[1], p[2]))
  } else if (is.null(period) && has("outside")) {
    ym <- as.numeric(a$requested)
    df <- dplyr::filter(df, (lubridate::year(!!d) * 100L + lubridate::month(!!d)) %in% !!ym)
    .tag_warn(say("outside", f$outside))
    history <- c(history, sprintf("Removed %s records outside the requested period", f$outside))
  }
  for (k in c("no_date", "impossible_date", "birth_after", "discharge_before", "age", "municipality")) {
    if (has(k)) .tag_warn(say(k, f[[k]]))
  }
  late <- .incomplete_months(a$system, a$requested)
  if (length(late) && !is.null(period) && !identical(period, "all")) {
    lim <- as.integer(format(as.Date(c(period[1], if (length(period) > 1L) period[2] else Sys.Date())), "%Y%m"))
    late <- late[late >= lim[1] & late <= lim[2]] # only months that are in the series
  }
  if (length(late) && counting) {
    .tag_warn(glue::glue(.chk("late", "why", lang), months = paste(.fmt_ym(late), collapse = ", ")))
  }
  if (length(history)) {
    class(df) <- unique(c(intersect(orig_class, c("climasus_dataset", "climasus_df")), class(df)))
    attr(df, "sus_meta") <- meta
    for (h in history) df <- sus_meta(df, add_history = h)
  }
  df
}

#' Add dates and municipalities without records to an aggregated table
#'
#' @param period As in [sus_data_aggregate()].
#' @keywords internal
#' @noRd
.complete_counts <- function(out, time_unit, group_by, fill, period, lang, verbose) {
  meta <- attr(out, "sus_meta")
  tab  <- dplyr::as_tibble(out)
  attr(tab, "sus_meta") <- NULL
  tab$date <- as.Date(tab$date)
  geo  <- resolve_geo_col(names(tab), meta$system)
  keys <- intersect(unique(c(group_by, geo)), names(tab))
  vals <- setdiff(names(tab), c("date", keys))

  # -- dates: the study period, restricted to the months that were imported
  requested <- meta$requested
  days <- function(a, b) {
    b <- min(as.Date(b), Sys.Date())
    if (as.Date(a) > b) as.Date(character(0)) else seq(as.Date(a), b, by = "day")
  }
  if (!is.null(period) && !identical(period, "all")) {
    p <- as.Date(period)
    dates <- days(p[1], if (length(p) > 1L) p[2] else Sys.Date())
  } else if (length(requested)) {
    first <- as.Date(sprintf("%s01", range(requested)), "%Y%m%d")
    dates <- days(first[1], seq(first[2], by = "month", length.out = 2L)[2L] - 1L)
  } else {
    .tag_warn(.chk("no_period", "why", lang))
    dates <- days(min(tab$date), max(tab$date))
  }
  if (length(requested)) dates <- dates[as.integer(format(dates, "%Y%m")) %in% requested]
  dates <- if (time_unit == "season") get_brazilian_season_start(dates) else lubridate::floor_date(dates, unit = time_unit)
  dates <- sort(unique(c(as.Date(dates), tab$date)))

  # -- groups: columns that describe the place go with it; the others (sex, age
  # group...) are crossed with every place
  groups <- NULL
  added  <- 0L
  if (length(keys)) {
    is_place <- keys %in% geo | grepl("munic|(^|_)(uf|cep|muni|estado|state|regiao|region)(_|$)", keys, ignore.case = TRUE)
    places <- dplyr::distinct(tab[keys[is_place]])
    others <- dplyr::distinct(tab[keys[!is_place]])
    if (length(geo) && geo %in% keys) {
      if (length(meta$municipalities)) {
        seen <- as.character(places[[geo]])
        new  <- setdiff(as.character(meta$municipalities), substr(seen, 1L, 6L))
        if (length(new) && mean(nchar(seen) == 7L) > 0.5) new <- .codes7(new)
        added <- length(new)
        extra <- tibble::tibble(x = if (is.numeric(places[[geo]])) as.numeric(new) else new)
        names(extra) <- geo
        places <- dplyr::bind_rows(places, extra)
      } else {
        .tag_warn(.chk("only_cases", "why", lang))
      }
    }
    groups <- if (!any(is_place)) others else if (all(is_place)) places else tidyr::expand_grid(places, others)
    n <- as.numeric(nrow(groups)) * length(dates)
    if (n > 3e7) {
      .tag_warn(glue::glue(.chk("too_big", "why", lang), n = .fmt_n(n, lang)))
      groups <- dplyr::distinct(tab[keys])
      added <- 0L
    }
  }

  grid <- if (is.null(groups)) tibble::tibble(date = dates) else tidyr::expand_grid(date = dates, groups)
  tab$.seen <- TRUE
  full  <- dplyr::left_join(grid, tab, by = c("date", keys))
  blank <- is.na(full$.seen)
  if (!is.na(fill)) for (v in vals) full[[v]][blank] <- fill
  full <- dplyr::arrange(full[names(out)], dplyr::across(dplyr::all_of(c("date", keys))))

  if (verbose) {
    n1 <- .fmt_n(sum(blank), lang)
    n2 <- added
    cli::cli_alert_info(switch(lang,
      en = "{n1} date/group combinations without records added; {n2} municipalities with no case included.",
      es = "{n1} combinaciones de fecha/grupo sin registros agregadas; {n2} municipios sin ningun caso incluidos.",
      "{n1} combinacoes de data/grupo sem registro acrescentadas; {n2} municipios sem nenhum caso incluidos."))
  }
  meta$temporal$start <- min(dates)
  meta$temporal$end   <- max(dates)
  full <- new_climasus_df(full, meta)
  sus_meta(full, add_history = sprintf(
    "Completed %d rows without records (%s to %s; %d municipalities with no case)", sum(blank), min(dates), max(dates), added))
}

.municipality_table <- function(cache_dir = "~/.climasus4r_cache/spatial") {
  f <- file.path(path.expand(cache_dir), "municipio_meta.parquet")
  if (!file.exists(f)) return(NULL) # not worth a download just to check codes
  tryCatch(as.data.frame(arrow::read_parquet(f)), error = function(e) NULL)
}

.codes7 <- function(codes6) {
  m <- .municipality_table()
  if (is.null(m)) return(codes6)
  full <- as.character(m$municipio)[match(codes6, substr(as.character(m$municipio), 1L, 6L))]
  ifelse(is.na(full), codes6, full)
}

.uf_prefix <- c(RO = "11", AC = "12", AM = "13", RR = "14", PA = "15", AP = "16", TO = "17", MA = "21", PI = "22",
  CE = "23", RN = "24", PB = "25", PE = "26", AL = "27", SE = "28", BA = "29", MG = "31", ES = "32", RJ = "33",
  SP = "35", PR = "41", SC = "42", RS = "43", MS = "50", MT = "51", GO = "52", DF = "53")

#' Municipalities of the study after a filter, as 6-digit codes
#'
#' Kept in the metadata so that those without any case can appear as zero. Codes
#' that do not exist are reported and left out: a typo is not a place with no case.
#' @keywords internal
#' @noRd
.study_municipalities <- function(codes, region, previous, cache_dir, lang) {
  out <- previous
  if (length(codes)) {
    out <- unique(substr(as.character(codes), 1L, 6L))
    m <- .municipality_table(cache_dir)
    if (!is.null(m)) {
      bad <- setdiff(out, substr(as.character(m$municipio), 1L, 6L))
      if (length(bad)) {
        .tag_warn(glue::glue(.chk("unknown_muni", "why", lang), codes = paste(utils::head(bad, 10L), collapse = ", ")))
        out <- setdiff(out, bad)
      }
    }
    if (length(previous)) out <- intersect(out, previous)
  }
  if (length(out) && length(region)) {
    uf <- unique(unlist(lapply(region, translate_input_arrow)))
    out <- out[substr(out, 1L, 2L) %in% c(.uf_prefix[uf], uf)]
  }
  out
}

#' Days far above the days around them: outbreak, disaster or registration default
#' @keywords internal
#' @noRd
.warn_spikes <- function(agg, time_unit, value, lang) {
  if (!identical(time_unit, "day") || !value %in% names(agg)) return(invisible())
  tot <- tapply(agg[[value]], as.character(agg$date), sum, na.rm = TRUE)
  tot <- tot[order(names(tot))]
  if (length(tot) < 60L) return(invisible())
  usual <- as.numeric(stats::runmed(as.numeric(tot), 31L))
  odd <- which(tot >= 50 & tot >= 5 * pmax(usual, 1))
  if (!length(odd)) return(invisible())
  top <- utils::head(odd[order(-tot[odd])], 3L)
  day <- as.Date(names(tot)[top])
  days <- paste0(format(day, if (lang == "en") "%Y-%m-%d" else "%d/%m/%Y"), " (", .fmt_n(as.numeric(tot[top]), lang), ")")
  .tag_warn(glue::glue(.chk("spike", "why", lang), n = length(odd), days = paste(days, collapse = ", ")))
  invisible()
}

.chk <- function(key, what, lang) {
  e <- .chk_text[[key]][[what]]
  e[[lang]] %||% e[["pt"]]
}

.chk_text <- list(
  none = list(name = c(pt = "Nenhum problema encontrado nas verifica\u00e7\u00f5es.", en = "No problem found in the checks.", es = "No se encontraron problemas en las verificaciones.")),
  continuation = list(
    name = c(pt = "Cobran\u00e7as repetidas de interna\u00e7\u00e3o longa (AIH de continua\u00e7\u00e3o)", en = "Repeated bills of long stays (continuation AIH)", es = "Cobros repetidos de internaci\u00f3n larga (AIH de continuaci\u00f3n)"),
    why = c(pt = "A mesma interna\u00e7\u00e3o \u00e9 cobrada de novo a cada m\u00eas, com a data original. N\u00e3o s\u00e3o interna\u00e7\u00f5es novas: ficam fora da contagem.", en = "The same stay is billed again every month with the original date. They are not new admissions: they are left out of the count.", es = "La misma internaci\u00f3n se cobra de nuevo cada mes, con la fecha original. No son internaciones nuevas: quedan fuera del conteo."),
    did = c(pt = "registros s\u00e3o cobran\u00e7as mensais repetidas de interna\u00e7\u00f5es longas (AIH de continua\u00e7\u00e3o) e n\u00e3o foram contados como novas interna\u00e7\u00f5es.", en = "records are repeated monthly bills of long stays (continuation AIH) and were not counted as new admissions.", es = "registros son cobros mensuales repetidos de internaciones largas (AIH de continuaci\u00f3n) y no se contaron como nuevas internaciones.")),
  outside = list(
    name = c(pt = "Data fora do per\u00edodo pedido", en = "Date outside the requested period", es = "Fecha fuera del per\u00edodo pedido"),
    why = c(pt = "Os arquivos trazem s\u00f3 uma parte desses meses, ent\u00e3o a contagem deles seria falsa: ficam fora.", en = "The files hold only part of those months, so their counts would be false: they are left out.", es = "Los archivos traen solo una parte de esos meses, por lo que su conteo ser\u00eda falso: quedan fuera."),
    did = c(pt = "registros t\u00eam data fora do per\u00edodo pedido no download e foram retirados (esses meses est\u00e3o incompletos nos arquivos).", en = "records are dated outside the period requested in the import and were removed (those months are incomplete in the files).", es = "registros tienen fecha fuera del per\u00edodo pedido en la descarga y fueron retirados (esos meses est\u00e1n incompletos en los archivos).")),
  no_date = list(
    name = c(pt = "Sem data ou data ileg\u00edvel", en = "Missing or unreadable date", es = "Sin fecha o fecha ilegible"),
    why = c(pt = "N\u00e3o h\u00e1 como situar no tempo: ficam fora da s\u00e9rie.", en = "They cannot be placed in time: left out of the series.", es = "No se pueden situar en el tiempo: quedan fuera de la serie."),
    did = c(pt = "registros sem data leg\u00edvel ficaram fora da s\u00e9rie.", en = "records without a readable date were left out of the series.", es = "registros sin fecha legible quedaron fuera de la serie.")),
  impossible_date = list(
    name = c(pt = "Data imposs\u00edvel (futura ou antes de 1979)", en = "Impossible date (future or before 1979)", es = "Fecha imposible (futura o antes de 1979)"),
    why = c(pt = "Prov\u00e1vel erro de digita\u00e7\u00e3o. Confira ou restrinja o per\u00edodo.", en = "Probably a typing error. Check them or restrict the period.", es = "Probable error de digitaci\u00f3n. Verifique o restrinja el per\u00edodo."),
    did = c(pt = "registros t\u00eam data imposs\u00edvel (futura ou antes de 1979). Confira a origem.", en = "records have an impossible date (future or before 1979). Check the source.", es = "registros tienen fecha imposible (futura o antes de 1979). Verifique el origen.")),
  birth_after = list(
    name = c(pt = "Nascimento depois do evento", en = "Birth after the event", es = "Nacimiento despu\u00e9s del evento"),
    why = c(pt = "Uma das duas datas est\u00e1 errada; a idade n\u00e3o \u00e9 confi\u00e1vel.", en = "One of the two dates is wrong; the age is not reliable.", es = "Una de las dos fechas est\u00e1 mal; la edad no es confiable."),
    did = c(pt = "registros t\u00eam nascimento depois do evento; a idade deles n\u00e3o \u00e9 confi\u00e1vel.", en = "records have a birth date after the event; their age is not reliable.", es = "registros tienen nacimiento despu\u00e9s del evento; su edad no es confiable.")),
  discharge_before = list(
    name = c(pt = "Sa\u00edda antes da interna\u00e7\u00e3o", en = "Discharge before admission", es = "Salida antes del ingreso"),
    why = c(pt = "Uma das duas datas est\u00e1 errada.", en = "One of the two dates is wrong.", es = "Una de las dos fechas est\u00e1 mal."),
    did = c(pt = "registros t\u00eam sa\u00edda antes da interna\u00e7\u00e3o. Confira a origem.", en = "records have a discharge before the admission. Check the source.", es = "registros tienen salida antes del ingreso. Verifique el origen.")),
  age = list(
    name = c(pt = "Idade imposs\u00edvel (menos de 0 ou mais de 120 anos)", en = "Impossible age (under 0 or over 120)", es = "Edad imposible (menos de 0 o m\u00e1s de 120 a\u00f1os)"),
    why = c(pt = "Afeta an\u00e1lises por faixa et\u00e1ria.", en = "Affects analyses by age group.", es = "Afecta an\u00e1lisis por grupo de edad."),
    did = c(pt = "registros t\u00eam idade imposs\u00edvel; confira antes de analisar por faixa et\u00e1ria.", en = "records have an impossible age; check before analysing by age group.", es = "registros tienen edad imposible; verifique antes de analizar por grupo de edad.")),
  municipality = list(
    name = c(pt = "Munic\u00edpio ignorado ou inv\u00e1lido", en = "Unknown or invalid municipality", es = "Municipio ignorado o inv\u00e1lido"),
    why = c(pt = "N\u00e3o aparecem em mapas nem se ligam ao clima do munic\u00edpio.", en = "They do not appear on maps or link to the municipality's climate.", es = "No aparecen en mapas ni se vinculan al clima del municipio."),
    did = c(pt = "registros t\u00eam munic\u00edpio ignorado ou inv\u00e1lido e n\u00e3o entrar\u00e3o em mapas nem na liga\u00e7\u00e3o com o clima.", en = "records have an unknown or invalid municipality and will not enter maps or the link to climate.", es = "registros tienen municipio ignorado o inv\u00e1lido y no entrar\u00e1n en mapas ni en el v\u00ednculo con el clima.")),
  late = list(
    name = c(pt = "Meses ainda incompletos por atraso de faturamento", en = "Months still incomplete due to billing delay", es = "Meses a\u00fan incompletos por atraso de facturaci\u00f3n"),
    why = c(pt = "Interna\u00e7\u00f5es de {months} est\u00e3o incompletas: parte s\u00f3 \u00e9 faturada nos dois meses seguintes, que n\u00e3o foram baixados. A queda no fim da s\u00e9rie n\u00e3o \u00e9 real; baixe os meses seguintes ou desconsidere esses.", en = "Admissions of {months} are incomplete: part of them is billed only in the next two months, which were not downloaded. The drop at the end of the series is not real; download the next months or disregard these.", es = "Las internaciones de {months} est\u00e1n incompletas: parte se factura en los dos meses siguientes, que no se descargaron. La ca\u00edda al final de la serie no es real; descargue los meses siguientes o descarte estos.")),
  lost = list(why = c(pt = "Sem dados para {months}: o download falhou ou o DATASUS ainda n\u00e3o publicou. Esses meses ficam fora da s\u00e9rie; n\u00e3o s\u00e3o zero casos.", en = "No data for {months}: the download failed or DATASUS has not published them yet. Those months stay out of the series; they are not zero cases.", es = "Sin datos para {months}: la descarga fall\u00f3 o el DATASUS a\u00fan no los public\u00f3. Esos meses quedan fuera de la serie; no son cero casos.")),
  only_cases = list(why = c(pt = "A s\u00e9rie s\u00f3 tem munic\u00edpios com pelo menos um caso. Para incluir os que n\u00e3o tiveram nenhum, escolha os munic\u00edpios do estudo no filtro demogr\u00e1fico ou no download.", en = "The series only has municipalities with at least one case. To include those with none, choose the study municipalities in the demographic filter or in the import.", es = "La serie solo tiene municipios con al menos un caso. Para incluir los que no tuvieron ninguno, elija los municipios del estudio en el filtro demogr\u00e1fico o en la descarga.")),
  no_period = list(why = c(pt = "Os dados n\u00e3o dizem qual per\u00edodo foi baixado: os zeros v\u00e3o s\u00f3 da primeira \u00e0 \u00faltima data com casos. Informe o per\u00edodo do estudo para completar o in\u00edcio e o fim.", en = "The data does not say which period was imported: zeros go only from the first to the last date with cases. Give the study period to complete the start and the end.", es = "Los datos no indican qu\u00e9 per\u00edodo se descarg\u00f3: los ceros van solo de la primera a la \u00faltima fecha con casos. Indique el per\u00edodo del estudio para completar el inicio y el final.")),
  too_big = list(why = c(pt = "Completar todas as combina\u00e7\u00f5es de grupo daria {n} linhas; foram usadas s\u00f3 as combina\u00e7\u00f5es que j\u00e1 aparecem nos dados.", en = "Completing every combination of groups would give {n} rows; only the combinations already in the data were used.", es = "Completar todas las combinaciones de grupos dar\u00eda {n} filas; se usaron solo las combinaciones que ya aparecen en los datos.")),
  unknown_muni = list(why = c(pt = "C\u00f3digos de munic\u00edpio que n\u00e3o existem no IBGE, ignorados: {codes}. Confira a digita\u00e7\u00e3o.", en = "Municipality codes that do not exist in IBGE, ignored: {codes}. Check the typing.", es = "C\u00f3digos de municipio que no existen en el IBGE, ignorados: {codes}. Verifique la digitaci\u00f3n.")),
  short_lag = list(why = c(pt = "Os {n} primeiros dias ficaram sem todas as defasagens, porque o clima come\u00e7a tarde. Inclua o ano anterior nos dados de clima.", en = "The first {n} days lack some lags, because the climate data starts too late. Include the previous year in the climate data.", es = "Los primeros {n} d\u00edas quedaron sin todos los rezagos, porque el clima empieza tarde. Incluya el a\u00f1o anterior en los datos de clima.")),
  many_rows = list(why = c(pt = "H\u00e1 v\u00e1rias linhas por data (munic\u00edpios ou grupos). Este m\u00e9todo espera uma s\u00e9rie \u00fanica, com uma linha por data: agregue a regi\u00e3o ou filtre um munic\u00edpio antes, ou o resultado ser\u00e1 incorreto.", en = "There are several rows per date (municipalities or groups). This method expects a single series, with one row per date: aggregate the region or filter one municipality first, or the result will be incorrect.", es = "Hay varias filas por fecha (municipios o grupos). Este m\u00e9todo espera una serie \u00fanica, con una fila por fecha: agregue la regi\u00f3n o filtre un municipio antes, o el resultado ser\u00e1 incorrecto.")),
  no_ident = list(why = c(pt = "Sem a coluna do tipo de AIH (identificador_aih) n\u00e3o d\u00e1 para separar cobran\u00e7as repetidas de interna\u00e7\u00f5es longas; a contagem pode estar inflada, sobretudo em sa\u00fade mental.", en = "Without the AIH type column (aih_type_identifier), repeated bills of long stays cannot be told apart; counts may be inflated, especially in mental health.", es = "Sin la columna del tipo de AIH (identificador_tipo_aih) no se pueden separar cobros repetidos de internaciones largas; el conteo puede estar inflado, sobre todo en salud mental.")),
  spike = list(why = c(pt = "{n} dia(s) com total muito acima dos dias vizinhos: {days}. Pode ser surto ou desastre real, ou data preenchida por padr\u00e3o. Confira antes de modelar.", en = "{n} day(s) with a total far above the surrounding days: {days}. It may be a real outbreak or disaster, or a default date. Check before modelling.", es = "{n} d\u00eda(s) con total muy superior a los d\u00edas vecinos: {days}. Puede ser un brote o desastre real, o una fecha predeterminada. Verifique antes de modelar."))
)
