#' Filter SINAN Notifications by Final Case Classification
#'
#' Removes (or keeps only) notifications according to the final case
#' classification recorded in SINAN (`CLASSI_FIN`), so that discarded cases
#' do not enter the analysis. It works on the raw numeric codes and on the
#' labels produced by [sus_data_standardize()] (Portuguese, English or
#' Spanish), so the same call handles files of different periods: before
#' 2007 SINAN coded `1` = confirmed and `2` = discarded; from 2007 on, `5` =
#' discarded, `8` = inconclusive and `10`-`13` = confirmed (dengue variants,
#' chikungunya).
#'
#' @param df A `climasus_df`, data frame or lazy Arrow/DuckDB query containing
#'   a final-classification column.
#' @param mode Character scalar. `"exclude_discarded"` (default) drops only
#'   discarded notifications; records with missing classification are kept.
#'   `"confirmed_only"` also drops inconclusive and missing classifications.
#' @param keep Optional character vector of values (codes or labels, exactly as
#'   they appear in the column) to keep. When supplied it overrides `mode`.
#' @param class_column Character scalar or `NULL`. Name of the classification
#'   column. `NULL` (default) auto-detects among `classificacao_final`,
#'   `final_classification`, `clasificacion_final` and `CLASSI_FIN`.
#' @param lang Character scalar: `"pt"` (default), `"en"` or `"es"`.
#' @param verbose Logical scalar. Print progress messages. Default `TRUE`.
#'
#' @return The input with the filter applied (lazy inputs stay lazy). For
#'   `climasus_df` inputs the metadata is preserved and a history entry is added.
#'
#' @details
#' Matching is accent- and case-insensitive. The set of values to drop is
#' resolved from the distinct values present in the column, so no hard-coded
#' list of labels is needed per language. Raw codes `"2"` and `"5"` are treated
#' as discarded and `"8"` as inconclusive.
#'
#' @examples
#' \dontrun{
#' dengue <- sus_data_import(uf = "SP", year = 2010:2014, system = "SINAN-DENGUE") |>
#'   sus_data_clean_encoding() |>
#'   sus_data_standardize(lang = "pt") |>
#'   sus_data_filter_classification()
#' }
#'
#' @seealso [sus_data_filter_cid()], [sus_data_filter_demographics()]
#' @export
sus_data_filter_classification <- function(df,
                                           mode = c("exclude_discarded", "confirmed_only"),
                                           keep = NULL,
                                           class_column = NULL,
                                           lang = "pt",
                                           verbose = TRUE) {
  mode <- match.arg(mode)
  if (!lang %in% c("pt", "en", "es")) lang <- "pt"

  msg <- list(
    h = c(pt = "climasus4r - Filtrar por Classificacao Final (SINAN)",
          en = "climasus4r - Filter by Final Classification (SINAN)",
          es = "climasus4r - Filtrar por Clasificacion Final (SINAN)"),
    nocol = c(pt = "Coluna de classificacao final nao encontrada (esperado: classificacao_final ou CLASSI_FIN). Este filtro vale para dados do SINAN.",
              en = "Final classification column not found (expected: final_classification or CLASSI_FIN). This filter applies to SINAN data.",
              es = "Columna de clasificacion final no encontrada (esperado: clasificacion_final o CLASSI_FIN). Este filtro aplica a datos del SINAN."),
    nodrop = c(pt = "Nenhum valor a remover na coluna {.field {col}}; dados mantidos.",
               en = "No value to drop in column {.field {col}}; data unchanged.",
               es = "Ningun valor para eliminar en la columna {.field {col}}; datos sin cambios."),
    done = c(pt = "Classificacao final ({.field {col}}): removidos valores {.val {drop_vals}}",
             en = "Final classification ({.field {col}}): dropped values {.val {drop_vals}}",
             es = "Clasificacion final ({.field {col}}): valores eliminados {.val {drop_vals}}"),
    keep = c(pt = "Classificacao final ({.field {col}}): mantidos apenas {.val {keep}}",
             en = "Final classification ({.field {col}}): keeping only {.val {keep}}",
             es = "Clasificacion final ({.field {col}}): se mantienen solo {.val {keep}}")
  )

  if (verbose) cli::cli_h1(msg$h[[lang]])

  col_names <- names(df)
  col <- class_column
  if (is.null(col)) {
    col <- intersect(
      c("classificacao_final", "final_classification", "clasificacion_final", "CLASSI_FIN"),
      col_names
    )[1L]
  }
  if (is.null(col) || is.na(col) || !col %in% col_names) {
    cli::cli_abort(msg$nocol[[lang]])
  }

  meta <- if (inherits(df, "climasus_df")) sus_meta(df) else NULL

  norm <- function(x) {
    x <- trimws(tolower(as.character(x)))
    chartr("\u00e1\u00e0\u00e2\u00e3\u00e9\u00ea\u00ed\u00f3\u00f4\u00f5\u00fa\u00e7",
           "aaaaeeiooouc", x)
  }
  discarded_tok    <- c("descartado", "discarded", "2", "5")
  inconclusive_tok <- c("inconclusivo", "inconclusive", "inconcluso", "8")

  # Distinct values present (small), resolved once for any backend.
  present <- dplyr::collect(dplyr::distinct(dplyr::select(df, dplyr::all_of(col))))[[1L]]
  present <- unique(as.character(present))

  if (!is.null(keep)) {
    keep_vals <- as.character(keep)
    if (verbose) cli::cli_alert_info(msg$keep[[lang]])
    res <- dplyr::filter(df, as.character(.data[[col]]) %in% keep_vals)
    history <- sprintf("Final classification: kept %s", paste(keep_vals, collapse = ", "))
  } else {
    drop_vals <- present[!is.na(present) & norm(present) %in% discarded_tok]
    if (mode == "confirmed_only") {
      drop_vals <- union(
        drop_vals,
        present[!is.na(present) & norm(present) %in% inconclusive_tok]
      )
    }
    if (length(drop_vals) == 0L && mode == "exclude_discarded") {
      if (verbose) cli::cli_alert_info(msg$nodrop[[lang]])
      return(df)
    }
    if (verbose && length(drop_vals) > 0L) cli::cli_alert_success(msg$done[[lang]])
    if (mode == "confirmed_only") {
      keep_vals <- setdiff(present[!is.na(present)], drop_vals)
      res <- dplyr::filter(df, as.character(.data[[col]]) %in% keep_vals)
    } else {
      res <- dplyr::filter(df, !(as.character(.data[[col]]) %in% drop_vals))
    }
    history <- sprintf("Final classification (%s): dropped %s", mode,
                       paste(drop_vals, collapse = ", "))
  }

  if (!is.null(meta) && is.data.frame(res) && !inherits(res, "climasus_df")) {
    res <- new_climasus_df(res, meta)
  }
  if (!is.null(meta)) res <- sus_meta(res, add_history = history)
  res
}
