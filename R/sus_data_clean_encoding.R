#' Detect and correct character encoding issues
#'
#' This function scans text columns in a data.frame and corrects common encoding
#' problems (e.g., "Sao Paulo") that occur when Latin1 data is
#' incorrectly read as UTF-8. It acts as a final auditor to ensure all text data
#' is properly encoded, complementing the preprocessing done by `microdatasus`.
#' Supports multilingual output messages (English, Portuguese, Spanish).
#'
#' @param df A `climasus_df`, tibble or data frame (e.g. from
#'   [sus_data_import()]), or a lazy Arrow dataset/table (a lazy input is
#'   collected). Character columns are inspected and fixed.
#' @param backend Character scalar, `"arrow"` (default) or `"tibble"`.
#'   `"arrow"` uses the Arrow-aware implementation and falls back to
#'   `"tibble"` (in memory) with a warning if it fails; `"tibble"` processes in
#'   memory. Any other value uses the tibble path.
#' @param lang Character scalar, `"pt"` (default), `"en"` or `"es"`. Language of
#'   messages; other values abort.
#' @param verbose Logical scalar, default `TRUE`. Print a report of columns
#'   checked and corrected.
#'
#' @return A `climasus_df` (tibble) with the same rows/columns and corrected
#'   text columns. `sus_meta`: `stage = "clean"`, `type = "clean"`, system
#'   preserved, history entry added.
#'
#' @details
#' Pipeline position: right after [sus_data_import()] and before
#' [sus_data_standardize()]. It repairs mojibake (Latin1 text read as UTF-8) and
#' invalid UTF-8; columns with no problem are left untouched.
#'
#' @seealso [sus_data_import()], [sus_data_standardize()]
#'
#' @importFrom dplyr select_if
#' @importFrom stringi stri_enc_isutf8 stri_conv
#' @importFrom cli cli_h1 cli_alert_info cli_alert_success cli_alert_warning
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Create a sample dataset with encoding issues
#' # In real data, this might happen with Brazilian Portuguese text
#' df_problem <- data.frame(
#'   id = 1:3,
#'   city = c("Sao Paulo", "Rio de Janeiro", "Belo Horizonte"),
#'   state = c("SP", "RJ", "MG"),
#'   stringsAsFactors = FALSE
#' )
#' 
#' # Simulate encoding issue (for demonstration only)
#' # In practice, this happens when Latin1 text is read as UTF-8
#' 
#' # Correct encoding with English messages
#' df_clean_en <- sus_data_clean_encoding(df_problem, lang = "en")
#'
#' # Correct encoding with Portuguese messages
#' df_clean_pt <- sus_data_clean_encoding(df_problem, lang = "pt")
#'
#' # Correct encoding with Spanish messages
#' df_clean_es <- sus_data_clean_encoding(df_problem, lang = "es")
#'
#' # Use in a pipeline
#' df_clean <- sus_data_import(uf = "RJ", year = 2022, system = "SIM-DO") %>%
#'   sus_data_clean_encoding(lang = "pt")
#' }
sus_data_clean_encoding <- function(df, backend = "arrow", lang = "pt", verbose = TRUE) {
  
  if (backend == "arrow") {
    result <- tryCatch({
      .clean_arrow_internal(
        df = df, 
        lang = lang, 
        verbose = verbose  
      )
    }, error = function(e) {
      cli::cli_alert_warning(
        paste0("Lazy (Arrow) falhou: ", conditionMessage(e),
               ". Retornando em modo tibble.")
      )
      NULL
    })
    
    if (!is.null(result)) {
      return(result)
    }
  }
  # Fallback: tibble
  .clean_tibble_internal(
        df = df, 
        lang = lang, 
        verbose = verbose  
  )
}
  
  # ===========================================================================
  # INTERNAL FUNCTIONS
  # ===========================================================================
  
.clean_tibble_internal <- function(
    df, lang, verbose
  ){
  
 # Input validation
  if (!is.data.frame(df)) {
    df <- new_climasus_df(                                      
      dplyr::collect(df),                                                
      sus_meta(df)  # extrai metadata do Arrow                           
    ) 
    if (!is.data.frame(df)) {
      cli::cli_abort("Input {.arg df} must be a data.frame or a collectable dplyr object.")
    }
  }
  
  # Validate language and get UI messages
  if (!lang %in% c("en", "pt", "es")) {
    cli::cli_alert_warning("Language '{lang}' not supported. Using English (en).")
    lang <- "en"
  }
  
  ui_msg <- get_ui_messages(lang)
  
  if (verbose) {
    cli::cli_h1(ui_msg$encoding_header)
  }
  
  # 1. Identify text columns (character type)
  text_cols <- names(dplyr::select_if(df, is.character))
  
  
  if (length(text_cols) == 0) {
    if (verbose) {
      no_text_msg <- list(
        en = "No text columns found to check.",
        pt = "Nenhuma coluna de texto encontrada para verificar.",
        es = "No se encontraron columnas de texto para verificar."
      )
      cli::cli_alert_info(no_text_msg[[lang]])
    }
    return(df)
  }
  
  if (verbose) {
    cli::cli_alert_info("{ui_msg$checking_columns}")
    checking_count_msg <- list(
      en = "Checking {length(text_cols)} text column{?s}",
      pt = "Verificando {length(text_cols)} coluna{?s} de texto",
      es = "Verificando {length(text_cols)} columna{?s} de texto"
    )
    cli::cli_alert_info(checking_count_msg[[lang]])
  }
  
  corrected_cols <- c()
  
  # 2. Iterate over each text column
  for (col in text_cols) {
    # Get a non-NA subset for testing
    test_vector <- unique(df[[col]])            # only distinct values need checking
    test_vector <- test_vector[!is.na(test_vector)]
    if (length(test_vector) == 0) next # Skip if column only has NAs
    
    # 3. Detection Heuristic:
    # stri_enc_isutf8 returns FALSE for invalid UTF-8 byte sequences.
    # If ANY string in the column is invalid, we consider the column "sick".
    needs_correction <- !all(stringi::stri_enc_isutf8(test_vector))
    
    # 4. Apply Correction
    if (needs_correction) {
      # Record the column that will be corrected
      corrected_cols <- c(corrected_cols, col)
      
      # The magic happens here:
      # stri_conv converts from latin1 to utf8, repairing the "broken" characters
      df[[col]] <- stringi::stri_conv(df[[col]], "latin1", "utf8")
    }
  }
  
  # 5. Generate Report
  if (verbose) {
    if (length(corrected_cols) > 0) {
      corrected_msg <- list(
        en = "Corrected {length(corrected_cols)} column{?s}",
        pt = "Corrigida{?s} {length(corrected_cols)} coluna{?s}",
        es = "Corregida{?s} {length(corrected_cols)} columna{?s}"
      )
      cli::cli_alert_success(corrected_msg[[lang]])
      cli::cli_alert_info("{ui_msg$affected_columns}: {paste(corrected_cols, collapse = ', ')}")
    } else {
      cli::cli_alert_success(ui_msg$no_correction_needed)
    }
  }

  if (!inherits(df, "climasus_df")) {
    # Create new climasus_df
    meta <- list(
      system = NULL,
      stage = "clean",
      type = "clean",
      spatial = inherits(df, "sf"),
      temporal = NULL,
      created = Sys.time(),
      modified = Sys.time(),
      history = sprintf(
        "[%s] Cleaned character encoding (UTF-8)",
        format(Sys.time(), "%Y-%m-%d %H:%M:%S")
      ),
      user = list()
    )

    base_classes <- setdiff(class(df), "climasus_df")
    df <- structure(
      df,
      sus_meta = meta,
      class = c("climasus_df", base_classes)
    )
  } else {
    # Already climasus_df - update metadata
    df <- sus_meta(df, stage = "clean", type = "clean")
    df <- sus_meta(df, add_history = "Cleaned character encoding (UTF-8)")
  }

  
  return(df)
}

#' UTF-8 validity of string columns, checked inside Arrow
#'
#' @return `"ok"`, `"invalid"` (at least one invalid byte sequence) or
#'   `"unsupported"` (the check could not run on this Arrow version/object).
#' @keywords internal
#' @noRd
.arrow_utf8_status <- function(df, cols) {
  tryCatch({
    df |>
      dplyr::summarise(dplyr::across(
        dplyr::all_of(cols),
        ~ sum(nchar(cast(cast(.x, arrow::binary()), arrow::string())), na.rm = TRUE)
      )) |>
      dplyr::collect()
    "ok"
  }, error = function(e) {
    if (grepl("UTF8|UTF-8|utf8", conditionMessage(e))) "invalid" else "unsupported"
  })
}

.clean_arrow_internal <-  function(
  df, lang, verbose
){
is_arrow_input <- inherits(df, c(
    "climasus_dataset", "arrow_dplyr_query", "Dataset", "ArrowTabular", "Table"
  ))

  if (!is_arrow_input) {
    if (!inherits(df, "data.frame")) {
      cli::cli_abort(
        "`df` must be an Arrow object or a data.frame/tibble that can be converted to Arrow."
      )
    }

    df <- if (inherits(df, "climasus_df")) {
      as_arrow_climasus(df)
    } else {
      arrow::as_arrow_table(dplyr::as_tibble(df))
    }

    if (verbose) {
      cli::cli_alert_info(
        "Converted input data.frame to Arrow for lazy encoding checks."
      )
    }
  }
  
  # Validate language
  if (!lang %in% c("en", "pt", "es")) {
    cli::cli_alert_warning("Language '{lang}' not supported. Using English (en).")
    lang <- "en"
  }
  
  ui_msg <- get_ui_messages(lang)
  
  if (verbose) {
    cli::cli_h1(paste(ui_msg$encoding_header, "(Arrow Lazy)"))
  }
  
  # Get schema to identify text columns
  schema <- tryCatch({
    arrow::schema(df)
  }, error = function(e) {
    cli::cli_alert_danger("Failed to read dataset schema: {conditionMessage(e)}")
    return(NULL)
  })
  
  if (is.null(schema)) {
    return(df)
  }
  
  # Identify character/text columns
  text_cols <- names(schema)[sapply(schema, function(field) {
    field$type == arrow::string()
  })]
  
  if (length(text_cols) == 0) {
    if (verbose) {
      no_text_msg <- list(
        en = "No text columns found to check.",
        pt = "Nenhuma coluna de texto encontrada para verificar.",
        es = "No se encontraron columnas de texto para verificar."
      )
      cli::cli_alert_info(no_text_msg[[lang]])
    }
    return(df)
  }
  
  if (verbose) {
    cli::cli_alert_info("{ui_msg$checking_columns}")
    checking_count_msg <- list(
      en = "Checking {length(text_cols)} text column{?s}",
      pt = "Verificando {length(text_cols)} coluna{?s} de texto",
      es = "Verificando {length(text_cols)} columna{?s} de texto"
    )
    cli::cli_alert_info(checking_count_msg[[lang]])
  }
  
  # Scan every text column in full (sampling the first rows is not enough:
  # DATASUS files can carry a few corrupted records anywhere, and a missed one
  # makes sus_data_standardize() fail later).
  #
  # Fast path: validate UTF-8 inside Arrow. Casting string -> binary -> string
  # makes Arrow check every byte sequence ("Invalid UTF8 payload" on a bad
  # one) in C++, with no conversion of the data to R: ONE pass over all text
  # columns (~2 s for 1.3 million rows x 98 columns, versus ~25 s when each
  # column was collected into R). Only if that pass reports an invalid column
  # are the columns checked one by one to find which ones to repair.
  cols_to_correct <- c()
  status <- .arrow_utf8_status(df, text_cols)

  if (status == "invalid") {
    cols_to_correct <- text_cols[vapply(
      text_cols, function(col) .arrow_utf8_status(df, col) == "invalid", logical(1)
    )]
  } else if (status == "unsupported") {
    # Arrow could not run the check: slower, column-by-column check in R
    for (col in text_cols) {
      test_vector <- tryCatch(
        unique(dplyr::collect(dplyr::select(df, dplyr::all_of(col)))[[1L]]),
        error = function(e) NULL
      )
      if (is.null(test_vector)) {
        cli::cli_alert_warning("Could not check column {.field {col}}: skipped.")
        next
      }
      test_vector <- test_vector[!is.na(test_vector)]
      if (length(test_vector) > 0 && !all(stringi::stri_enc_isutf8(test_vector))) {
        cols_to_correct <- c(cols_to_correct, col)
      }
    }
  }

  if (length(cols_to_correct) > 0) {
    # stri_conv(latin1 -> utf8) cannot run inside Arrow, and mutate() on the
    # query errors ("Expression not supported in Arrow"), which used to send
    # the whole call to the eager tibble fallback (re-scanning every column and
    # copying all columns into R). Instead, materialise the data once as an
    # Arrow Table (Arrow memory, not R) and replace only the flagged columns.
    meta_in <- attr(df, "sus_meta")
    tab <- dplyr::compute(df)
    for (col in cols_to_correct) {
      fixed <- stringi::stri_conv(tab[[col]]$as_vector(), "latin1", "utf8")
      tab[[col]] <- arrow::Array$create(fixed)
    }
    df <- tab
    attr(df, "sus_meta") <- meta_in
    if (verbose) {
      cli::cli_alert_success(
        "Corrected {length(cols_to_correct)} column{?s}: {.field {cols_to_correct}}"
      )
    }
  } else if (verbose) {
    cli::cli_alert_success(ui_msg$no_correction_needed)
  }

  # Update metadata using sus_meta() with auto-detection of backend
  df <- sus_meta(df, stage = "clean")
  df <- sus_meta(
    df,
    add_history = sprintf(
      "Encoding check (lazy Arrow): %d column(s) flagged",
      length(cols_to_correct)
    )
  )

  return(df)
} 
