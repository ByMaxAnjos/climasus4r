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
      df[[col]] <- .fix_utf8(df[[col]])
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

#' Text columns with invalid UTF-8, found by halving the set
#'
#' One pass answers "is any of these invalid?", so a clean dataset costs one
#' pass and one bad column among 100 costs a few partial passes, not 100.
#' @return Character vector of column names, or `NULL` if Arrow cannot check.
#' @keywords internal
#' @noRd
.arrow_utf8_invalid_cols <- function(df, cols) {
  if (length(cols) == 0L) return(character(0))
  status <- .arrow_utf8_status(df, cols)
  if (status == "ok") return(character(0))
  if (status == "unsupported") return(NULL)
  if (length(cols) == 1L) return(cols)
  half <- seq_len(length(cols) %/% 2L)
  a <- .arrow_utf8_invalid_cols(df, cols[half])
  b <- .arrow_utf8_invalid_cols(df, cols[-half])
  if (is.null(a) || is.null(b)) NULL else c(a, b)
}

#' latin1 (or DOS) -> UTF-8, only for the strings that are not valid UTF-8
#'
#' Bytes 0x80-0x9F are unprintable control codes in latin1 but letters in the DOS
#' code page 850 used by older DATASUS files (0x80 is a capital C-cedilla,
#' 0xA0-0xA3 are accented vowels: symbols, in latin1, never found inside a word).
#' @keywords internal
#' @noRd
.fix_utf8 <- function(x) {
  bad <- !is.na(x) & !stringi::stri_enc_isutf8(x)
  if (any(bad)) {
    raw_txt <- x[bad]
    fixed <- stringi::stri_conv(raw_txt, "latin1", "utf8")
    dos <- stringi::stri_detect_regex(fixed, "[\\u0080-\\u009F]|(?<=\\p{L})[\\u00A0-\\u00A3]")
    if (any(dos)) fixed[dos] <- stringi::stri_conv(raw_txt[dos], "cp850", "utf8")
    x[bad] <- fixed
  }
  x
}

.arrow_text_cols <- function(schema) {
  names(schema)[vapply(schema$fields, function(f) {
    f$type$ToString() %in% c("string", "large_string")
  }, logical(1))]
}

#' Repair the encoding of a Parquet dataset without loading it
#'
#' Checks one file at a time and rewrites only the files with invalid UTF-8, so
#' memory use is bounded by one file and the result is still a lazy dataset.
#' For files of the DATASUS download cache (`<cache_dir>/raw`), the repaired
#' copies and the list of files already checked are kept in
#' `<cache_dir>/raw_utf8`: the next run skips all of it. The originals are never
#' modified. Other files are repaired into the session's temporary directory.
#'
#' @return `list(df, cols)`, or `NULL` when `df` is not backed by plain Parquet
#'   files (in-memory tables, partitioned datasets, joins).
#' @keywords internal
#' @noRd
.repair_utf8_dataset <- function(df, verbose = FALSE, lang = "pt") {
  is_query <- inherits(df, "arrow_dplyr_query")
  src <- if (is_query) df$.data else df
  if (!inherits(src, "FileSystemDataset")) return(NULL)
  files <- src$files
  if (!length(files) || !all(grepl("\\.parquet$", files)) || !all(file.exists(files)) ||
      any(grepl("[^/]+=[^/]*/", files))) return(NULL)

  dirs <- vapply(unique(dirname(files)), function(d) {
    keep <- file.path(dirname(d), "raw_utf8")
    if (basename(d) == "raw" && (dir.exists(keep) || dir.create(keep, showWarnings = FALSE)) &&
        file.access(keep, 2L) == 0L) return(keep)
    tmp <- file.path(tempdir(), "climasus_utf8", digest::digest(d))
    dir.create(tmp, recursive = TRUE, showWarnings = FALSE)
    tmp
  }, character(1))
  out_dir <- unname(dirs[dirname(files)])

  info <- file.info(files)
  key  <- paste(basename(files), info$size, as.numeric(info$mtime), sep = "|")
  read_reg <- function(d) {
    f <- file.path(d, "_checked.rds")
    if (!file.exists(f)) return(list())
    tryCatch(readRDS(f), error = function(e) list())
  }
  regs <- lapply(stats::setNames(nm = unique(out_dir)), read_reg)

  new_files <- files
  fixed_cols <- character(0)
  todo <- sum(!mapply(function(k, d) k %in% names(regs[[d]]), key, out_dir))
  if (verbose && todo > 1L) {
    cli::cli_alert_info(switch(lang,
      en = "Checking the encoding of {todo} file(s), once; the result is kept for the next runs",
      es = "Verificando la codificacion de {todo} archivo(s), una sola vez; el resultado queda guardado",
      "Verificando a codificacao de {todo} arquivo(s), uma unica vez; o resultado fica guardado"))
  }
  changed <- character(0)
  on.exit(for (d in unique(changed)) {
    tryCatch(saveRDS(regs[[d]], file.path(d, "_checked.rds")), error = function(e) NULL)
  }, add = TRUE)

  for (i in seq_along(files)) {
    d    <- out_dir[i]
    dest <- file.path(d, basename(files[i]))
    bad  <- regs[[d]][[key[i]]]
    if (is.null(bad) || (length(bad) && !file.exists(dest))) {
      tab <- arrow::read_parquet(files[i], as_data_frame = FALSE)
      # in memory the cast can be tried column by column, directly
      bad <- Filter(function(col) {
        tryCatch({
          tab[[col]]$cast(arrow::binary())$cast(arrow::string())
          FALSE
        }, error = function(e) TRUE)
      }, .arrow_text_cols(tab$schema))
      if (length(bad)) {
        for (col in bad) tab[[col]] <- arrow::Array$create(.fix_utf8(tab[[col]]$as_vector()), type = arrow::string())
        part <- paste0(dest, ".part", Sys.getpid())
        arrow::write_parquet(tab, part)
        if (!file.rename(part, dest)) return(NULL)
      }
      regs[[d]][[key[i]]] <- bad
      changed <- c(changed, d)
    }
    if (length(bad)) {
      new_files[i] <- dest
      fixed_cols <- union(fixed_cols, bad)
    }
  }
  if (!length(fixed_cols)) return(list(df = df, cols = character(0)))

  fresh <- arrow::open_dataset(new_files, format = "parquet", schema = src$schema)
  if (is_query) {
    df$.data <- fresh
  } else {
    keep <- attributes(df)[c("sus_meta", "climasus_meta")]
    for (a in names(keep)) if (!is.null(keep[[a]])) attr(fresh, a) <- keep[[a]]
    if (inherits(df, "climasus_dataset")) class(fresh) <- c("climasus_dataset", class(fresh))
    df <- fresh
  }
  list(df = df, cols = fixed_cols)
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
  # one) in C++, with no conversion of the data to R.
  repaired <- tryCatch(.repair_utf8_dataset(df, verbose, lang), error = function(e) NULL)
  if (!is.null(repaired)) {
    # Data on disk: only the affected files were rewritten, `df` is still lazy
    df <- repaired$df
    cols_to_correct <- repaired$cols
  } else {
    cols_to_correct <- .arrow_utf8_invalid_cols(df, text_cols)
    if (is.null(cols_to_correct)) {
      # Arrow could not run the check: slower, column-by-column check in R
      cols_to_correct <- character(0)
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
      # Already in memory (or not backed by plain files): materialise once as an
      # Arrow Table and replace only the flagged columns.
      meta_in <- attr(df, "sus_meta")
      tab <- dplyr::compute(df)
      for (col in cols_to_correct) {
        tab[[col]] <- arrow::Array$create(.fix_utf8(tab[[col]]$as_vector()), type = arrow::string())
      }
      df <- tab
      attr(df, "sus_meta") <- meta_in
    }
  }

  if (verbose) {
    if (length(cols_to_correct) > 0) {
      cli::cli_alert_success(
        "Corrected {length(cols_to_correct)} column{?s}: {.field {cols_to_correct}}"
      )
    } else {
      cli::cli_alert_success(ui_msg$no_correction_needed)
    }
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
