#' Silence "package built under R version" warnings relayed from workers
#'
#' Each multisession worker loads packages in a fresh R session; when a
#' package was built under a newer patch version of R, every worker emits
#' "package 'x' was built under R version ..." and `furrr` relays them all
#' (workers x packages copies). They are harmless, so only that message is
#' muffled; every other warning passes through untouched.
#' @noRd
.mute_built_under <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (grepl("was built under R version", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

#' Temporary multisession plan, restored when the calling function exits
#' @noRd
.sus_plan <- function(parallel, workers, envir = parent.frame()) {
  if (!parallel) return(invisible())
  rlang::check_installed(c("furrr", "future", "withr"),
                         reason = "for parallel processing")
  oplan <- future::plan(future::multisession, workers = workers)
  withr::defer(future::plan(oplan), envir = envir)
}

#' lapply(), or furrr::future_map() under the plan set by .sus_plan()
#'
#' `FUN` runs in a fresh R session when parallel, so it must not use or return
#' external pointers (wrap SpatRasters).
#' @noRd
.sus_map <- function(X, FUN, parallel = FALSE) {
  if (!parallel) return(lapply(X, FUN))
  .mute_built_under(furrr::future_map(
    X, FUN, .options = furrr::furrr_options(seed = TRUE)))
}

#' Validate the `parallel` and `workers` arguments
#' @noRd
.sus_check_parallel <- function(parallel, workers, lang) {
  if (!isTRUE(parallel) && !isFALSE(parallel)) {
    cli::cli_abort(switch(lang,
      en = "{.arg parallel} must be TRUE or FALSE.",
      es = "{.arg parallel} debe ser TRUE o FALSE.",
      "{.arg parallel} deve ser TRUE ou FALSE."))
  }
  if (!is.numeric(workers) || length(workers) != 1L || is.na(workers) || workers < 1) {
    cli::cli_abort(switch(lang,
      en = "{.arg workers} must be a positive integer.",
      es = "{.arg workers} debe ser un entero positivo.",
      "{.arg workers} deve ser um inteiro positivo."))
  }
}
