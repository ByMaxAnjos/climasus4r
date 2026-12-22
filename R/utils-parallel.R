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
