# ---------------------------------------------------------------------------
# Benchmark 3 -- step 1: monthly dengue cases per microregion for
# Lowe et al. (2021), Lancet Planet Health 5:e209-e219,
# doi:10.1016/S2542-5196(20)30292-8 (data/code: github.com/drrachellowe/hydromet_dengue).
#
# Outcome: notified dengue cases (SINAN) by month of first symptoms and
# microregion of residence, 558 microregions, 2001-2019.
# One national SINAN file per notification year (2001-2020: Dec-2019 onsets
# can be notified in 2020); one RDS per year in `out_dir`, so it can be resumed.
#
# Two series are kept: all notifications and non-discarded notifications
# (final classification != 5). The non-discarded series matches the authors'
# TabNet counts; SINAN-Net files (2007+) already exclude discarded cases.
# ---------------------------------------------------------------------------
library(climasus4r)
library(dplyr)

out_dir <- "inst/paper/benchmark/data/lowe2021"
dir.create(file.path(out_dir, "health"), recursive = TRUE, showWarnings = FALSE)

# ponytail: set to a folder with DENGBRyy.dbc files when ftp.datasus.gov.br
# does not resolve on the machine (it is a plain read.dbc of the same files
# that sus_data_import() downloads); NULL = download with sus_data_import().
local_dbc_dir <- Sys.getenv("DENGUE_DBC_DIR", unset = NA)

import_year <- function(y) {
  if (is.na(local_dbc_dir)) {
    return(sus_data_import(uf = "SP", year = y, system = "SINAN-DENGUE",
                           filter_residence_uf = FALSE, lang = "en"))
  }
  f   <- file.path(local_dbc_dir, sprintf("DENGBR%02d.dbc", y %% 100))
  raw <- tibble::as_tibble(read.dbc::read.dbc(f))
  climasus4r:::new_climasus_df(raw, list(system = "SINAN-DENGUE", stage = "import",
                                         type = "raw", backend = "tibble"))
}

for (y in 2001:2020) {
  f <- file.path(out_dir, "health", paste0(y, ".rds"))
  if (file.exists(f)) next
  std <- import_year(y) |>
    sus_data_clean_encoding(lang = "en", verbose = FALSE) |>
    sus_data_standardize(lang = "en", verbose = FALSE)

  # final classification: CON_CLASSI (SINAN-Windows, 2001-2006) or
  # CLASSI_FIN (SINAN-Net, 2007+); code 5 = discarded in both
  cls <- intersect(c("final_classification", "CON_CLASSI", "CLASSI_FIN"), names(std))[1]
  agg <- function(d) sus_data_aggregate(d, time_unit = "month",
                                        date_col = "first_symptoms_date",
                                        lang = "en", verbose = FALSE)
  all_n  <- agg(std)
  kept_n <- agg(dplyr::filter(std, is.na(.data[[cls]]) |
                                !as.character(.data[[cls]]) %in% c("5", "Discarded", "Descartado")))

  res <- dplyr::full_join(
    dplyr::rename(all_n,  n_all  = n_cases),
    dplyr::rename(kept_n, n_kept = n_cases),
    by = c("date", "residence_municipality_code")
  ) |>
    dplyr::mutate(file_year = y)
  saveRDS(tibble::as_tibble(res), f)
  rm(std, all_n, kept_n, res); gc()
  message("done ", y)
}
