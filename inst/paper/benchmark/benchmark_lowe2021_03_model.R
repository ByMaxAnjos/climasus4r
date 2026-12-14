# ---------------------------------------------------------------------------
# Benchmark 3 -- step 3: DLNM-INLA model of Lowe et al. (2021), reproduced
# from github.com/drrachellowe/hydromet_dengue (00_load_packages_data.R,
# 02_run_models.R, 04_lag_nonlinear_output.R), fed with the dengue counts and
# climate exposures built by climasus4r in steps 1-2.
#
# Published Table (RR vs PDSI = 0, maximum over PDSI values and lags 0-6):
#   Overall (Tmin + PDSI):  wet 1.56 (1.41-1.73) lag 1;  dry 1.43 (1.22-1.67) lag 4
#   High urbanisation:      wet 1.58 (1.39-1.81) lag 2;  dry 1.60 (1.33-1.92) lag 4
#   Low urbanisation:       wet 1.77 (1.32-2.37) lag 0;  dry 1.15 (1.08-1.22) lag 4
#
# Population (offset) and % urban (2010 census) are taken from the authors'
# data file, so the comparison isolates the health and climate inputs.
# ---------------------------------------------------------------------------
library(dplyr)
library(dlnm)
library(INLA)

out_dir <- "inst/paper/benchmark/data/lowe2021"
# "climasus4r" = inputs built in steps 1-2; "authors" = the authors' own cases,
# Tmin and PDSI (checks that this script reproduces the published Table);
# "c4r_cru_pdsi" = climasus4r cases/Tmin with the authors' PDSI
input   <- Sys.getenv("BENCH_INPUT", unset = "climasus4r")
lowe_url <- "https://raw.githubusercontent.com/drrachellowe/hydromet_dengue/main/data/data_2000_2019.csv"
lowe_csv <- file.path(out_dir, "data_2000_2019.csv")  # authors' file, cached locally
if (!file.exists(lowe_csv)) utils::download.file(lowe_url, lowe_csv, mode = "wb")
lowe    <- data.table::fread(lowe_csv)
lookup  <- readRDS(file.path(out_dir, "muni_micro_lookup.rds"))
micro   <- readRDS(file.path(out_dir, "micro_558.rds")) |> dplyr::arrange(code_micro)
clim    <- if (input == "authors") NULL else readRDS(file.path(out_dir, "climate_micro_month.rds"))

# 1-2. Panel in the authors' row order (time, then microregion) --------------
data <- lowe |>
  dplyr::mutate(date = as.Date(sprintf("%d-%02d-01", year, month))) |>
  dplyr::select(micro_code, state_code, year, month, time, date,
                dengue_cases, population, urban,
                tmin_lowe = tmin, pdsi_lowe = pdsi)

if (input == "authors") {
  data <- dplyr::mutate(data, cases_c4r = dengue_cases, tmin = tmin_lowe, pdsi = pdsi_lowe)
} else {
  # dengue cases per microregion-month (non-discarded notifications)
  lookup6 <- dplyr::transmute(lookup, muni6 = substr(code_muni, 1, 6), code_micro)
  cases <- list.files(file.path(out_dir, "health"), full.names = TRUE) |>
    lapply(readRDS) |>
    dplyr::bind_rows() |>
    dplyr::mutate(muni6 = substr(as.character(residence_municipality_code), 1, 6)) |>
    dplyr::filter(date >= as.Date("2001-01-01"), date <= as.Date("2019-12-01")) |>
    dplyr::inner_join(lookup6, by = "muni6") |>
    dplyr::summarise(cases_c4r = sum(n_kept, na.rm = TRUE), .by = c(code_micro, date))
  data <- data |>
    dplyr::left_join(cases, by = c("micro_code" = "code_micro", "date")) |>
    dplyr::left_join(clim,  by = c("micro_code" = "code_micro", "date")) |>
    dplyr::mutate(cases_c4r = dplyr::if_else(year > 2000 & is.na(cases_c4r), 0, cases_c4r))
  # "c4r_cru_pdsi": climasus4r cases and Tmin with the authors' CRU scPDSI,
  # to attribute differences to the drought-index product
  if (input == "c4r_cru_pdsi") data$pdsi <- data$pdsi_lowe
}
data <- dplyr::arrange(data, time, micro_code)
saveRDS(data, file.path(out_dir, paste0("panel_", input, ".rds")))

# 3. Cross-bases exactly as in 00_load_packages_data.R ------------------------
nlag     <- 6
lag_tmin <- tsModel::Lag(data$tmin, group = data$micro_code, k = 0:nlag)[data$year > 2000, ]
lag_pdsi <- tsModel::Lag(data$pdsi, group = data$micro_code, k = 0:nlag)[data$year > 2000, ]
data     <- data[data$year > 2000, ]

basis_tmin <- crossbasis(lag_tmin,
  argvar = list(fun = "ns", knots = equalknots(data$tmin, 2)),
  arglag = list(fun = "ns", knots = nlag / 2))
basis_pdsi <- crossbasis(lag_pdsi,
  argvar = list(fun = "ns", knots = equalknots(data$pdsi, 2)),
  arglag = list(fun = "ns", knots = equalknots(0:nlag, 2)))
colnames(basis_tmin) <- paste0("basis_tmin.", colnames(basis_tmin))
colnames(basis_pdsi) <- paste0("basis_pdsi.", colnames(basis_pdsi))

urban_c <- c(high = 0.75, low = 0.25)
urban_basis <- lapply(urban_c, function(p) {
  b <- basis_pdsi * (data$urban - quantile(data$urban, p))
  colnames(b) <- paste0("urban_basis_pdsi.", seq_len(ncol(b))); b
})

# 4. INLA set-up as in the authors' code --------------------------------------
sf::sf_use_s2(FALSE)  # planar adjacency, as with the authors' shapefile
g.file <- file.path(out_dir, "map.graph")
INLA::inla.write.graph(spdep::nb2mat(spdep::poly2nb(micro), style = "B",
                                     zero.policy = TRUE), g.file)
nmicro <- nrow(micro)
df <- data.frame(
  Y  = data$cases_c4r,
  E  = data$population / 1e5,
  T1 = data$month,
  T2 = data$year - 2000,
  S1 = match(data$micro_code, micro$code_micro),
  S2 = match(data$state_code, unique(data$state_code)),
  Vu = data$urban
)
precision.prior <- list(prec = list(prior = "pc.prec", param = c(0.5, 0.01)))
baseformula <- Y ~ 1 +
  f(T1, replicate = S2, model = "rw1", cyclic = TRUE, constr = TRUE,
    scale.model = TRUE, hyper = precision.prior) +
  f(S1, model = "bym2", replicate = T2, graph = g.file,
    scale.model = TRUE, hyper = precision.prior)

mymodel <- function(formula, data = df) {
  m <- inla(formula = formula, data = data, family = "nbinomial", offset = log(E),
            # ponytail: the authors used strategy = "adaptive" + full hyperparameter
            # integration + inla.rerun() (>8 h per fit here). Gaussian strategy with
            # empirical-Bayes hyperparameters keeps the same formula and changes the
            # fixed-effect posteriors little; BENCH_INPUT=authors checks that this
            # still reproduces the published Table.
            control.inla = list(strategy = "gaussian", int.strategy = "eb"),
            control.compute = list(dic = TRUE, config = FALSE, cpo = FALSE,
                                   return.marginals = FALSE),
            control.fixed = list(correlation.matrix = TRUE,
                                 prec.intercept = 1, prec = 1),
            control.predictor = list(link = 1, compute = TRUE),
            num.threads = "8:1", verbose = FALSE)
  m
}

# 5. Fit the overall model and the high/low urban interaction models ---------
fits <- list(
  overall = mymodel(update(baseformula, ~ . + basis_tmin + basis_pdsi)),
  high    = { urban_basis_pdsi <- urban_basis$high
              mymodel(update(baseformula, ~ . + basis_tmin + basis_pdsi + urban_basis_pdsi + Vu)) },
  low     = { urban_basis_pdsi <- urban_basis$low
              mymodel(update(baseformula, ~ . + basis_tmin + basis_pdsi + urban_basis_pdsi + Vu)) }
)

# 6. Maximum wet / dry RR, as in 04_lag_nonlinear_output.R --------------------
max_rr <- function(model) {
  coef <- model$summary.fixed$mean
  vcov <- model$misc$lincomb.derived.covariance.matrix
  ind  <- grep("^basis_pdsi", model$names.fixed)
  p <- crosspred(basis_pdsi, coef = coef[ind], vcov = vcov[ind, ind],
                 model.link = "log", bylag = 0.25, cen = 0)
  ex <- data.frame(rr = as.vector(p$matRRfit), lci = as.vector(p$matRRlow),
                   uci = as.vector(p$matRRhigh), var = rep(p$predvar, ncol(p$matRRfit)),
                   lag = rep(seq(0, nlag, 0.25), each = length(p$predvar)))
  pick <- function(d) d[which.max(d$rr), ]
  w <- pick(ex[ex$var > 0, ]); d <- pick(ex[ex$var <= 0, ])
  fmt <- function(r) sprintf("%.2f (%.2f-%.2f)", r$rr, r$lci, r$uci)
  data.frame(wet_pdsi = round(w$var, 1), wet_lag = round(w$lag), wet_rr = fmt(w),
             dry_pdsi = round(d$var, 1), dry_lag = round(d$lag), dry_rr = fmt(d))
}

bench <- dplyr::bind_rows(lapply(fits, max_rr), .id = "setting") |>
  dplyr::mutate(source = input, dic = vapply(fits, function(m) m$dic$dic, 1))
published <- data.frame(
  setting = c("overall", "high", "low"), source = "Lowe et al. 2021",
  wet_pdsi = c(7, 7, 7), wet_lag = c(1, 2, 0),
  wet_rr = c("1.56 (1.41-1.73)", "1.58 (1.39-1.81)", "1.77 (1.32-2.37)"),
  dry_pdsi = c(-7.5, -7.5, -4), dry_lag = c(4, 4, 4),
  dry_rr = c("1.43 (1.22-1.67)", "1.60 (1.33-1.92)", "1.15 (1.08-1.22)"))
bench <- dplyr::bind_rows(published, bench)
print(bench)
utils::write.csv(bench, paste0("inst/paper/benchmark/benchmark_lowe2021_", input, ".csv"), row.names = FALSE)

# Data agreement with the authors' file (2001-2019)
agree <- with(data, c(
  cases_lowe = sum(dengue_cases), cases_c4r = sum(cases_c4r),
  r_cases = cor(dengue_cases, cases_c4r),
  r_tmin  = cor(tmin, tmin_lowe, use = "complete.obs"),
  r_pdsi  = cor(pdsi, pdsi_lowe, use = "complete.obs")))
print(agree)
saveRDS(list(bench = bench, agree = agree), file.path(out_dir, paste0("results_", input, ".rds")))
saveRDS(lapply(fits, function(m) list(coef = m$summary.fixed, vcov = m$misc$lincomb.derived.covariance.matrix, names = m$names.fixed, dic = m$dic$dic)),
        file.path(out_dir, paste0("fits_", input, ".rds")))
