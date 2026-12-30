# =============================================================================
# estudo_caso_05_arborizacao_saude.R
# Estudo de caso 5: altura do dossel urbano (Meta/WRI CHMv2), PM2.5 (GHAP) e
# internacoes respiratorias (SIH-RD) por setor censitario em Juiz de Fora (MG).
#
# Funcoes do climasus4r: sus_data_import(), sus_data_clean_encoding(),
# sus_data_standardize(), sus_data_filter_demographics(), sus_data_filter_cid(),
# sus_spatial_join(level = "cep"), sus_census_join(), sus_grid_meta_tree(),
# sus_grid_pollution_ghap(), sus_grid_plot(), sus_mod_spatial_weights(),
# sus_mod_spatial_moran(), sus_mod_spatial_bayes() e seus graficos.
#
# A analise pesada roda AQUI; os .Rmd (pt/en/es) apenas carregam figuras/tabelas.
# Rode a partir da RAIZ do pacote:  Rscript scripts/estudo_caso_05_arborizacao_saude.R
# (CLIMASUS_DEV=1 usa devtools::load_all() em vez do pacote instalado)
# =============================================================================
# acentos nas figuras exigem locale UTF-8 (rode com LANG=en_US.UTF-8 se necessario)
invisible(suppressWarnings(try(Sys.setlocale("LC_ALL", "en_US.UTF-8"), silent = TRUE)))
source("scripts/_setup_tutoriais.R")
if (Sys.getenv("CLIMASUS_DEV") == "1") suppressMessages(devtools::load_all(".", quiet = TRUE))
suppressPackageStartupMessages({ library(sf); library(dplyr); library(ggplot2) })

ANO      <- 2019
MUN7     <- "3136702"   # Juiz de Fora (MG)
LANGS    <- c("pt", "en", "es")
# vignettes-en/ e vignettes-es/ tem figuras/ e dados/ como LINKS para vignettes-pt/:
# as figuras multilingues sao gravadas uma vez, com sufixo de idioma (_pt/_en/_es).
FIG_DIR <- "vignettes-pt/figuras"; DAT_DIR <- "vignettes-pt/dados"
dir.create(FIG_DIR, FALSE, TRUE); dir.create(DAT_DIR, FALSE, TRUE)

save_fig_l <- function(plot, name, lang, width = 8, height = 6) {
  ggplot2::ggsave(file.path(FIG_DIR, paste0(name, "_", lang, ".png")),
                  plot, width = width, height = height, dpi = 150, bg = "white")
}
save_tbl_all <- function(obj, name) saveRDS(obj, file.path(DAT_DIR, paste0(name, ".rds")))

CKPT <- path.expand("~/.climasus4r_cache/ec05_objetos.rds")
FIG_ONLY <- Sys.getenv("EC05_FIG_ONLY") == "1" && file.exists(CKPT)  # so refaz as figuras
if (FIG_ONLY) {
  ob <- readRDS(CKPT); list2env(ob[setdiff(names(ob), "dossel_raster")], environment())
  dossel_raster <- terra::unwrap(ob$dossel_raster)
} else {
# ---- 1. SAUDE: internacoes respiratorias de residentes de Juiz de Fora -------
message(">> 1. Saude (SIH-RD, MG, ", ANO, ")")
resp_jf <- sus_data_import(uf = "MG", year = ANO, month = 1:12, system = "SIH-RD",
                           backend = "tibble", use_cache = TRUE, lang = "pt",
                           verbose = FALSE) |>
  sus_data_clean_encoding(backend = "tibble", lang = "pt", verbose = FALSE) |>
  sus_data_standardize(lang = "pt", backend = "tibble", verbose = FALSE) |>
  sus_data_filter_cid(disease_group = "respiratory", match_type = "starts_with",
                      backend = "tibble", lang = "pt", verbose = FALSE) |>
  sus_data_filter_demographics(municipality_code = MUN7, backend = "tibble",
                               lang = "pt", verbose = FALSE)
message("   internacoes respiratorias (residentes): ", nrow(resp_jf))

# ---- 2. CEP -> pontos -> setores censitarios ----------------------------------
message(">> 2. Geocodificacao por CEP e atribuicao ao setor")
# level = "cep" exige SIH/CNES; sf_object = TRUE devolve objeto sf (o padrao
# devolve climasus_df com a coluna de geometria)
pontos <- sus_spatial_join(resp_jf, level = "cep", sf_object = TRUE,
                           lang = "pt", verbose = FALSE)

setores <- geobr::read_census_tract(code_tract = as.numeric(MUN7), year = 2022,
                                    simplified = FALSE, showProgress = FALSE)
pontos  <- sf::st_transform(pontos, sf::st_crs(setores))
ok      <- !sf::st_is_empty(pontos)

# Controle de qualidade do CEP: (i) CEPs terminados em 000 sao genericos de
# localidade; (ii) CEPs que concentram > 50 internacoes no ano sao tipicamente
# o endereco de um servico (preenchimento do CEP do hospital) e nao do paciente.
cep_n <- table(pontos$cep)
cep_generico <- grepl("000$", pontos$cep)
cep_concentrado <- pontos$cep %in% names(cep_n)[cep_n > 50]
qualidade_cep <- c(total = nrow(pontos), nao_geocodificadas = sum(!ok),
                   cep_generico = sum(cep_generico & ok),
                   cep_concentrado = sum(cep_concentrado & !cep_generico & ok))
ok <- ok & !cep_generico & !cep_concentrado
pontos_ok <- sf::st_join(pontos[ok, ], setores["code_tract"])
contagem <- pontos_ok |> sf::st_drop_geometry() |> count(code_tract, name = "n_internacoes")
geocod <- c(total = nrow(pontos), geocodificadas = sum(ok),
            em_setor = sum(!is.na(pontos_ok$code_tract)))
message("   geocodificadas: ", geocod[["geocodificadas"]], "/", geocod[["total"]])

# ---- 3. Populacao por setor (Censo 2022) ---------------------------------------
message(">> 3. Populacao (sus_census_join)")
setores <- sus_census_join(setores, dataset = "tracts", tracts_dataset = "Pessoas",
                           year = 2022, join_level = "tract",
                           census_vars = c("demografia_V01006", "demografia_V01040",
                                           "demografia_V01041"),
                           lang = "pt", verbose = FALSE)
setores <- setores |>
  mutate(pop_total = demografia_V01006,
         pop_60mais = demografia_V01040 + demografia_V01041,
         urbano = code_situacao %in% 1:3)

# ---- 4. Exposicao ambiental por setor -------------------------------------------
message(">> 4. Exposicao: dossel (Meta/WRI) e PM2.5 (GHAP)")
arvore <- sus_grid_meta_tree(setores, res = 10, agg_fun = "mean",
                             canopy_threshold = 5, lang = "pt", verbose = FALSE)
pm25 <- sus_grid_pollution_ghap("pm25", resolution = "annual", years = ANO,
                                municipalities = setores, lang = "pt", verbose = FALSE)
dossel_raster <- sus_grid_meta_tree(raster_area = setores, res = 10,
                                    lang = "pt", verbose = FALSE)

# ---- 5. Tabela analitica (setores urbanos com populacao) -----------------------
# code_tract: numerico no geobr, texto nas saidas sus_grid_*(): padroniza como texto
setores$code_tract <- as.character(setores$code_tract)
contagem$code_tract <- as.character(contagem$code_tract)
tab <- setores |> sf::st_drop_geometry() |>
  select(code_tract, code_muni, name_neighborhood, urbano, pop_total, pop_60mais) |>
  left_join(as.data.frame(arvore)[c("code_tract", "canopy_height_mean", "canopy_cover_pct")],
            by = "code_tract") |>
  left_join(as.data.frame(pm25)[c("code_tract", "pm25_mean")], by = "code_tract") |>
  left_join(contagem, by = "code_tract") |>
  mutate(n_internacoes = coalesce(n_internacoes, 0L))

modelo_df <- tab |>
  filter(urbano, !is.na(pop_total), pop_total >= 50,
         !is.na(canopy_height_mean), !is.na(pm25_mean)) |>
  mutate(taxa_1000 = 1000 * n_internacoes / pop_total,
         esperado  = pop_total * sum(n_internacoes) / sum(pop_total),
         dossel_z  = as.numeric(scale(canopy_height_mean)),
         pm25_z    = as.numeric(scale(pm25_mean)),
         code_muni_orig = code_muni,
         code_muni = code_tract) |>        # sus_mod_spatial_*() usa code_muni como chave da unidade
  arrange(code_muni)
message("   setores no modelo: ", nrow(modelo_df), " | internacoes: ", sum(modelo_df$n_internacoes))

setores_mod <- setores |> mutate(code_muni = code_tract) |>
  semi_join(modelo_df, by = "code_muni") |> arrange(code_muni)

# ---- 6. Modelagem espacial ---------------------------------------------------------
message(">> 6. Moran e modelo bayesiano espacial")
W <- sus_mod_spatial_weights(setores_mod[, "code_muni"], style = "W", queen = TRUE,
                             snap = 1e-3, zero_policy = TRUE, lang = "pt", verbose = FALSE)
moran <- sus_mod_spatial_moran(modelo_df, outcome = "taxa_1000", W = W,
                               permutations = 999L, lang = "pt", verbose = FALSE)
moran_dossel <- sus_mod_spatial_moran(modelo_df, outcome = "canopy_height_mean", W = W,
                               permutations = 999L, lang = "pt", verbose = FALSE)
# sf simples (sem classes extras) para os mapas dos modelos
setores_plot <- sf::st_as_sf(data.frame(code_muni = setores_mod$code_muni,
                                        geom = sf::st_geometry(setores_mod)))
fit <- sus_mod_spatial_bayes(modelo_df, outcome = "n_internacoes", W = W,
                             covariates = c("dossel_z", "pm25_z"), offset = "esperado",
                             family = "poisson", model = "bym2", lang = "pt", verbose = FALSE)

# ---- 7. Tabelas --------------------------------------------------------------------
fixos <- fit$fixed
resumo <- list(
  n_internacoes_total = nrow(resp_jf), geocodificacao = geocod,
  n_setores = nrow(setores), n_setores_modelo = nrow(modelo_df),
  internacoes_modelo = sum(modelo_df$n_internacoes),
  dossel_media_setores = mean(modelo_df$canopy_height_mean),
  cobertura_media_pct = mean(modelo_df$canopy_cover_pct),
  pm25_faixa = range(modelo_df$pm25_mean),
  cor_dossel_taxa = suppressWarnings(cor(modelo_df$canopy_height_mean, modelo_df$taxa_1000,
                                         method = "spearman", use = "complete.obs")),
  qualidade_cep = qualidade_cep,
  moran_taxa = moran$global, moran_dossel = moran_dossel$global,
  dic = fit$dic
)
save_tbl_all(resumo, "ec05_resumo")
save_tbl_all(fixos,  "ec05_efeitos_fixos")
save_tbl_all(modelo_df, "ec05_tabela_setor")

dir.create(dirname(CKPT), FALSE, TRUE)
saveRDS(list(resp_jf = resp_jf, setores = setores, arvore = arvore, pm25 = pm25,
             dossel_raster = terra::wrap(dossel_raster), modelo_df = modelo_df,
             setores_mod = setores_mod, setores_plot = setores_plot, fit = fit, moran = moran,
             moran_dossel = moran_dossel, W = W, geocod = geocod, qualidade_cep = qualidade_cep),
        CKPT)
}  # fim do bloco de calculo (FIG_ONLY pula ate aqui)

# ---- 8. Figuras (pt / en / es) -----------------------------------------------------
tr <- list(
  pt = list(dispersao = "Dossel urbano e taxa de internações respiratórias por setor",
            x = "Altura média do dossel (m)", y = "Internações por 1.000 hab. (2019)",
            fonte = "Dados: SIH-RD, Meta/WRI CHMv2, Censo 2022"),
  en = list(dispersao = "Urban canopy height and respiratory admission rate by census tract",
            x = "Mean canopy height (m)", y = "Admissions per 1,000 inhabitants (2019)",
            fonte = "Data: SIH-RD, Meta/WRI CHMv2, Census 2022"),
  es = list(dispersao = "Altura del dosel urbano y tasa de internaciones respiratorias por sector",
            x = "Altura media del dosel (m)", y = "Internaciones por 1.000 hab. (2019)",
            fonte = "Datos: SIH-RD, Meta/WRI CHMv2, Censo 2022"))

for (L in LANGS) {
  message(">> Figuras [", L, "]")
  tt <- tr[[L]]
  save_fig_l(sus_grid_plot(arvore, municipalities = setores, value = "canopy_height_mean",
                           state_borders = FALSE, lang = L, verbose = FALSE),
             "ec05_mapa_dossel_setores", L)
  save_fig_l(sus_grid_plot(arvore, municipalities = setores, value = "canopy_cover_pct",
                           state_borders = FALSE, lang = L, verbose = FALSE),
             "ec05_mapa_cobertura_setores", L)
  save_fig_l(sus_grid_plot(pm25, municipalities = setores, state_borders = FALSE,
                           lang = L, verbose = FALSE),
             "ec05_mapa_pm25_setores", L)
  save_fig_l(sus_grid_plot(dossel_raster, municipalities = setores[setores$urbano, ],
                           state_borders = FALSE, lang = L, verbose = FALSE),
             "ec05_raster_dossel", L)
  p_disp <- ggplot(modelo_df, aes(canopy_height_mean, taxa_1000)) +
    geom_point(aes(size = pop_total), alpha = 0.45, colour = cf_palette[["primary"]]) +
    geom_smooth(method = "loess", se = TRUE, colour = cf_palette[["accent"]]) +
    labs(title = tt$dispersao, x = tt$x, y = tt$y, size = "Pop.", caption = tt$fonte) +
    tema_climasus()
  save_fig_l(p_disp, "ec05_dispersao_dossel_taxa", L, 7, 5)
  p_rr <- try(sus_mod_plot_spatial_bayes(fit, municipalities = setores_plot, type = "rr", lang = L))
  if (!inherits(p_rr, "try-error")) save_fig_l(p_rr, "ec05_mapa_rr_bayes", L)
  p_co <- try(sus_mod_plot_spatial_bayes(fit, type = "coef", lang = L))
  if (!inherits(p_co, "try-error")) save_fig_l(p_co, "ec05_coeficientes", L, 7, 4)
  p_mo <- try(sus_mod_plot_spatial_moran(moran_dossel, municipalities = setores_plot, type = "map", lang = L))
  if (!inherits(p_mo, "try-error")) save_fig_l(p_mo, "ec05_moran_lisa", L)
}
message(">> Concluido.")
