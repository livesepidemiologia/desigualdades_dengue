# ============================================================
# 113. Exporta a base municipal agregada de 2014 a 2025 para o repositório
#
# Gera, em dados_publicos/:
#   base_municipal_dengue_2014_2025.csv   (município e ano, 66.840 linhas)
#   indicadores_socioambientais_2010_2022.csv (município e censo, 11.140 linhas)
#   dicionario_de_dados.csv
#
# Só há contagens por município. Nenhum microdado é exportado.
# Lê as saídas das etapas 101, 106 e 111. Rode depois delas.
# ============================================================

executar_etapa113 <- function(destino = "dados_publicos") {
  suppressPackageStartupMessages({ library(dplyr); library(tidyr) })
  sl <- "dados_tratados/serie_longa"
  painel <- readRDS(file.path(sl, "br_106_analise_final.rds"))$painel
  estrat <- readRDS(file.path(sl, "br_101_painel_corrigido_2014_2025.rds"))$estratificadores
  urb <- readRDS(file.path(sl, "br_111_modelos_urbanizacao.rds"))$urbanizacao

  esf <- utils::read.csv2("dados_brutos/cnes/equipes_saude_familia_junho_2014_2025.csv",
                          colClasses = "character") |>
    pivot_longer(-cod6, names_to = "ano", names_prefix = "esf_", values_to = "equipes") |>
    mutate(ano = as.integer(ano), equipes = as.numeric(gsub("[.]", "", equipes)),
           cod6 = case_when(substr(cod6, 1, 2) == "53" ~ "530010", cod6 == "510183" ~ "510792",
                            TRUE ~ cod6)) |>
    group_by(cod6, ano) |> summarise(equipes = sum(equipes), .groups = "drop")

  base <- painel |> left_join(esf, by = c("cod6", "ano")) |>
    transmute(codigo_ibge, uf, regiao, ano, populacao, casos_provaveis = casos,
              casos_confirmados = confirmados, casos_inconclusivos = inconclusivos,
              internacoes, vinculos_planos_saude = vinculos,
              equipes_saude_familia = coalesce(equipes, 0)) |>
    arrange(codigo_ibge, ano)
  stopifnot(nrow(base) == 66840, !anyDuplicated(base[c("codigo_ibge", "ano")]),
            sum(base$casos_provaveis) == 18492390, sum(base$internacoes) == 649017)

  nomes <- c("Renda" = "renda_per_capita", "Escolaridade" = "ensino_medio_ou_mais_pct",
             "Privação de água" = "sem_rede_agua_pct",
             "Privação de esgotamento" = "sem_esgoto_adequado_pct",
             "Privação de coleta de lixo" = "sem_coleta_lixo_pct")
  ind <- estrat |> filter(estratificador %in% names(nomes)) |>
    mutate(nome = unname(nomes[estratificador])) |>
    select(codigo_ibge, censo = censo_ref, nome, valor) |>
    pivot_wider(names_from = nome, values_from = valor) |>
    left_join(urb |> transmute(codigo_ibge, censo = censo_ref, populacao_urbana_pct = urbana),
              by = c("codigo_ibge", "censo")) |>
    arrange(codigo_ibge, censo)
  stopifnot(nrow(ind) == 11140, !anyNA(ind))

  dic <- tibble::tribble(
    ~arquivo, ~variavel, ~descricao,
    "base_municipal", "codigo_ibge", "Código do município no IBGE, 7 dígitos",
    "base_municipal", "uf", "Código da unidade da federação no IBGE",
    "base_municipal", "regiao", "Região do Brasil",
    "base_municipal", "ano", "Ano civil da notificação ou da internação",
    "base_municipal", "populacao", "População residente estimada (RIPSA, DATASUS)",
    "base_municipal", "casos_provaveis", "Notificações de dengue por município de residência, exceto as descartadas (SINAN)",
    "base_municipal", "casos_confirmados", "Casos classificados como dengue, dengue com sinais de alarme ou dengue grave, incluindo os códigos 1 a 4 da classificação anterior (SINAN)",
    "base_municipal", "casos_inconclusivos", "Casos com classificação final inconclusiva, código 8 (SINAN). Confirmados e inconclusivos podem somar menos que os prováveis, porque há casos sem classificação",
    "base_municipal", "internacoes", "Internações por dengue no SUS, CID-10 A90 e A91, por município de residência (SIH/SUS)",
    "base_municipal", "vinculos_planos_saude", "Vínculos a planos de assistência médica em junho (ANS)",
    "base_municipal", "equipes_saude_familia", "Equipes de Saúde da Família em junho (CNES)",
    "indicadores", "codigo_ibge", "Código do município no IBGE, 7 dígitos",
    "indicadores", "censo", "Ano do Censo: 2010 (usado em 2014 a 2019) ou 2022 (usado em 2020 a 2025)",
    "indicadores", "renda_per_capita", "Rendimento domiciliar mensal médio por pessoa, em reais correntes",
    "indicadores", "ensino_medio_ou_mais_pct", "Pessoas de 25 anos ou mais com ensino médio completo ou superior (%)",
    "indicadores", "sem_rede_agua_pct", "Domicílios sem abastecimento de água por rede geral (%)",
    "indicadores", "sem_esgoto_adequado_pct", "Domicílios sem rede de esgoto ou fossa séptica (%)",
    "indicadores", "sem_coleta_lixo_pct", "Domicílios sem coleta de lixo (%)",
    "indicadores", "populacao_urbana_pct", "População em domicílios urbanos (%)")
  dir.create(destino, showWarnings = FALSE)
  g <- function(x, n) utils::write.csv(x, file.path(destino, n), row.names = FALSE, na = "", fileEncoding = "UTF-8")
  g(base, "base_municipal_dengue_2014_2025.csv")
  g(ind, "indicadores_socioambientais_2010_2022.csv")
  g(dic, "dicionario_de_dados.csv")
  message("Base publica salva em ", destino, ": ", nrow(base), " linhas e ", nrow(ind), " linhas de indicadores")
  invisible(NULL)
}
executar_etapa113()
