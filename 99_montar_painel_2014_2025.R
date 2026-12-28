# ============================================================
# 99 — Painel município-ano 2014–2025 (série longa)
#
# Regras (as mesmas do painel 2022–2025, cenário A):
#   - Casos prováveis do SINAN nacional, município de residência,
#     ano do arquivo. 2022–2025 vêm da etapa 59 sem alteração.
#   - 2014–2021 vêm da etapa 97 (contagem do CSV completo; município
#     ausente no CSV = zero registros, como na regra da etapa 59).
#   - Distrito Federal: códigos 53xxxx (RAs) somados em 5300108.
#   - Boa Esperança do Norte (510183/5101837) somada a Sorriso (5107925).
#   - População: estimativas RIPSA/MS (etapa 96) para 2014–2021;
#     2022–2025 igual à etapa 59.
#   - Estratificadores: Censo 2010 (etapa 98) para 2014–2019 e
#     Censo 2022 (etapa 56) para 2020–2025.
#   - Espírito Santo: mesma fonte do cenário A (SINAN nacional),
#     com sinalização dos anos de cobertura incompleta.
# Só lê bases anteriores; grava a base nova em dados_tratados/serie_longa.
# ============================================================

executar_etapa99 <- function() {

  for (p in c("dplyr", "tidyr", "tibble")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages(library(dplyr))
  mostrar <- function(x, n = 40) print(tibble::as_tibble(x), n = n, width = Inf)

  pasta_int <- "dados_tratados/integracao_nacional"
  pasta_sl <- "dados_tratados/serie_longa"
  arq <- c(
    e59 = file.path(pasta_int, "br_59_sensibilidade_municipios_sem_registros.rds"),
    e56 = file.path(pasta_int, "br_56_estratificadores_referencia_2022.rds"),
    e93 = file.path(pasta_int, "br_93_indicadores_deteccao.rds"),
    e97 = file.path(pasta_sl, "br_97_sinan_municipal_2014_2021.rds"),
    e96 = file.path(pasta_sl, "br_96_populacao_ms_2014_2025.rds"),
    e98 = file.path(pasta_sl, "br_98_indicadores_censo2010.rds")
  )
  if (any(!file.exists(arq))) stop("Faltam arquivos:\n", paste(arq[!file.exists(arq)], collapse = "\n"))

  # ----------------------------------------------------------
  message("1/6 — Painel 2022–2025 (etapa 59) e malha de municípios...")
  # ----------------------------------------------------------
  p22 <- readRDS(arq[["e59"]])$base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    transmute(codigo_ibge = as.character(codigo_ibge), ano = as.integer(ano),
              populacao = as.numeric(populacao),
              casos = as.numeric(casos_fonte_sensibilidade_59))
  malha <- sort(unique(p22$codigo_ibge))
  if (length(malha) != 5570) stop("A malha da etapa 59 deveria ter 5.570 municípios.")
  message("   Boa Esperança do Norte (5101837) na malha? ", "5101837" %in% malha)

  # Indicadores de detecção 2022–2025 (etapa 93)
  det22 <- readRDS(arq[["e93"]])$municipio_ano |>
    transmute(codigo_ibge = as.character(codigo_ibge), ano = as.integer(ano),
              confirmados_10_12, n_criterio, pct_lab, pct_inconcl)

  # ----------------------------------------------------------
  message("2/6 — Casos 2014–2021 (etapa 97) na mesma malha...")
  # ----------------------------------------------------------
  recod <- function(cod6) {
    cod6 <- substr(trimws(as.character(cod6)), 1, 6)
    cod6[substr(cod6, 1, 2) == "53"] <- "530010"     # DF e regiões administrativas
    cod6[cod6 == "510183"] <- "510792"               # Boa Esperança do Norte -> Sorriso
    cod6
  }
  chave <- tibble::tibble(codigo_ibge = malha, cod6 = substr(malha, 1, 6))

  s97 <- readRDS(arq[["e97"]]) |>
    mutate(cod6 = recod(cod6)) |>
    group_by(cod6, ano) |>
    summarise(across(c(casos, confirmados_10_12, inconclusivos, conf_lab, conf_clin_epi), sum),
              .groups = "drop")

  sem_par <- s97 |> anti_join(chave, by = "cod6")
  message("\nCasos 2014–2021 com código fora da malha (residência ignorada ou inválida):")
  mostrar(sem_par |> group_by(ano) |>
            summarise(casos_fora = sum(casos), .groups = "drop") |>
            left_join(s97 |> group_by(ano) |> summarise(total = sum(casos)), by = "ano") |>
            mutate(pct = round(100 * casos_fora / total, 2)))

  # ----------------------------------------------------------
  message("3/6 — População 2014–2021 (etapa 96)...")
  # ----------------------------------------------------------
  pop <- readRDS(arq[["e96"]]) |>
    mutate(cod6 = recod(cod6)) |>
    filter(ano %in% 2014:2021) |>
    group_by(cod6, ano) |>
    summarise(populacao = sum(populacao, na.rm = TRUE), .groups = "drop")

  p14 <- tidyr::expand_grid(chave, ano = 2014:2021) |>
    left_join(pop, by = c("cod6", "ano")) |>
    left_join(s97, by = c("cod6", "ano")) |>
    mutate(across(c(casos, confirmados_10_12, inconclusivos, conf_lab, conf_clin_epi),
                  ~ coalesce(.x, 0)),
           n_criterio = conf_lab + conf_clin_epi,
           pct_lab = 100 * conf_lab / pmax(n_criterio, 1),
           pct_inconcl = 100 * inconclusivos / pmax(casos, 1)) |>
    select(codigo_ibge, ano, populacao, casos, confirmados_10_12, n_criterio, pct_lab, pct_inconcl)

  if (anyNA(p14$populacao) || any(p14$populacao <= 0)) {
    message("Municípios-ano sem população em 2014–2021:")
    mostrar(p14 |> filter(is.na(populacao) | populacao <= 0) |> count(codigo_ibge))
    stop("Há municípios sem população; confira antes de seguir.")
  }

  # ----------------------------------------------------------
  message("4/6 — Juntando 2014–2025 e o censo de referência...")
  # ----------------------------------------------------------
  painel <- bind_rows(
    p14,
    p22 |> left_join(det22, by = c("codigo_ibge", "ano"))
  ) |>
    mutate(
      uf = substr(codigo_ibge, 1, 2),
      regiao = case_when(
        substr(codigo_ibge, 1, 1) == "1" ~ "Norte",
        substr(codigo_ibge, 1, 1) == "2" ~ "Nordeste",
        substr(codigo_ibge, 1, 1) == "3" ~ "Sudeste",
        substr(codigo_ibge, 1, 1) == "4" ~ "Sul",
        substr(codigo_ibge, 1, 1) == "5" ~ "Centro-Oeste"
      ),
      censo_ref = if_else(ano <= 2019, 2010L, 2022L),
      flag_pandemia = ano %in% 2020:2021,
      flag_es_cobertura = uf == "32" & ano %in% 2020:2022
    ) |>
    arrange(codigo_ibge, ano)

  if (nrow(painel) != 5570 * 12) stop("O painel deveria ter 66.840 linhas.")

  # Estratificadores em formato longo, por censo
  e56 <- readRDS(arq[["e56"]])$atribuicao_municipal |>
    transmute(codigo_ibge = as.character(codigo_ibge), estratificador,
              valor = valor_2022, censo_ref = 2022L)
  e98 <- readRDS(arq[["e98"]])$indicadores_2010 |>
    transmute(codigo_ibge, estratificador, valor = valor_2010, censo_ref = 2010L)
  estrat <- bind_rows(e56, e98) |> filter(codigo_ibge %in% malha)

  message("\nCobertura dos estratificadores na malha (deve ser 5.570 em cada):")
  mostrar(estrat |> group_by(censo_ref, estratificador) |>
            summarise(municipios = sum(!is.na(valor)), .groups = "drop"))

  # ----------------------------------------------------------
  message("5/6 — Conferências da série...")
  # ----------------------------------------------------------
  message("\nBrasil por ano:")
  mostrar(painel |> group_by(ano) |>
            summarise(casos = sum(casos), populacao = sum(populacao),
                      incidencia = round(casos / populacao * 1e5, 1),
                      municipios_zero = sum(casos == 0),
                      pct_inconcl = round(100 * sum(pct_inconcl * casos / 100, na.rm = TRUE) /
                                            sum(casos), 1),
                      .groups = "drop"))

  message("\nIncidência por região e ano (por 100 mil):")
  mostrar(painel |> group_by(regiao, ano) |>
            summarise(inc = round(sum(casos) / sum(populacao) * 1e5), .groups = "drop") |>
            tidyr::pivot_wider(names_from = regiao, values_from = inc))

  message("\nEspírito Santo por ano (casos no SINAN nacional):")
  mostrar(painel |> filter(uf == "32") |> group_by(ano) |>
            summarise(casos = sum(casos), inc = round(sum(casos) / sum(populacao) * 1e5),
                      .groups = "drop"))

  # ----------------------------------------------------------
  message("6/6 — Salvando...")
  # ----------------------------------------------------------
  saveRDS(list(
    painel = painel,
    estratificadores = estrat,
    casos_fora_malha = sem_par,
    notas = c(
      "Casos prováveis, SINAN nacional (cenário A), residência, ano do arquivo.",
      "2022-2025 idênticos à etapa 59; 2014-2021 da etapa 97 (ausência no CSV = zero).",
      "DF: códigos 53xxxx somados em 5300108. Boa Esperança do Norte somada a Sorriso.",
      "População: RIPSA/MS (TabNet 2000-2026) 2014-2021; etapa 59 para 2022-2025.",
      "Estratificadores: Censo 2010 para 2014-2019; Censo 2022 para 2020-2025.",
      "flag_es_cobertura: ES com cobertura incompleta no SINAN nacional (2020-2022).",
      "flag_pandemia: 2020-2021."
    )
  ), file.path(pasta_sl, "br_99_painel_2014_2025.rds"))

  message("Pronto. Copie a saída a partir de 'Casos 2014–2021 com código fora da malha' e envie no chat.")
  invisible(painel)
}

resultado99 <- executar_etapa99()
