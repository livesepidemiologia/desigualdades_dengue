# ============================================================
# 49 — Composição regional, disponibilidade e taxas por quintil
# Cenário A, 2022–2025
# Mantém os quintis nacionais de renda de 2022
# ============================================================

executar_etapa49 <- function() {
  
  library(dplyr)
  library(tidyr)
  library(tibble)
  
  pasta <- "dados_tratados/integracao_nacional"
  
  arquivo <- file.path(
    pasta,
    "br_47_base_quintis_2022_2025.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop("Base não encontrada. Confira a etapa 47.")
  }
  
  message("1/4 — Lendo e conferindo a base...")
  
  base <- readRDS(arquivo)
  
  campos <- c(
    "codigo_ibge", "ano", "quintil", "populacao",
    "casos_a", "disponivel_a", "painel_fixo_a",
    "populacao_valida", "flag_df_parcial",
    "flag_territorio_mt"
  )
  
  stopifnot(
    all(campos %in% names(base)),
    !anyDuplicated(base[c("codigo_ibge", "ano")]),
    setequal(unique(base$ano), 2022:2025),
    !anyNA(base$disponivel_a),
    !anyNA(base$painel_fixo_a)
  )
  
  base <- base |>
    mutate(
      regiao = case_when(
        substr(codigo_ibge, 1, 1) == "1" ~ "Norte",
        substr(codigo_ibge, 1, 1) == "2" ~ "Nordeste",
        substr(codigo_ibge, 1, 1) == "3" ~ "Sudeste",
        substr(codigo_ibge, 1, 1) == "4" ~ "Sul",
        substr(codigo_ibge, 1, 1) == "5" ~ "Centro-Oeste",
        TRUE ~ NA_character_
      )
    )
  
  stopifnot(!anyNA(base$regiao))
  
  regioes <- c(
    "Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste"
  )
  
  # Universo de referência: municípios com quintil nacional.
  referencia <- base |>
    filter(ano == 2022, !is.na(quintil)) |>
    select(codigo_ibge, regiao, quintil, painel_fixo_a)
  
  stopifnot(
    nrow(referencia) == 5570L,
    !anyDuplicated(referencia$codigo_ibge)
  )
  
  # 2. Composição e disponibilidade ---------------------------
  
  message("2/4 — Conferindo composição regional e disponibilidade...")
  
  composicao <- referencia |>
    count(regiao, quintil, name = "municipios_referencia") |>
    complete(
      regiao = regioes,
      quintil = 1:5,
      fill = list(municipios_referencia = 0L)
    ) |>
    group_by(quintil) |>
    mutate(
      percentual_regiao_no_quintil =
        100 * municipios_referencia / sum(municipios_referencia)
    ) |>
    ungroup()
  
  matriz_regioes <- composicao |>
    select(regiao, quintil, municipios_referencia) |>
    pivot_wider(
      names_from = quintil,
      values_from = municipios_referencia,
      names_prefix = "Q"
    )
  
  disponibilidade <- base |>
    filter(!is.na(quintil)) |>
    group_by(ano, regiao, quintil) |>
    summarise(
      municipios_referencia = n(),
      municipios_disponiveis = sum(disponivel_a),
      municipios_painel_fixo = sum(painel_fixo_a),
      populacao_referencia = sum(
        populacao[populacao_valida]
      ),
      populacao_disponivel = sum(
        populacao[disponivel_a]
      ),
      .groups = "drop"
    ) |>
    mutate(
      percentual_municipios_disponiveis =
        100 * municipios_disponiveis / municipios_referencia,
      percentual_populacao_disponivel =
        100 * populacao_disponivel / populacao_referencia
    )
  
  # Percentuais descrevem disponibilidade na base.
  # Não medem a proporção de casos efetivamente notificados.
  cobertura_quintis <- base |>
    filter(!is.na(quintil)) |>
    group_by(ano, quintil) |>
    summarise(
      municipios_referencia = n(),
      municipios_disponiveis = sum(disponivel_a),
      municipios_painel_fixo = sum(painel_fixo_a),
      .groups = "drop"
    ) |>
    mutate(
      percentual_disponiveis =
        100 * municipios_disponiveis / municipios_referencia,
      percentual_painel_fixo =
        100 * municipios_painel_fixo / municipios_referencia
    )
  
  # 3. Taxas regionais nos dois conjuntos ---------------------
  
  message("3/4 — Calculando taxas regionais por quintil...")
  
  analise <- bind_rows(
    base |>
      filter(disponivel_a) |>
      mutate(conjunto = "anual"),
    
    base |>
      filter(painel_fixo_a) |>
      mutate(conjunto = "fixo")
  )
  
  stopifnot(
    !anyNA(analise$casos_a),
    all(is.finite(analise$casos_a)),
    all(analise$casos_a >= 0),
    all(is.finite(analise$populacao)),
    all(analise$populacao > 0)
  )
  
  taxas_observadas <- analise |>
    group_by(conjunto, ano, regiao, quintil) |>
    summarise(
      municipios = n(),
      casos_total = sum(casos_a),
      populacao_total = sum(populacao),
      municipios_df_parcial = sum(flag_df_parcial),
      municipios_mt_sinalizados = sum(flag_territorio_mt),
      .groups = "drop"
    ) |>
    mutate(
      taxa_100mil = 100000 * casos_total / populacao_total
    )
  
  # Exibir também combinações sem municípios ou sem informação.
  # Apenas o número de municípios recebe zero.
  # Casos, população analisada e taxa permanecem NA.
  grade <- expand_grid(
    conjunto = c("anual", "fixo"),
    ano = 2022:2025,
    regiao = regioes,
    quintil = 1:5
  )
  
  taxas <- grade |>
    left_join(
      taxas_observadas,
      by = c("conjunto", "ano", "regiao", "quintil"),
      relationship = "one-to-one"
    ) |>
    left_join(
      composicao |>
        select(regiao, quintil, municipios_referencia),
      by = c("regiao", "quintil"),
      relationship = "many-to-one"
    ) |>
    mutate(
      municipios = coalesce(municipios, 0L),
      situacao = case_when(
        municipios_referencia == 0L ~
          "Sem municípios desse quintil na região",
        municipios == 0L ~
          "Sem municípios elegíveis neste conjunto e ano",
        TRUE ~ "Taxa calculada"
      )
    )
  
  # Conferência independente dos totais antes e depois.
  antes <- analise |>
    group_by(conjunto, ano) |>
    summarise(
      casos_antes = sum(casos_a),
      populacao_antes = sum(populacao),
      .groups = "drop"
    )
  
  depois <- taxas_observadas |>
    group_by(conjunto, ano) |>
    summarise(
      casos_depois = sum(casos_total),
      populacao_depois = sum(populacao_total),
      .groups = "drop"
    )
  
  conferencia <- antes |>
    full_join(
      depois,
      by = c("conjunto", "ano"),
      relationship = "one-to-one"
    ) |>
    mutate(
      diferenca_casos = casos_depois - casos_antes,
      diferenca_populacao = populacao_depois - populacao_antes
    )
  
  stopifnot(
    nrow(taxas) == 200L,
    !anyNA(conferencia$diferenca_casos),
    !anyNA(conferencia$diferenca_populacao),
    all(conferencia$diferenca_casos == 0),
    all(conferencia$diferenca_populacao == 0),
    all(is.na(taxas$taxa_100mil[taxas$municipios == 0L]))
  )
  
  # Tabela compacta apenas para apresentação no console.
  taxas_fixas <- taxas |>
    filter(conjunto == "fixo") |>
    select(ano, regiao, quintil, taxa_100mil) |>
    pivot_wider(
      names_from = quintil,
      values_from = taxa_100mil,
      names_prefix = "Q"
    ) |>
    arrange(ano, match(regiao, regioes))
  
  # 4. Salvar resultados em novos RDS -------------------------
  
  message("4/4 — Salvando e validando os resultados...")
  
  resultados <- list(
    br_49_composicao_regional = composicao,
    br_49_disponibilidade_regiao_quintil = disponibilidade,
    br_49_cobertura_quintis = cobertura_quintis,
    br_49_taxas_regionais_quintis = taxas,
    br_49_conservacao_contagens = conferencia
  )
  
  for (nome in names(resultados)) {
    
    objeto <- as.data.frame(resultados[[nome]])
    destino <- file.path(pasta, paste0(nome, ".rds"))
    
    saveRDS(objeto, destino, version = 2, compress = FALSE)
    
    if (!identical(objeto, readRDS(destino))) {
      stop("Falha na validação de: ", nome)
    }
  }
  
  writeLines(
    c(
      "ETAPA 49 — COMPOSIÇÃO REGIONAL E DISPONIBILIDADE",
      paste("Processamento:", Sys.Date()),
      "Cenário A: SINAN nacional, 2022–2025.",
      "Quintis nacionais de renda de 2022 preservados.",
      "Não foram criados quintis específicos de cada região.",
      "Disponibilidade de dados não certifica completude da vigilância.",
      "Taxas calculadas por soma dos casos / soma da população.",
      "Combinações sem municípios elegíveis permanecem sem taxa.",
      "Ausência de contagem não foi convertida em zero.",
      "Taxas brutas descritivas, sem ajuste por idade ou outros fatores.",
      "DF parcial, mudanças territoriais de MT e limitação do ES preservados.",
      "Estratificação regional não demonstra causalidade."
    ),
    file.path(pasta, "br_49_notas_metodologicas.txt")
  )
  
  cat("\nCOMPOSIÇÃO REGIONAL DOS QUINTIS NACIONAIS\n")
  print(as_tibble(matriz_regioes), n = Inf, width = Inf)
  
  cat("\nDISPONIBILIDADE POR QUINTIL\n")
  print(as_tibble(cobertura_quintis), n = Inf, width = Inf)
  
  cat("\nTAXAS REGIONAIS — PAINEL FIXO — POR 100 MIL\n")
  print(as_tibble(taxas_fixas), n = Inf, width = Inf)
  
  cat("\nCONSERVAÇÃO DAS CONTAGENS\n")
  print(as_tibble(conferencia), n = Inf, width = Inf)
  
  message(
    "\nEtapa 49 concluída.",
    "\nResultados salvos e relidos com sucesso.",
    "\nBase nacional e quintis preservados."
  )
}

executar_etapa49()