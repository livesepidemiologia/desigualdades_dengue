# ============================================================
# 50 — Tamanho dos grupos regionais no painel fixo
# Usa os resultados da etapa 49, sem reler os microdados.
# ============================================================

executar_etapa50 <- function() {
  
  library(dplyr)
  library(tidyr)
  library(tibble)
  
  pasta <- "dados_tratados/integracao_nacional"
  
  arquivo <- file.path(
    pasta,
    "br_49_taxas_regionais_quintis.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop("Arquivo não encontrado. Execute a etapa 49.")
  }
  
  message("1/3 — Lendo os resultados regionais...")
  
  taxas <- readRDS(arquivo)
  
  campos <- c(
    "conjunto", "ano", "regiao", "quintil",
    "municipios", "municipios_referencia",
    "casos_total", "populacao_total",
    "taxa_100mil", "situacao"
  )
  
  stopifnot(all(campos %in% names(taxas)))
  
  fixo <- taxas |>
    filter(conjunto == "fixo") |>
    arrange(regiao, quintil, ano)
  
  stopifnot(
    nrow(fixo) == 100L,
    !anyDuplicated(fixo[c("ano", "regiao", "quintil")]),
    !anyNA(fixo$municipios),
    all(fixo$municipios >= 0)
  )
  
  # O número de municípios deve ser constante nos quatro anos.
  estabilidade <- fixo |>
    group_by(regiao, quintil) |>
    summarise(
      anos = n_distinct(ano),
      contagens_distintas = n_distinct(municipios),
      .groups = "drop"
    )
  
  stopifnot(
    all(estabilidade$anos == 4L),
    all(estabilidade$contagens_distintas == 1L)
  )
  
  message("2/3 — Organizando o tamanho dos grupos...")
  
  # Uma linha por região e quintil.
  grupos <- fixo |>
    select(
      regiao, quintil,
      municipios_referencia, municipios
    ) |>
    distinct() |>
    mutate(
      percentual_no_painel = NA_real_
    )
  
  possui_referencia <- grupos$municipios_referencia > 0
  
  grupos$percentual_no_painel[possui_referencia] <-
    100 * grupos$municipios[possui_referencia] /
    grupos$municipios_referencia[possui_referencia]
  
  matriz_municipios <- grupos |>
    select(regiao, quintil, municipios) |>
    pivot_wider(
      names_from = quintil,
      values_from = municipios,
      names_prefix = "Q"
    )
  
  # Selecionar os cinco menores grupos não vazios.
  # É uma prioridade de inspeção, não um limite de validade.
  menores <- grupos |>
    filter(municipios > 0) |>
    arrange(municipios, regiao, quintil) |>
    slice_head(n = 5)
  
  detalhe_menores <- fixo |>
    semi_join(
      menores,
      by = c("regiao", "quintil")
    ) |>
    select(
      ano, regiao, quintil, municipios,
      casos_total, populacao_total, taxa_100mil
    ) |>
    arrange(regiao, quintil, ano)
  
  sem_municipios <- grupos |>
    filter(municipios == 0)
  
  # Recalcular as taxas apenas onde há população analisada.
  com_taxa <- fixo |>
    filter(municipios > 0)
  
  stopifnot(
    all(is.finite(com_taxa$populacao_total)),
    all(com_taxa$populacao_total > 0),
    all(is.finite(com_taxa$casos_total)),
    all(com_taxa$casos_total >= 0),
    all(is.finite(com_taxa$taxa_100mil)),
    all(
      abs(
        com_taxa$taxa_100mil -
          100000 * com_taxa$casos_total /
          com_taxa$populacao_total
      ) < 1e-8
    ),
    all(is.na(fixo$taxa_100mil[fixo$municipios == 0]))
  )
  
  totais <- fixo |>
    group_by(ano) |>
    summarise(
      municipios = sum(municipios),
      casos = sum(casos_total, na.rm = TRUE),
      populacao = sum(populacao_total, na.rm = TRUE),
      .groups = "drop"
    )
  
  stopifnot(
    n_distinct(totais$municipios) == 1L,
    all(totais$municipios == 4451L)
  )
  
  message("3/3 — Salvando os resultados da conferência...")
  
  resultados <- list(
    br_50_tamanho_grupos = grupos,
    br_50_detalhe_painel_fixo = fixo,
    br_50_cinco_menores_grupos = detalhe_menores,
    br_50_totais_painel_fixo = totais
  )
  
  for (nome in names(resultados)) {
    
    objeto <- as.data.frame(resultados[[nome]])
    destino <- file.path(pasta, paste0(nome, ".rds"))
    
    saveRDS(
      objeto,
      destino,
      version = 2,
      compress = FALSE
    )
    
    if (!identical(objeto, readRDS(destino))) {
      stop("Falha na validação: ", nome)
    }
  }
  
  cat("\nMUNICÍPIOS NO PAINEL FIXO — REGIÃO E QUINTIL\n")
  print(as_tibble(matriz_municipios), n = Inf, width = Inf)
  
  cat("\nCINCO MENORES GRUPOS NÃO VAZIOS\n")
  print(as_tibble(menores), n = Inf, width = Inf)
  
  cat("\nCASOS, POPULAÇÃO E TAXAS DESSES GRUPOS\n")
  print(as_tibble(detalhe_menores), n = Inf, width = Inf)
  
  cat("\nCOMBINAÇÕES SEM MUNICÍPIOS NO PAINEL\n")
  print(as_tibble(sem_municipios), n = Inf, width = Inf)
  
  cat("\nTOTAIS DO PAINEL FIXO\n")
  print(as_tibble(totais), n = Inf, width = Inf)
  
  message(
    "\nEtapa 50 concluída.",
    "\nNenhum município foi excluído.",
    "\nGrupos pequenos foram identificados para interpretação."
  )
}

executar_etapa50()