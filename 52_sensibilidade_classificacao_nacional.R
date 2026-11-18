# ============================================================
# 52 — Sensibilidade à classificação final
# Brasil, 2022–2025 | Cenário A
# Painel fixo, quintis nacionais e denominadores preservados.
# Não modifica a base principal. Não exporta tabelas CSV.
# ============================================================

executar_etapa52 <- function() {
  
  library(dplyr)
  library(tidyr)
  library(tibble)
  
  pasta <- "dados_tratados/integracao_nacional"
  
  arquivo <- file.path(
    pasta,
    "br_47_base_quintis_2022_2025.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop("Arquivo não encontrado: ", arquivo)
  }
  
  message("1/5 — Lendo e validando a base...")
  
  base <- readRDS(arquivo) |>
    as_tibble()
  
  obrigatorias <- c(
    "codigo_ibge", "ano", "populacao",
    "quintil", "quintil_renda",
    "casos_a", "classificados_a", "painel_fixo_a"
  )
  
  faltantes <- setdiff(obrigatorias, names(base))
  
  if (length(faltantes) > 0) {
    stop(
      "Colunas ausentes: ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  stopifnot(
    is.logical(base$painel_fixo_a),
    !anyNA(base$painel_fixo_a),
    is.numeric(base$populacao),
    is.numeric(base$casos_a),
    is.numeric(base$classificados_a),
    anyDuplicated(base[c("codigo_ibge", "ano")]) == 0L
  )
  
  painel <- base |>
    filter(
      ano %in% 2022:2025,
      painel_fixo_a
    )
  
  # Não converter ausência de classificação agregada em zero.
  # Os zeros já calculados na agregação original são preservados.
  if (
    anyNA(painel$casos_a) ||
    anyNA(painel$classificados_a)
  ) {
    stop(
      "Há contagens ausentes no painel fixo. ",
      "Verificar a agregação antes de continuar; ",
      "não substituir esses NA automaticamente por zero."
    )
  }
  
  stopifnot(
    nrow(painel) > 0,
    !anyNA(painel$codigo_ibge),
    !anyNA(painel$quintil),
    !anyNA(painel$quintil_renda),
    !anyNA(painel$populacao),
    all(is.finite(painel$populacao)),
    all(painel$populacao > 0),
    all(is.finite(painel$casos_a)),
    all(is.finite(painel$classificados_a)),
    all(painel$casos_a >= 0),
    all(painel$classificados_a >= 0),
    all(painel$casos_a == floor(painel$casos_a)),
    all(painel$classificados_a ==
          floor(painel$classificados_a)),
    all(painel$classificados_a <= painel$casos_a),
    all(painel$quintil %in% 1:5)
  )
  
  estrutura <- painel |>
    group_by(codigo_ibge) |>
    summarise(
      anos = n_distinct(ano),
      quintis = n_distinct(quintil),
      .groups = "drop"
    )
  
  stopifnot(
    nrow(estrutura) == 4451L,
    all(estrutura$anos == 4L),
    all(estrutura$quintis == 1L),
    nrow(painel) == 4451L * 4L
  )
  
  message("2/5 — Calculando taxas com denominadores idênticos...")
  
  taxas <- painel |>
    group_by(ano, quintil, quintil_renda) |>
    summarise(
      municipios = n(),
      populacao_total = sum(populacao),
      casos_atual = sum(as.double(casos_a)),
      casos_10_12 = sum(as.double(classificados_a)),
      municipios_sem_registros_10_12 =
        sum(classificados_a == 0),
      .groups = "drop"
    ) |>
    mutate(
      registros_fora_10_12 = casos_atual - casos_10_12,
      taxa_atual_100mil =
        100000 * casos_atual / populacao_total,
      taxa_10_12_100mil =
        100000 * casos_10_12 / populacao_total,
      diferenca_taxa_restrita_menos_atual =
        taxa_10_12_100mil - taxa_atual_100mil,
      percentual_fora_10_12 = if_else(
        casos_atual > 0,
        100 * registros_fora_10_12 / casos_atual,
        NA_real_
      )
    ) |>
    arrange(ano, quintil)
  
  stopifnot(
    nrow(taxas) == 20L,
    all(taxas$casos_10_12 <= taxas$casos_atual)
  )
  
  message("3/5 — Comparando desigualdades entre Q1 e Q5...")
  
  extremos <- taxas |>
    filter(quintil %in% c(1, 5)) |>
    select(
      ano, quintil,
      taxa_atual_100mil, taxa_10_12_100mil
    ) |>
    pivot_longer(
      cols = c(taxa_atual_100mil, taxa_10_12_100mil),
      names_to = "definicao",
      values_to = "taxa"
    ) |>
    mutate(
      definicao = recode(
        definicao,
        taxa_atual_100mil = "Atual",
        taxa_10_12_100mil = "Classificações 10–12"
      ),
      quintil = paste0("q", quintil)
    ) |>
    pivot_wider(
      names_from = quintil,
      values_from = taxa,
      names_prefix = "taxa_"
    ) |>
    mutate(
      diferenca_q1_menos_q5 = taxa_q1 - taxa_q5,
      razao_q1_sobre_q5 = if_else(
        taxa_q5 > 0,
        taxa_q1 / taxa_q5,
        NA_real_
      )
    ) |>
    arrange(ano, definicao)
  
  comparacao_extremos <- extremos |>
    select(
      ano, definicao,
      diferenca_q1_menos_q5, razao_q1_sobre_q5
    ) |>
    mutate(
      definicao = if_else(
        definicao == "Atual", "atual", "restrita"
      )
    ) |>
    pivot_wider(
      names_from = definicao,
      values_from = c(
        diferenca_q1_menos_q5,
        razao_q1_sobre_q5
      )
    ) |>
    mutate(
      mudanca_diferenca =
        diferenca_q1_menos_q5_restrita -
        diferenca_q1_menos_q5_atual,
      mudanca_razao =
        razao_q1_sobre_q5_restrita -
        razao_q1_sobre_q5_atual
    )
  
  message("4/5 — Conferindo a conservação das contagens...")
  
  antes <- painel |>
    group_by(ano) |>
    summarise(
      municipios_antes = n(),
      populacao_antes = sum(populacao),
      casos_atual_antes = sum(as.double(casos_a)),
      casos_10_12_antes = sum(as.double(classificados_a)),
      .groups = "drop"
    )
  
  depois <- taxas |>
    group_by(ano) |>
    summarise(
      municipios_depois = sum(municipios),
      populacao_depois = sum(populacao_total),
      casos_atual_depois = sum(casos_atual),
      casos_10_12_depois = sum(casos_10_12),
      .groups = "drop"
    )
  
  conferencia <- full_join(
    antes, depois,
    by = "ano",
    relationship = "one-to-one"
  ) |>
    mutate(
      diferenca_municipios =
        municipios_depois - municipios_antes,
      diferenca_populacao =
        populacao_depois - populacao_antes,
      diferenca_casos_atual =
        casos_atual_depois - casos_atual_antes,
      diferenca_casos_10_12 =
        casos_10_12_depois - casos_10_12_antes
    )
  
  diferencas <- conferencia |>
    select(starts_with("diferenca_"))
  
  stopifnot(
    !anyNA(diferencas),
    all(as.matrix(diferencas) == 0)
  )
  
  message("5/5 — Salvando e relendo os resultados...")
  
  resultado <- list(
    taxas = as.data.frame(taxas),
    extremos = as.data.frame(extremos),
    comparacao_extremos = as.data.frame(comparacao_extremos),
    conferencia = as.data.frame(conferencia),
    notas = c(
      "Cenário A; ano civil da notificação; 2022–2025.",
      "Mesmo painel de 4.451 municípios nas duas definições.",
      "Quintis nacionais de renda de 2022 preservados.",
      "Taxa = soma dos casos / soma da população * 100.000.",
      "Numerador atual: casos_a da etapa 47.",
      "Numerador restrito: classificados_a, códigos 10–12.",
      "Zeros existentes no numerador restrito foram preservados.",
      "Nenhuma contagem ausente foi convertida em zero.",
      "Fora de 10–12 não significa necessariamente descartado.",
      "Análise restrita não substitui automaticamente a principal.",
      "Resultados descritivos; não demonstram efeito causal da renda."
    )
  )
  
  saida <- file.path(
    pasta,
    "br_52_sensibilidade_classificacao.rds"
  )
  
  saveRDS(
    resultado,
    saida,
    version = 2,
    compress = FALSE
  )
  
  stopifnot(identical(resultado, readRDS(saida)))
  
  cat("\nTAXAS E PARTICIPAÇÃO DOS REGISTROS FORA DE 10–12\n")
  print(
    taxas |>
      select(
        ano, quintil_renda, municipios,
        casos_atual, casos_10_12,
        taxa_atual_100mil, taxa_10_12_100mil,
        percentual_fora_10_12,
        municipios_sem_registros_10_12
      ),
    n = Inf, width = Inf
  )
  
  cat("\nDESIGUALDADES ENTRE Q1 E Q5\n")
  print(extremos, n = Inf, width = Inf)
  
  cat("\nMUDANÇA DAS MEDIDAS DE DESIGUALDADE\n")
  print(comparacao_extremos, n = Inf, width = Inf)
  
  cat("\nCONFERÊNCIA — DIFERENÇAS DEVEM SER ZERO\n")
  print(
    conferencia |>
      select(ano, starts_with("diferenca_")),
    n = Inf, width = Inf
  )
  
  message(
    "\nEtapa 52 concluída.",
    "\nDuas definições comparadas no mesmo painel.",
    "\nResultado RDS salvo e relido com sucesso.",
    "\nBase principal preservada."
  )
  
  invisible(resultado)
}

sensibilidade52 <- executar_etapa52()