# ============================================================
# 55 — Integrar escolaridade e densidade à base nacional
# Indicadores contextuais de 2022; casos de 2022–2025.
# Preserva todas as colunas e linhas da base anterior.
# ============================================================

executar_etapa55 <- function() {
  
  library(dplyr)
  library(tibble)
  
  pasta <- "dados_tratados/integracao_nacional"
  
  arquivo_base <- file.path(
    pasta,
    "br_47_base_quintis_2022_2025.rds"
  )
  
  arquivo_indicadores <- paste0(
    "dados_tratados/",
    "ibge_54_escolaridade_densidade_2022.rds"
  )
  
  if (!all(file.exists(c(arquivo_base, arquivo_indicadores)))) {
    stop("Arquivo da etapa 47 ou 54 não encontrado.")
  }
  
  message("1/4 — Lendo e conferindo as bases...")
  
  base <- readRDS(arquivo_base) |>
    as_tibble()
  
  resultado54 <- readRDS(arquivo_indicadores)
  
  indicadores <- resultado54$indicadores |>
    as_tibble()
  
  colunas_escolaridade <- c(
    "pct_sem_instrucao_fundamental_incompleto",
    "pct_fundamental_completo_medio_incompleto",
    "pct_medio_completo_superior_incompleto",
    "pct_superior_completo"
  )
  
  colunas_indicadores <- c(
    "codigo_ibge",
    "total_25_mais",
    colunas_escolaridade,
    "populacao_censo_2022",
    "area_km2_2022",
    "densidade_ibge_2022",
    "flag_revisar_escolaridade",
    "ano_referencia"
  )
  
  faltantes <- setdiff(
    colunas_indicadores,
    names(indicadores)
  )
  
  if (length(faltantes) > 0) {
    stop(
      "Colunas ausentes nos indicadores: ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  stopifnot(
    all(c(
      "codigo_ibge", "ano", "municipio",
      "populacao", "casos_a", "classificados_a",
      "painel_fixo_a"
    ) %in% names(base)),
    is.character(base$codigo_ibge),
    is.character(indicadores$codigo_ibge),
    !anyNA(base$codigo_ibge),
    !anyNA(indicadores$codigo_ibge),
    anyDuplicated(base[c("codigo_ibge", "ano")]) == 0L,
    anyDuplicated(indicadores$codigo_ibge) == 0L,
    all(indicadores$ano_referencia == 2022L),
    !anyNA(indicadores$flag_revisar_escolaridade),
    !any(indicadores$flag_revisar_escolaridade)
  )
  
  novos <- indicadores |>
    select(all_of(colunas_indicadores)) |>
    rename(
      populacao_25_mais_escolaridade_2022 = total_25_mais,
      ano_referencia_novos_indicadores = ano_referencia
    ) |>
    mutate(tem_indicadores_ibge_2022 = TRUE)
  
  conflitos <- intersect(
    setdiff(names(novos), "codigo_ibge"),
    names(base)
  )
  
  if (length(conflitos) > 0) {
    stop(
      "A base já contém colunas com estes nomes: ",
      paste(conflitos, collapse = ", "),
      ". Verifique a origem antes de substituir."
    )
  }
  
  message("2/4 — Integrando por código IBGE...")
  
  integrada <- base |>
    left_join(
      novos,
      by = "codigo_ibge",
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    mutate(
      tem_indicadores_ibge_2022 = coalesce(
        tem_indicadores_ibge_2022, FALSE
      ),
      escolaridade_disponivel = if_all(
        all_of(colunas_escolaridade),
        ~ !is.na(.x) & is.finite(.x)
      ),
      densidade_disponivel =
        !is.na(densidade_ibge_2022) &
        is.finite(densidade_ibge_2022) &
        densidade_ibge_2022 >= 0
    )
  
  message("3/4 — Conferindo preservação e cobertura...")
  
  # Confere cada valor e cada NA de todas as colunas antigas.
  # Também verifica que a ordem e o número de linhas não mudaram.
  preservadas <- vapply(
    names(base),
    function(nome) identical(
      base[[nome]],
      integrada[[nome]]
    ),
    logical(1)
  )
  
  stopifnot(
    nrow(integrada) == nrow(base),
    all(preservadas),
    anyDuplicated(
      integrada[c("codigo_ibge", "ano")]
    ) == 0L
  )
  
  cobertura <- integrada |>
    group_by(ano) |>
    summarise(
      linhas = n(),
      com_escolaridade = sum(escolaridade_disponivel),
      com_densidade = sum(densidade_disponivel),
      sem_correspondencia = sum(!tem_indicadores_ibge_2022),
      municipios_painel_fixo = sum(painel_fixo_a %in% TRUE),
      painel_sem_escolaridade = sum(
        (painel_fixo_a %in% TRUE) & !escolaridade_disponivel
      ),
      painel_sem_densidade = sum(
        (painel_fixo_a %in% TRUE) & !densidade_disponivel
      ),
      .groups = "drop"
    )
  
  pendencias <- integrada |>
    filter(
      !escolaridade_disponivel |
        !densidade_disponivel
    ) |>
    select(
      codigo_ibge, municipio, ano,
      tem_indicadores_ibge_2022,
      escolaridade_disponivel,
      densidade_disponivel,
      painel_fixo_a
    )
  
  indicadores_fora_base <- novos |>
    anti_join(
      base |> distinct(codigo_ibge),
      by = "codigo_ibge"
    ) |>
    select(codigo_ibge)
  
  message("4/4 — Salvando e relendo a base ampliada...")
  
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  
  saida <- file.path(
    pasta,
    "br_55_base_nacional_indicadores_2022_2025.rds"
  )
  
  base_salvar <- as.data.frame(integrada)
  
  saveRDS(
    base_salvar,
    saida,
    version = 2,
    compress = FALSE
  )
  
  stopifnot(identical(base_salvar, readRDS(saida)))
  
  notas <- c(
    "ETAPA 55 — INTEGRAÇÃO DOS INDICADORES",
    "Escolaridade: população de 25 anos ou mais, Censo 2022.",
    "Percentuais representam o perfil educacional municipal.",
    "Densidade: valor publicado na tabela 4714, referência 2022.",
    "Indicadores de 2022 repetidos nos anos de 2022 a 2025.",
    "População anual das taxas preservada.",
    "População censitária armazenada em coluna separada.",
    "Todas as colunas e linhas anteriores preservadas.",
    "Ausências não foram imputadas.",
    "Analfabetismo antigo preservado para rastreabilidade.",
    "Escolaridade passa a ser a dimensão educacional planejada.",
    "Nenhum novo quintil foi criado.",
    "Nenhuma taxa foi recalculada."
  )
  
  writeLines(
    notas,
    file.path(pasta, "br_55_notas_integracao.txt")
  )
  
  cat("\nCOBERTURA DOS NOVOS INDICADORES\n")
  print(cobertura, n = Inf, width = Inf)
  
  cat("\nPENDÊNCIAS DE INTEGRAÇÃO\n")
  print(pendencias, n = Inf, width = Inf)
  
  cat("\nCÓDIGOS DOS INDICADORES AUSENTES NA BASE NACIONAL\n")
  print(indicadores_fora_base, n = Inf, width = Inf)
  
  cat("\nPRESERVAÇÃO DA BASE ANTERIOR\n")
  cat("Linhas antes:", nrow(base), "\n")
  cat("Linhas depois:", nrow(integrada), "\n")
  cat("Todas as colunas antigas idênticas:", all(preservadas), "\n")
  
  message(
    "\nEtapa 55 concluída.",
    "\nBase ampliada salva e relida com sucesso.",
    "\nCasos, denominadores e painel fixo preservados."
  )
  
  invisible(list(
    cobertura = cobertura,
    pendencias = pendencias,
    arquivo = saida
  ))
}

integracao55 <- executar_etapa55()