# ============================================================
# 79b — Recuperar e exibir os resultados da etapa 79
# Não relê CSVs, não recalcula contagens e não altera arquivos.
# ============================================================

executar_etapa79b <- function(
    pasta_projeto = path.expand("~/desigualdades_dengue")
) {
  
  if (!requireNamespace("tibble", quietly = TRUE)) {
    stop("O pacote tibble precisa estar instalado.")
  }
  
  arquivo <- file.path(
    pasta_projeto,
    "resultados", "modelos", "etapa79",
    "br_79_origem_cobertura_mensal.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop(
      "O RDS da etapa 79 não foi encontrado:\n",
      arquivo,
      "\nNão execute novamente a leitura antes de conferir o caminho."
    )
  }
  
  resultado <- readRDS(arquivo)
  
  obrigatorios <- c(
    "resumo_arquivos",
    "conferencia_etapa58",
    "divergencias_etapa58",
    "mensal_por_arquivo",
    "mensal_completo",
    "comparacao_etapa78"
  )
  
  if (
    !is.list(resultado) ||
    !all(obrigatorios %in% names(resultado))
  ) {
    stop("O RDS não contém todos os componentes esperados.")
  }
  
  if (!all(vapply(
    resultado[obrigatorios],
    is.data.frame,
    logical(1)
  ))) {
    stop("Um dos componentes não é uma tabela válida.")
  }
  
  mostrar <- function(x) {
    print(
      tibble::as_tibble(x),
      n = Inf,
      width = Inf
    )
  }
  
  comparacao <- resultado$comparacao_etapa78
  
  colunas <- c(
    "codigo_ibge", "ano",
    "registros_csv_brutos", "casos_atual_78",
    "diferenca_bruto_menos_atual",
    "meses_com_registros",
    "registros_jan_jun", "registros_jul_dez",
    "registros_out_dez", "meses_sem_registros"
  )
  
  if (!all(colunas %in% names(comparacao))) {
    stop(
      "Colunas ausentes na comparação:\n",
      paste(setdiff(colunas, names(comparacao)), collapse = ", ")
    )
  }
  
  cat("\nARQUIVOS E LIMITES DAS DATAS DE NOTIFICAÇÃO\n")
  mostrar(resultado$resumo_arquivos)
  
  cat("\nRECONCILIAÇÃO COM A ETAPA 58\n")
  mostrar(resultado$conferencia_etapa58)
  
  cat("\nMAIORES DIVERGÊNCIAS COM A ETAPA 58\n")
  
  divergencias <- resultado$divergencias_etapa58
  
  if (!"diferenca" %in% names(divergencias)) {
    stop("Coluna diferenca ausente na tabela de divergências.")
  }
  
  divergencias <- divergencias[
    order(-abs(divergencias$diferenca)),
    ,
    drop = FALSE
  ]
  
  mostrar(utils::head(divergencias, 20L))
  
  cat("\nREGISTROS BRUTOS VERSUS NUMERADOR ATUAL — ETAPA 78\n")
  
  mostrar(comparacao[, c(
    "codigo_ibge", "ano",
    "registros_csv_brutos", "casos_atual_78",
    "diferenca_bruto_menos_atual"
  )])
  
  cat("\nDISTRIBUIÇÃO TEMPORAL DOS MUNICÍPIOS — 2025\n")
  
  mostrar(comparacao[
    comparacao$ano == 2025,
    c(
      "codigo_ibge", "registros_csv_brutos",
      "meses_com_registros",
      "registros_jan_jun", "registros_jul_dez",
      "registros_out_dez", "meses_sem_registros"
    ),
    drop = FALSE
  ])
  
  if (nrow(divergencias) > 0L) {
    message(
      "\nHá divergências entre as leituras das etapas 58 e 79.",
      "\nElas precisam ser examinadas antes de interpretar os resultados."
    )
  }
  
  message(
    "\nEtapa 79b concluída.",
    "\nRDS recuperado e tabelas exibidas.",
    "\nNenhum CSV original relido e nenhum arquivo alterado.",
    "\nClassificação final e completude da vigilância",
    " permanecem fora do alcance desta recuperação."
  )
  
  invisible(resultado)
}

origem79 <- executar_etapa79b()