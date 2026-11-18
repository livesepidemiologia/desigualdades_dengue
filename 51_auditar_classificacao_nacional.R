# ============================================================
# 51 — Auditar a classificação dos registros nacionais
# Período: ano civil da notificação, 2022–2025
# Não altera numeradores, bases ou quintis.
# ============================================================

executar_etapa51 <- function() {
  
  library(dplyr)
  library(tibble)
  
  arquivo <- paste0(
    "dados_tratados/integracao_nacional/",
    "br_40_sinan_contagens_origem_notificacao.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop("Arquivo não encontrado: ", arquivo)
  }
  
  message("1/3 — Lendo e conferindo a agregação original...")
  
  base <- readRDS(arquivo) |>
    as_tibble()
  
  obrigatorias <- c(
    "ano", "ID_AGRAVO", "CLASSI_FIN",
    "registros", "provavel_operacional"
  )
  
  faltantes <- setdiff(obrigatorias, names(base))
  
  if (length(faltantes) > 0) {
    stop(
      "Colunas ausentes: ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  stopifnot(
    is.numeric(base$registros),
    !anyNA(base$registros),
    all(is.finite(base$registros)),
    all(base$registros >= 0),
    all(base$registros == floor(base$registros)),
    is.logical(base$provavel_operacional)
  )
  
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x == ""] <- NA_character_
    x
  }
  
  base <- base |>
    filter(ano %in% 2022:2025) |>
    mutate(
      agravo_auditoria = limpar(ID_AGRAVO),
      classe_auditoria = limpar(CLASSI_FIN),
      grupo_auditoria = case_when(
        classe_auditoria %in% c("10", "11", "12") ~
          "Classificações 10, 11 e 12",
        classe_auditoria == "5" ~ "Código 5",
        classe_auditoria == "13" ~ "Código 13",
        classe_auditoria == "8" ~
          "Código 8 — significado a verificar",
        classe_auditoria == "0" ~
          "Código 0 — significado a verificar",
        is.na(classe_auditoria) ~
          "Classificação ausente",
        TRUE ~ "Outros códigos — verificar"
      )
    )
  
  stopifnot(
    nrow(base) > 0,
    setequal(unique(base$ano), 2022:2025)
  )
  
  message("2/3 — Quantificando classificações e regra atual...")
  
  # Cada soma usa o vetor original 'registros'.
  # Não sobrescrever esse nome dentro de summarise().
  por_codigo <- base |>
    group_by(ano, classe_auditoria, grupo_auditoria) |>
    summarise(
      total_registros = sum(registros),
      incluidos_regra_atual = sum(
        registros[provavel_operacional %in% TRUE]
      ),
      excluidos_regra_atual = sum(
        registros[provavel_operacional %in% FALSE]
      ),
      regra_atual_indefinida = sum(
        registros[is.na(provavel_operacional)]
      ),
      .groups = "drop"
    ) |>
    group_by(ano) |>
    mutate(
      percentual_registros = 100 *
        total_registros / sum(total_registros)
    ) |>
    ungroup() |>
    arrange(ano, classe_auditoria)
  
  por_agravo <- base |>
    group_by(ano, agravo_auditoria, classe_auditoria) |>
    summarise(
      total_registros = sum(registros),
      incluidos_regra_atual = sum(
        registros[provavel_operacional %in% TRUE]
      ),
      .groups = "drop"
    ) |>
    arrange(ano, agravo_auditoria, classe_auditoria)
  
  resumo <- base |>
    group_by(ano) |>
    summarise(
      total_registros = sum(registros),
      incluidos_regra_atual = sum(
        registros[provavel_operacional %in% TRUE]
      ),
      incluidos_10_12 = sum(
        registros[
          (provavel_operacional %in% TRUE) &
            (classe_auditoria %in% c("10", "11", "12"))
        ]
      ),
      incluidos_codigo_8 = sum(
        registros[
          (provavel_operacional %in% TRUE) &
            (classe_auditoria %in% "8")
        ]
      ),
      incluidos_codigo_0 = sum(
        registros[
          (provavel_operacional %in% TRUE) &
            (classe_auditoria %in% "0")
        ]
      ),
      incluidos_sem_classificacao = sum(
        registros[
          (provavel_operacional %in% TRUE) &
            is.na(classe_auditoria)
        ]
      ),
      .groups = "drop"
    ) |>
    mutate(
      incluidos_fora_10_12 =
        incluidos_regra_atual - incluidos_10_12,
      percentual_fora_10_12 = if_else(
        incluidos_regra_atual > 0,
        100 * incluidos_fora_10_12 / incluidos_regra_atual,
        NA_real_
      )
    )
  
  message("3/3 — Validando e exibindo os resultados...")
  
  stopifnot(
    all(
      por_codigo$total_registros ==
        por_codigo$incluidos_regra_atual +
        por_codigo$excluidos_regra_atual +
        por_codigo$regra_atual_indefinida
    ),
    sum(por_codigo$total_registros) == sum(base$registros),
    sum(por_agravo$total_registros) == sum(base$registros),
    sum(resumo$total_registros) == sum(base$registros)
  )
  
  cat("\nCLASSIFICAÇÃO FINAL E PARTICIPAÇÃO NA REGRA ATUAL\n")
  print(por_codigo, n = Inf, width = Inf)
  
  cat("\nAGRAVO × CLASSIFICAÇÃO FINAL\n")
  print(por_agravo, n = Inf, width = Inf)
  
  cat("\nCOMPOSIÇÃO DO NUMERADOR ATUAL\n")
  print(resumo, n = Inf, width = Inf)
  
  message(
    "\nEtapa 51 concluída.",
    "\nNenhum registro foi excluído ou reclassificado.",
    "\nNenhuma base ou taxa foi modificada.",
    "\nCategorias fora de 10–12 não são automaticamente ",
    "casos descartados."
  )
  
  invisible(list(
    por_codigo = por_codigo,
    por_agravo = por_agravo,
    resumo = resumo
  ))
}

auditoria51 <- executar_etapa51()