# ============================================================
# 40b — Corrigir os resumos nacionais da etapa 40
#
# Usa o agregado salvo, anterior ao erro de sumarização.
# Preserva as contagens originais e confere sua conservação.
# Acrescenta a comparação: ano do arquivo x ano da notificação.
# Não integra SINAN e e-SUS VS.
# ============================================================

library(dplyr)
library(tibble)
library(readr)

corrigir_etapa40 <- function() {
  
  pasta <- "dados_tratados/integracao_nacional"
  pasta_relatorios <- "resultados/tabelas"
  
  arquivo <- file.path(
    pasta,
    "br_40_sinan_contagens_origem_notificacao.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop("Agregado da etapa 40 não encontrado: ", arquivo)
  }
  
  dir.create(
    pasta_relatorios,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  message("1/4 — Lendo o agregado nacional...")
  
  contagens <- as_tibble(readRDS(arquivo))
  
  obrigatorios <- c(
    "ano_arquivo", "ano",
    "ID_MN_RESI", "ID_MUNICIP",
    "ID_AGRAVO", "CLASSI_FIN",
    "registros",
    "uf_residencia_prefixo",
    "uf_notificacao_prefixo",
    "fluxo_notificacao"
  )
  
  faltantes <- setdiff(obrigatorios, names(contagens))
  
  if (length(faltantes) > 0L) {
    stop(
      "Colunas ausentes: ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  stopifnot(
    nrow(contagens) > 0L,
    is.numeric(contagens$registros),
    !anyNA(contagens$registros),
    all(is.finite(contagens$registros)),
    all(contagens$registros > 0),
    all(contagens$registros == floor(contagens$registros)),
    !anyNA(contagens$ano),
    !anyNA(contagens$ano_arquivo)
  )
  
  # Renomear a frequência original para evitar sua substituição
  # durante os cálculos de resumo.
  contagens <- contagens |>
    rename(n_registros = registros) |>
    mutate(
      agravo_compativel =
        is.na(ID_AGRAVO) | ID_AGRAVO == "A90",
      
      provavel_operacional =
        agravo_compativel &
        !(CLASSI_FIN %in% c("5", "13")),
      
      classificacao_10_12 =
        agravo_compativel &
        CLASSI_FIN %in% c("10", "11", "12"),
      
      classificacao_pendente =
        provavel_operacional &
        !(CLASSI_FIN %in% c("10", "11", "12")),
      
      # Frequências ponderadas calculadas ANTES da sumarização.
      n_provaveis =
        n_registros * as.integer(provavel_operacional),
      
      n_classificacao_10_12 =
        n_registros * as.integer(classificacao_10_12),
      
      n_classificacao_pendente =
        n_registros * as.integer(classificacao_pendente)
    )
  
  stopifnot(
    !anyNA(contagens$n_provaveis),
    !anyNA(contagens$n_classificacao_10_12),
    !anyNA(contagens$n_classificacao_pendente),
    all(
      contagens$n_provaveis ==
        contagens$n_classificacao_10_12 +
        contagens$n_classificacao_pendente
    )
  )
  
  message("2/4 — Recalculando os resumos...")
  
  municipal <- contagens |>
    group_by(ano, ID_MN_RESI) |>
    summarise(
      registros = sum(n_registros),
      casos_provaveis_operacional = sum(n_provaveis),
      registros_classificacao_10_12 =
        sum(n_classificacao_10_12),
      registros_classificacao_pendente =
        sum(n_classificacao_pendente),
      .groups = "drop"
    ) |>
    rename(codigo_datasus_original = ID_MN_RESI)
  
  resumo_nacional <- municipal |>
    group_by(ano) |>
    summarise(
      registros = sum(registros),
      casos_provaveis_operacional =
        sum(casos_provaveis_operacional),
      registros_classificacao_10_12 =
        sum(registros_classificacao_10_12),
      registros_classificacao_pendente =
        sum(registros_classificacao_pendente),
      .groups = "drop"
    )
  
  fluxos_es <- contagens |>
    filter(uf_residencia_prefixo == "32") |>
    group_by(ano, fluxo_notificacao) |>
    summarise(
      registros = sum(n_registros),
      casos_provaveis_operacional = sum(n_provaveis),
      registros_classificacao_10_12 =
        sum(n_classificacao_10_12),
      .groups = "drop"
    )
  
  fluxos_envolvendo_es <- contagens |>
    filter(
      uf_residencia_prefixo == "32" |
        uf_notificacao_prefixo == "32"
    ) |>
    group_by(
      ano,
      uf_residencia_prefixo,
      uf_notificacao_prefixo
    ) |>
    summarise(
      registros = sum(n_registros),
      casos_provaveis_operacional = sum(n_provaveis),
      .groups = "drop"
    )
  
  # Manter todas as combinações para examinar a origem de 2026.
  cruzamento_anos <- contagens |>
    group_by(ano_arquivo, ano_notificacao = ano) |>
    summarise(
      registros = sum(n_registros),
      casos_provaveis_operacional = sum(n_provaveis),
      registros_classificacao_10_12 =
        sum(n_classificacao_10_12),
      .groups = "drop"
    ) |>
    mutate(
      ano_diferente_do_arquivo =
        ano_notificacao != ano_arquivo,
      fora_periodo_planejado =
        !(ano_notificacao %in% 2022:2025)
    ) |>
    arrange(ano_arquivo, ano_notificacao)
  
  # Conferência independente: agregado original x municipal.
  origem <- contagens |>
    group_by(ano) |>
    summarise(
      registros_origem = sum(n_registros),
      provaveis_origem = sum(n_provaveis),
      classificados_origem = sum(n_classificacao_10_12),
      .groups = "drop"
    )
  
  conferencia <- origem |>
    left_join(
      resumo_nacional,
      by = "ano",
      relationship = "one-to-one"
    ) |>
    mutate(
      diferenca_registros = registros - registros_origem,
      diferenca_provaveis =
        casos_provaveis_operacional - provaveis_origem,
      diferenca_classificados =
        registros_classificacao_10_12 - classificados_origem
    )
  
  stopifnot(
    !anyNA(conferencia),
    all(conferencia$diferenca_registros == 0),
    all(conferencia$diferenca_provaveis == 0),
    all(conferencia$diferenca_classificados == 0),
    
    sum(municipal$registros) ==
      sum(contagens$n_registros),
    
    sum(cruzamento_anos$registros) ==
      sum(contagens$n_registros),
    
    all(
      municipal$registros_classificacao_10_12 <=
        municipal$casos_provaveis_operacional
    ),
    
    all(
      municipal$casos_provaveis_operacional <=
        municipal$registros
    )
  )
  
  message("3/4 — Salvando e validando a base corrigida...")
  
  destino <- file.path(
    pasta,
    "br_40_sinan_municipal_ano_notificacao.rds"
  )
  
  # Preservar uma cópia da versão anterior, sem sobrescrever
  # o backup nas reexecuções.
  backup <- file.path(
    pasta,
    "br_40_sinan_municipal_antes_correcao_40b.rds"
  )
  
  if (file.exists(destino) && !file.exists(backup)) {
    if (!file.copy(destino, backup, overwrite = FALSE)) {
      stop("Não foi possível preservar a versão anterior.")
    }
  }
  
  objeto_saida <- as.data.frame(municipal)
  
  temporario <- tempfile(
    pattern = "br_40_validacao_",
    tmpdir = pasta,
    fileext = ".rds"
  )
  
  saveRDS(
    objeto_saida,
    temporario,
    version = 2,
    compress = FALSE
  )
  
  if (!identical(objeto_saida, readRDS(temporario))) {
    stop("Falha na validação do RDS temporário.")
  }
  
  if (!file.copy(temporario, destino, overwrite = TRUE)) {
    stop("Não foi possível gravar o RDS corrigido.")
  }
  
  if (!identical(objeto_saida, readRDS(destino))) {
    stop("Falha na validação do RDS definitivo.")
  }
  
  unlink(temporario)
  
  relatorios <- list(
    br_40_resumo_nacional = resumo_nacional,
    br_40_residentes_es_local_notificacao = fluxos_es,
    br_40_fluxos_envolvendo_es = fluxos_envolvendo_es,
    br_40b_ano_arquivo_ano_notificacao = cruzamento_anos,
    br_40b_conservacao_contagens = conferencia
  )
  
  for (nome in names(relatorios)) {
    write_excel_csv2(
      relatorios[[nome]],
      file.path(pasta_relatorios, paste0(nome, ".csv"))
    )
  }
  
  writeLines(
    c(
      "CORREÇÃO 40b",
      paste("Processamento:", Sys.Date()),
      "Corrigida substituição prematura da coluna registros.",
      "Frequências ponderadas calculadas antes dos resumos.",
      "Agregado original da etapa 40 preservado.",
      "Base municipal e relatórios de contagens corrigidos.",
      "Conservação dos totais verificada por ano.",
      "Anos fora de 2022–2025 preservados para conferência.",
      "Nenhuma data corrigida, excluída ou imputada.",
      "Nenhuma integração entre SINAN e e-SUS VS.",
      "Nenhuma incidência calculada."
    ),
    file.path(pasta, "br_40b_notas_correcao.txt")
  )
  
  message("4/4 — Exibindo os resultados...")
  
  cat("\nCONTAGENS NACIONAIS CORRIGIDAS\n")
  print(as_tibble(resumo_nacional), n = Inf, width = Inf)
  
  cat("\nRESIDENTES COM PREFIXO DO ES — LOCAL DE NOTIFICAÇÃO\n")
  print(as_tibble(fluxos_es), n = Inf, width = Inf)
  
  cat("\nANO DO ARQUIVO × ANO DA NOTIFICAÇÃO\n")
  print(as_tibble(cruzamento_anos), n = Inf, width = Inf)
  
  cat("\nCONSERVAÇÃO DAS CONTAGENS — DIFERENÇAS DEVEM SER ZERO\n")
  print(
    conferencia |>
      select(
        ano,
        diferenca_registros,
        diferenca_provaveis,
        diferenca_classificados
      ) |>
      as_tibble(),
    n = Inf,
    width = Inf
  )
  
  message(
    "\nCorreção 40b concluída.",
    "\nBase municipal corrigida e RDS relido com sucesso.",
    "\nNão execute novamente a versão antiga da etapa 40."
  )
}

corrigir_etapa40()