# ============================================================
# 59 — Sensibilidade à inclusão de municípios sem registros
# Brasil, 2022–2025 | Cenário A
#
# Zero significa ausência de registros nos CSV consultados.
# Não significa ausência de transmissão nem cobertura completa.
# Nenhuma coluna original é substituída.
# ============================================================

executar_etapa59 <- function() {
  
  pacotes <- c("dplyr", "tibble", "tidyr")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0) {
    stop(
      "Instale os pacotes: ",
      paste(faltantes, collapse = ", "),
      call. = FALSE
    )
  }
  
  suppressPackageStartupMessages(library(dplyr))
  
  pasta <- "dados_tratados/integracao_nacional"
  pasta_relatorios <- "resultados/tabelas"
  
  arquivo_base <- file.path(
    pasta,
    "br_55_base_nacional_indicadores_2022_2025.rds"
  )
  
  arquivo_auditoria <- file.path(
    pasta,
    "br_58_conferencia_csv_originais.rds"
  )
  
  arquivos <- c(arquivo_base, arquivo_auditoria)
  
  if (any(!file.exists(arquivos))) {
    stop(
      "Arquivos não encontrados:\n",
      paste(arquivos[!file.exists(arquivos)], collapse = "\n"),
      call. = FALSE
    )
  }
  
  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  conferir_colunas <- function(x, colunas, nome) {
    
    ausentes <- setdiff(colunas, names(x))
    
    if (length(ausentes) > 0) {
      stop(
        nome, ": colunas ausentes: ",
        paste(ausentes, collapse = ", "),
        call. = FALSE
      )
    }
  }
  
  conferir_chave <- function(x, nome) {
    
    if (anyNA(x$codigo_ibge) || anyNA(x$ano)) {
      stop(nome, ": chave municipal com NA.", call. = FALSE)
    }
    
    if (anyDuplicated(x[c("codigo_ibge", "ano")])) {
      stop(nome, ": município-ano duplicado.", call. = FALSE)
    }
  }
  
  message("1/5 — Lendo a base e a auditoria dos CSV...")
  
  original <- readRDS(arquivo_base)
  auditoria <- readRDS(arquivo_auditoria)
  
  if (!is.data.frame(original)) {
    stop("A base da etapa 55 não é uma tabela.")
  }
  
  conferir_colunas(
    original,
    c(
      "codigo_ibge", "ano", "populacao", "quintil",
      "casos_a", "disponivel_a", "painel_fixo_a",
      "flag_df_parcial", "flag_territorio_mt"
    ),
    "Base da etapa 55"
  )
  
  conferir_chave(original, "Base da etapa 55")
  
  componentes <- c(
    "divergencias", "registros_recuperados",
    "ausencias_verificadas", "resumo_arquivos"
  )
  
  if (!all(componentes %in% names(auditoria))) {
    stop("A auditoria 58 não contém todos os componentes esperados.")
  }
  
  if (nrow(auditoria$divergencias) > 0) {
    stop("Existem divergências entre CSV e etapa 40. Revise antes.")
  }
  
  if (nrow(auditoria$registros_recuperados) > 0) {
    stop("A etapa 58 recuperou registros. Revise a base antes.")
  }
  
  conferir_colunas(
    auditoria$resumo_arquivos,
    "datas_ausentes",
    "Resumo dos arquivos"
  )
  
  if (
    anyNA(auditoria$resumo_arquivos$datas_ausentes) ||
    any(auditoria$resumo_arquivos$datas_ausentes > 0)
  ) {
    stop("Existem datas ausentes ou não verificadas na etapa 58.")
  }
  
  verificadas <- auditoria$ausencias_verificadas
  
  conferir_colunas(
    verificadas,
    c(
      "codigo_ibge", "ano",
      "registros_csv_localizados", "resultado_verificacao"
    ),
    "Ausências verificadas"
  )
  
  conferir_chave(verificadas, "Ausências verificadas")
  
  if (
    anyNA(verificadas$resultado_verificacao) ||
    any(
      verificadas$resultado_verificacao !=
      "Sem registros localizados nos CSV"
    )
  ) {
    stop("Há ausências sem a confirmação esperada da etapa 58.")
  }
  
  if (any(
    !is.na(verificadas$registros_csv_localizados) &
    verificadas$registros_csv_localizados != 0
  )) {
    stop("Há registros localizados entre as ausências verificadas.")
  }
  
  if (!is.numeric(original$casos_a) ||
      !is.numeric(original$populacao)) {
    stop("Contagens e população devem ser numéricas.")
  }
  
  casos_preenchidos <- original$casos_a[!is.na(original$casos_a)]
  
  if (any(
    !is.finite(casos_preenchidos) |
    casos_preenchidos < 0 |
    casos_preenchidos != floor(casos_preenchidos)
  )) {
    stop("Existem contagens preenchidas inválidas.")
  }
  
  message("2/5 — Identificando ausências elegíveis...")
  
  chaves_verificadas <- verificadas |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      ano = as.integer(ano),
      ausencia_csv_confirmada_59 = TRUE
    )
  
  base <- original
  base$codigo_ibge <- as.character(base$codigo_ibge)
  base$ano <- as.integer(base$ano)
  
  if (nrow(anti_join(
    chaves_verificadas,
    base |> select(codigo_ibge, ano),
    by = c("codigo_ibge", "ano")
  )) > 0) {
    stop("Há chaves da auditoria ausentes na base 55.")
  }
  
  base <- base |>
    left_join(
      chaves_verificadas,
      by = c("codigo_ibge", "ano")
    ) |>
    mutate(
      ausencia_csv_confirmada_59 =
        coalesce(ausencia_csv_confirmada_59, FALSE),
      
      populacao_valida_59 =
        !is.na(populacao) &
        is.finite(populacao) &
        populacao > 0,
      
      quintil_valido_59 =
        !is.na(quintil) & quintil %in% 1:5,
      
      elegivel_contexto_59 =
        populacao_valida_59 & quintil_valido_59,
      
      zero_registros_atribuido_59 =
        is.na(casos_a) &
        ausencia_csv_confirmada_59 &
        elegivel_contexto_59,
      
      casos_fonte_sensibilidade_59 = if_else(
        zero_registros_atribuido_59,
        0,
        as.numeric(casos_a)
      ),
      
      elegivel_sensibilidade_59 =
        elegivel_contexto_59 &
        !is.na(casos_fonte_sensibilidade_59),
      
      residente_es_59 =
        substr(codigo_ibge, 1, 2) == "32"
    )
  
  if (any(
    base$ausencia_csv_confirmada_59 & !is.na(base$casos_a)
  )) {
    stop("Inconsistência: ausência confirmada com contagem preenchida.")
  }
  
  nao_verificadas <- base |>
    filter(
      elegivel_contexto_59,
      is.na(casos_a),
      !ausencia_csv_confirmada_59
    )
  
  if (nrow(nao_verificadas) > 0) {
    mostrar(nao_verificadas |> select(codigo_ibge, ano))
    stop("Há contagens ausentes elegíveis sem auditoria correspondente.")
  }
  
  # As linhas e colunas originais permanecem idênticas.
  # Restaurar os tipos originais das chaves para esta comparação.
  base$codigo_ibge <- original$codigo_ibge
  base$ano <- original$ano
  
  if (!identical(
    as.data.frame(base[names(original)]),
    as.data.frame(original)
  )) {
    stop("Falha na preservação das colunas originais.")
  }
  
  message("3/5 — Calculando cobertura e taxas comparáveis...")
  
  conjuntos <- bind_rows(
    base |>
      filter(disponivel_a %in% TRUE) |>
      mutate(
        conjunto_59 = "Anual anterior",
        contagem_59 = as.numeric(casos_a)
      ),
    
    base |>
      filter(painel_fixo_a %in% TRUE) |>
      mutate(
        conjunto_59 = "Painel fixo anterior",
        contagem_59 = as.numeric(casos_a)
      ),
    
    base |>
      filter(elegivel_sensibilidade_59) |>
      mutate(
        conjunto_59 = "Ausencias verificadas como zero registros",
        contagem_59 = casos_fonte_sensibilidade_59
      )
  )
  
  if (
    any(!conjuntos$elegivel_contexto_59) ||
    anyNA(conjuntos$contagem_59)
  ) {
    stop("Algum conjunto contém denominador, quintil ou contagem inválidos.")
  }
  
  cobertura <- conjuntos |>
    group_by(conjunto_59, ano) |>
    summarise(
      municipios = n(),
      populacao_total = sum(populacao),
      registros_total = sum(contagem_59),
      municipios_com_zero_atribuido = sum(
        zero_registros_atribuido_59
      ),
      populacao_zero_atribuido = sum(
        populacao[zero_registros_atribuido_59]
      ),
      municipios_es = sum(residente_es_59),
      municipios_df_parcial = sum(flag_df_parcial %in% TRUE),
      municipios_mt_sinalizados = sum(flag_territorio_mt %in% TRUE),
      .groups = "drop"
    ) |>
    mutate(
      taxa_100mil = registros_total / populacao_total * 100000
    )
  
  taxas <- conjuntos |>
    group_by(conjunto_59, ano, quintil) |>
    summarise(
      municipios = n(),
      registros_total = sum(contagem_59),
      populacao_total = sum(populacao),
      municipios_com_zero_atribuido = sum(
        zero_registros_atribuido_59
      ),
      populacao_zero_atribuido = sum(
        populacao[zero_registros_atribuido_59]
      ),
      .groups = "drop"
    ) |>
    mutate(
      taxa_100mil = registros_total / populacao_total * 100000
    )
  
  # Conferir se os novos denominadores alteraram apenas a
  # cobertura: os registros agregados devem ser conservados.
  referencia_anual <- taxas |>
    filter(conjunto_59 == "Anual anterior") |>
    transmute(
      ano, quintil,
      registros_anual = registros_total,
      populacao_anual = populacao_total,
      taxa_anual = taxa_100mil
    )
  
  comparacao <- taxas |>
    filter(
      conjunto_59 == "Ausencias verificadas como zero registros"
    ) |>
    left_join(
      referencia_anual,
      by = c("ano", "quintil")
    ) |>
    mutate(
      diferenca_registros = registros_total - registros_anual,
      populacao_acrescentada = populacao_total - populacao_anual,
      diferenca_taxa = taxa_100mil - taxa_anual,
      variacao_percentual_taxa = if_else(
        taxa_anual > 0,
        100 * (taxa_100mil / taxa_anual - 1),
        NA_real_
      )
    )
  
  if (
    anyNA(comparacao$registros_anual) ||
    any(comparacao$diferenca_registros != 0) ||
    any(comparacao$populacao_acrescentada < 0) ||
    any(abs(
      comparacao$populacao_acrescentada -
      comparacao$populacao_zero_atribuido
    ) > 0.01)
  ) {
    stop("Falha na conservação dos registros ou denominadores.")
  }
  
  extremos <- taxas |>
    filter(quintil %in% c(1, 5)) |>
    select(conjunto_59, ano, quintil, taxa_100mil) |>
    tidyr::pivot_wider(
      names_from = quintil,
      values_from = taxa_100mil,
      names_prefix = "taxa_q"
    ) |>
    mutate(
      diferenca_q1_menos_q5 = taxa_q1 - taxa_q5,
      razao_q1_sobre_q5 = if_else(
        taxa_q5 > 0,
        taxa_q1 / taxa_q5,
        NA_real_
      )
    )
  
  # Motivos podem coexistir: as colunas não devem ser somadas.
  pendencias <- base |>
    group_by(ano) |>
    summarise(
      linhas_municipais = n(),
      sem_populacao_valida = sum(!populacao_valida_59),
      sem_quintil = sum(!quintil_valido_59),
      ausencias_confirmadas = sum(ausencia_csv_confirmada_59),
      zeros_atribuidos_no_cenario = sum(zero_registros_atribuido_59),
      fora_do_cenario = sum(!elegivel_sensibilidade_59),
      .groups = "drop"
    )
  
  zeros_por_uf <- base |>
    filter(zero_registros_atribuido_59) |>
    mutate(prefixo_uf = substr(codigo_ibge, 1, 2)) |>
    group_by(ano, prefixo_uf) |>
    summarise(
      municipios = n(),
      populacao = sum(populacao),
      .groups = "drop"
    )
  
  message("4/5 — Salvando e relendo os resultados...")
  
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  dir.create(
    pasta_relatorios, recursive = TRUE, showWarnings = FALSE
  )
  
  notas <- c(
    "Etapa 59: analise de sensibilidade, cenario A.",
    "Referencia temporal: ano civil da notificacao, 2022–2025.",
    "Quintis de renda anteriores preservados.",
    "Zero atribuido somente a ausencia confirmada pela etapa 58,",
    "com populacao valida e quintil disponivel.",
    "Zero representa registros na fonte consultada.",
    "Nao comprova ausencia de transmissao nem cobertura completa.",
    "Colunas originais e arquivos anteriores preservados.",
    "Ressalvas do ES, DF e territorios de MT permanecem.",
    "Registros sem correspondencia municipal nao foram redistribuidos.",
    "Boa Esperanca do Norte permanece sem quintil de renda de 2022.",
    "Esta etapa nao redefine automaticamente a analise principal."
  )
  
  resultado <- list(
    base = as.data.frame(base),
    cobertura = as.data.frame(cobertura),
    taxas = as.data.frame(taxas),
    comparacao_com_anual = as.data.frame(comparacao),
    extremos = as.data.frame(extremos),
    pendencias = as.data.frame(pendencias),
    zeros_por_uf = as.data.frame(zeros_por_uf),
    notas = notas
  )
  
  destino <- file.path(
    pasta,
    "br_59_sensibilidade_municipios_sem_registros.rds"
  )
  
  saveRDS(
    resultado,
    destino,
    version = 2,
    compress = FALSE
  )
  
  if (!identical(resultado, readRDS(destino))) {
    stop("O arquivo salvo não corresponde ao resultado em memória.")
  }
  
  tabelas <- resultado[
    c(
      "cobertura", "taxas", "comparacao_com_anual",
      "extremos", "pendencias", "zeros_por_uf"
    )
  ]
  
  for (nome in names(tabelas)) {
    write.csv2(
      tabelas[[nome]],
      file.path(
        pasta_relatorios,
        paste0("br_59_", nome, ".csv")
      ),
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
  }
  
  writeLines(
    notas,
    file.path(pasta, "br_59_notas_metodologicas.txt")
  )
  
  message("5/5 — Exibindo os resultados...")
  
  cat("\nCOBERTURA DOS TRES CONJUNTOS\n")
  mostrar(cobertura)
  
  cat("\nIMPACTO DA INCLUSAO DOS MUNICIPIOS SEM REGISTROS\n")
  mostrar(
    comparacao |>
      select(
        ano, quintil,
        municipios_com_zero_atribuido,
        populacao_acrescentada,
        diferenca_registros,
        taxa_anual,
        taxa_100mil,
        variacao_percentual_taxa
      )
  )
  
  cat("\nDESIGUALDADES ENTRE Q1 E Q5\n")
  mostrar(extremos)
  
  cat("\nPENDENCIAS E ELEGIBILIDADE\n")
  mostrar(pendencias)
  
  message(
    "\nEtapa 59 concluida.",
    "\nCenario de sensibilidade salvo e relido.",
    "\nContagens conservadas; colunas originais preservadas.",
    "\nZero registros nao equivale a ausencia de transmissao."
  )
  
  invisible(resultado)
}

sensibilidade59 <- executar_etapa59()