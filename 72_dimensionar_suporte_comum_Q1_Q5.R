# ============================================================
# 72 — Dimensionar suporte comum entre Q1 e Q5
#
# Critério:
# Dentro de cada região, interseção das faixas populacionais
# de Q1 e Q5 observadas em 2022.
#
# Seleção exclusivamente por região, renda e população de 2022.
# Municípios selecionados mantidos em 2022–2025.
#
# Recorte específico para comparar Q1 com Q5.
# Q2–Q4 não fazem parte desta análise de sensibilidade.
#
# Não ajusta modelos e não altera a base original.
# Sobreposição de faixas não garante equilíbrio entre grupos.
# ============================================================

executar_etapa72 <- function(
    projeto = path.expand("~/desigualdades_dengue")) {
  
  pacotes <- c("dplyr", "tidyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes)) {
    stop("Instale: ", paste(faltantes, collapse = ", "))
  }
  
  arquivo_base <- file.path(
    projeto, "resultados", "modelos", "etapa64",
    "br_64_base_modelos.rds"
  )
  
  pasta_saida <- file.path(
    projeto, "resultados", "modelos", "etapa72"
  )
  
  pasta_tabelas <- file.path(
    projeto, "resultados", "tabelas"
  )
  
  if (!file.exists(arquivo_base)) {
    stop("Base não encontrada: ", arquivo_base)
  }
  
  hash_antes <- unname(tools::md5sum(arquivo_base))
  
  message("1/4 — Conferindo o painel e a referência de 2022...")
  
  original <- readRDS(arquivo_base)
  
  campos <- c(
    "municipio", "ano", "regiao", "renda",
    "populacao", "casos_atual", "casos_restrito"
  )
  
  if (!all(campos %in% names(original))) {
    stop("Campos ausentes: ",
         paste(setdiff(campos, names(original)), collapse = ", "))
  }
  
  base <- tibble::as_tibble(original[, campos])
  
  if (anyNA(base)) {
    stop("Há valores ausentes nos campos necessários.")
  }
  
  for (campo in c("populacao", "casos_atual", "casos_restrito")) {
    if (!is.numeric(base[[campo]]) ||
        any(!is.finite(base[[campo]]))) {
      stop("Campo inválido: ", campo)
    }
  }
  
  if (any(base$populacao <= 0) ||
      any(base$casos_atual < 0) ||
      any(base$casos_restrito < 0) ||
      any(base$casos_restrito > base$casos_atual)) {
    stop("População ou contagens inconsistentes.")
  }
  
  base <- base |>
    dplyr::mutate(
      municipio = as.character(municipio),
      ano = suppressWarnings(as.integer(as.character(ano))),
      regiao = as.character(regiao),
      renda = as.character(renda)
    )
  
  regioes <- c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")
  
  if (anyNA(base$ano) ||
      !setequal(unique(base$ano), 2022:2025) ||
      !setequal(unique(base$renda), paste0("Q", 1:5)) ||
      !setequal(unique(base$regiao), regioes) ||
      anyDuplicated(base[c("municipio", "ano")])) {
    stop("Problema com anos, categorias ou duplicidades.")
  }
  
  painel <- base |>
    dplyr::group_by(municipio) |>
    dplyr::summarise(
      anos = dplyr::n_distinct(ano),
      rendas = dplyr::n_distinct(renda),
      regioes = dplyr::n_distinct(regiao),
      .groups = "drop"
    )
  
  if (nrow(base) != 22280L ||
      nrow(painel) != 5570L ||
      any(painel$anos != 4L) ||
      any(painel$rendas != 1L) ||
      any(painel$regioes != 1L)) {
    stop("Painel diferente do esperado.")
  }
  
  # A seleção usa apenas estas quatro variáveis.
  referencia <- base |>
    dplyr::filter(ano == 2022L) |>
    dplyr::select(municipio, regiao, renda, populacao) |>
    dplyr::rename(populacao_2022 = populacao)
  
  message("2/4 — Definindo faixas e seleção fixa dos municípios...")
  
  limites <- dplyr::bind_rows(lapply(regioes, function(r) {
    
    dados <- referencia[referencia$regiao == r, ]
    
    p1 <- dados$populacao_2022[dados$renda == "Q1"]
    p5 <- dados$populacao_2022[dados$renda == "Q5"]
    
    inferior <- superior <- NA_real_
    situacao <- "Q1 ou Q5 ausente"
    
    if (length(p1) > 0L && length(p5) > 0L) {
      
      inferior <- max(min(p1), min(p5))
      superior <- min(max(p1), max(p5))
      
      if (inferior <= superior) {
        situacao <- "Interseção identificada"
      } else {
        inferior <- superior <- NA_real_
        situacao <- "Sem interseção"
      }
    }
    
    tibble::tibble(
      regiao = r,
      limite_inferior = inferior,
      limite_superior = superior,
      situacao = situacao
    )
  }))
  
  selecao <- referencia |>
    dplyr::left_join(limites, by = "regiao") |>
    dplyr::mutate(
      selecionado = renda %in% c("Q1", "Q5") &
        !is.na(limite_inferior) &
        !is.na(limite_superior) &
        populacao_2022 >= limite_inferior &
        populacao_2022 <= limite_superior,
      selecionado = tidyr::replace_na(selecionado, FALSE),
      motivo = dplyr::case_when(
        !renda %in% c("Q1", "Q5") ~
          "Fora da comparação específica Q1–Q5",
        is.na(limite_inferior) ~
          "Região sem faixa compartilhada",
        !selecionado ~
          "População de 2022 fora da faixa compartilhada",
        TRUE ~ "Selecionado"
      )
    )
  
  base_marcada <- base |>
    dplyr::left_join(
      selecao |>
        dplyr::select(municipio, selecionado, motivo),
      by = "municipio"
    )
  
  if (nrow(base_marcada) != nrow(base) ||
      anyNA(base_marcada$selecionado)) {
    stop("Problema na vinculação da seleção.")
  }
  
  recorte <- base_marcada |>
    dplyr::filter(selecionado)
  
  if (nrow(recorte) == 0L ||
      nrow(recorte) !=
      4L * dplyr::n_distinct(recorte$municipio)) {
    stop("Recorte vazio ou painel incompleto.")
  }
  
  message("3/4 — Quantificando cobertura e composição...")
  
  # Cobertura relativa ao conjunto original Q1–Q5,
  # com as combinações regionais vazias explicitadas.
  cobertura_observada <- base_marcada |>
    dplyr::filter(renda %in% c("Q1", "Q5")) |>
    dplyr::group_by(ano, regiao, renda) |>
    dplyr::summarise(
      municipios_originais = dplyr::n(),
      municipios_retidos = sum(selecionado),
      populacao_original = sum(populacao),
      populacao_retida = sum(populacao[selecionado]),
      atual_original = sum(casos_atual),
      atual_retido = sum(casos_atual[selecionado]),
      restrito_original = sum(casos_restrito),
      restrito_retido = sum(casos_restrito[selecionado]),
      .groups = "drop"
    )
  
  cobertura <- tidyr::expand_grid(
    ano = 2022:2025,
    regiao = regioes,
    renda = c("Q1", "Q5")
  ) |>
    dplyr::left_join(
      cobertura_observada,
      by = c("ano", "regiao", "renda")
    ) |>
    dplyr::mutate(
      dplyr::across(
        c(
          municipios_originais, municipios_retidos,
          populacao_original, populacao_retida,
          atual_original, atual_retido,
          restrito_original, restrito_retido
        ),
        ~ tidyr::replace_na(.x, 0)
      ),
      percentual_municipios_retidos = dplyr::if_else(
        municipios_originais > 0,
        100 * municipios_retidos / municipios_originais,
        NA_real_
      ),
      percentual_populacao_retida = dplyr::if_else(
        populacao_original > 0,
        100 * populacao_retida / populacao_original,
        NA_real_
      )
    )
  
  distribuicao <- recorte |>
    dplyr::filter(ano == 2022L) |>
    dplyr::group_by(regiao, renda) |>
    dplyr::summarise(
      municipios = dplyr::n(),
      minimo = min(populacao),
      p25 = unname(stats::quantile(populacao, 0.25)),
      mediana = stats::median(populacao),
      p75 = unname(stats::quantile(populacao, 0.75)),
      maximo = max(populacao),
      .groups = "drop"
    )
  
  grupos_retidos <- cobertura |>
    dplyr::filter(ano == 2022L) |>
    dplyr::select(regiao, renda, municipios_retidos) |>
    tidyr::pivot_wider(
      names_from = renda,
      values_from = municipios_retidos,
      names_prefix = "municipios_"
    ) |>
    dplyr::mutate(
      ambos_grupos_presentes =
        municipios_Q1 > 0 & municipios_Q5 > 0
    )
  
  totais <- base_marcada |>
    dplyr::group_by(ano) |>
    dplyr::summarise(
      municipios_base = dplyr::n(),
      municipios_recorte = sum(selecionado),
      populacao_base = sum(populacao),
      populacao_recorte = sum(populacao[selecionado]),
      atual_base = sum(casos_atual),
      atual_recorte = sum(casos_atual[selecionado]),
      atual_fora = sum(casos_atual[!selecionado]),
      restrito_base = sum(casos_restrito),
      restrito_recorte = sum(casos_restrito[selecionado]),
      restrito_fora = sum(casos_restrito[!selecionado]),
      populacao_fora = sum(populacao[!selecionado]),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      percentual_populacao_nacional_retida =
        100 * populacao_recorte / populacao_base,
      diferenca_atual =
        atual_base - atual_recorte - atual_fora,
      diferenca_restrito =
        restrito_base - restrito_recorte - restrito_fora,
      diferenca_populacao =
        populacao_base - populacao_recorte - populacao_fora
    )
  
  if (any(totais$diferenca_atual != 0) ||
      any(totais$diferenca_restrito != 0) ||
      any(totais$diferenca_populacao != 0)) {
    stop("Falha na reconciliação entre recorte e complemento.")
  }
  
  if (!identical(
    hash_antes, unname(tools::md5sum(arquivo_base))
  )) {
    stop("Arquivo de entrada alterado durante a execução.")
  }
  
  notas <- c(
    "Recorte exploratório de sensibilidade, específico para Q1 versus Q5.",
    "Seleção definida por população, renda e região em 2022.",
    "Nenhum registro de dengue foi usado no critério de seleção.",
    "Os mesmos municípios são mantidos nos quatro anos.",
    "O recorte não exige permanência na faixa populacional após 2022.",
    "Q2–Q4 permanecem na base original, mas não integram este recorte.",
    "Ausência de Q1 no Sul impede comparação direta regional Q1–Q5.",
    "Interseção de mínimos e máximos não garante equilíbrio distributivo.",
    "Grupos com poucos municípios continuam exigindo cautela.",
    "O recorte muda a população-alvo e não representa automaticamente o Brasil.",
    "Não foram ajustados modelos nem alteradas contagens originais."
  )
  
  resultado <- list(
    limites_2022 = limites,
    selecao_municipal = selecao,
    base_recorte = recorte,
    cobertura = cobertura,
    distribuicao_2022 = distribuicao,
    grupos_retidos = grupos_retidos,
    totais = totais,
    notas = notas,
    hash_entrada = hash_antes
  )
  
  message("4/4 — Salvando e conferindo os resultados...")
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_tabelas, recursive = TRUE, showWarnings = FALSE)
  
  arquivo_rds <- file.path(
    pasta_saida, "br_72_suporte_comum_Q1_Q5.rds"
  )
  
  saveRDS(resultado, arquivo_rds)
  
  if (!identical(resultado, readRDS(arquivo_rds))) {
    stop("Falha na releitura do RDS.")
  }
  
  tabelas <- list(
    limites = limites,
    selecao = selecao,
    cobertura = cobertura,
    distribuicao = distribuicao,
    grupos = grupos_retidos,
    totais = totais
  )
  
  for (nome in names(tabelas)) {
    
    caminho <- file.path(
      pasta_tabelas, paste0("br_72_", nome, ".csv")
    )
    
    utils::write.csv2(
      tabelas[[nome]], caminho,
      row.names = FALSE,
      fileEncoding = "UTF-8",
      na = ""
    )
    
    relida <- utils::read.csv2(
      caminho,
      colClasses = "character",
      fileEncoding = "UTF-8",
      check.names = FALSE,
      na.strings = ""
    )
    
    if (nrow(relida) != nrow(tabelas[[nome]]) ||
        !identical(names(relida), names(tabelas[[nome]]))) {
      stop("Falha na estrutura do CSV: ", caminho)
    }
  }
  
  writeLines(
    notas, file.path(pasta_saida, "br_72_notas.txt"),
    useBytes = TRUE
  )
  
  capture.output(
    sessionInfo(),
    file = file.path(pasta_saida, "br_72_sessionInfo.txt")
  )
  
  cat("\nMUNICÍPIOS RETIDOS POR REGIÃO E QUINTIL\n")
  print(grupos_retidos, n = Inf, width = Inf)
  
  cat("\nCOBERTURA DO RECORTE — 2022\n")
  cobertura |>
    dplyr::filter(ano == 2022L) |>
    dplyr::select(
      regiao, renda, municipios_originais, municipios_retidos,
      percentual_municipios_retidos,
      percentual_populacao_retida
    ) |>
    print(n = Inf, width = Inf)
  
  cat("\nDISTRIBUIÇÃO POPULACIONAL NO RECORTE — 2022\n")
  print(distribuicao, n = Inf, width = Inf)
  
  cat("\nTOTAIS E RECONCILIAÇÃO — QUATRO ANOS\n")
  print(totais, n = Inf, width = Inf)
  
  message(
    "\nEtapa 72 concluída.",
    "\nRecorte de sensibilidade dimensionado e salvo.",
    "\nRDS relido; estrutura dos CSVs conferida.",
    "\nBase original preservada; nenhum modelo ajustado."
  )
  
  invisible(resultado)
}

suporte72 <- executar_etapa72()