# ============================================================
# 71 — Suporte das comparações entre renda e porte populacional
# Brasil, 2022–2025
#
# Entrada: base municipal utilizada nos modelos da etapa 64.
# Não ajusta modelos, não exclui municípios e não imputa valores.
#
# Sobreposição:
# Interseção das faixas populacionais observadas em Q1 e Q5
# dentro de cada região e ano.
# É uma descrição inicial; extremos podem ampliar essa faixa.
# Não demonstra, por si só, comparabilidade ou ausência de viés.
# ============================================================

executar_etapa71 <- function(
    projeto = path.expand("~/desigualdades_dengue")) {
  
  pacotes <- c("dplyr", "tidyr", "tibble")
  
  ausentes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(ausentes) > 0L) {
    stop(
      "Instale os pacotes necessários: ",
      paste(ausentes, collapse = ", ")
    )
  }
  
  arquivo_base <- file.path(
    projeto, "resultados", "modelos", "etapa64",
    "br_64_base_modelos.rds"
  )
  
  pasta_saida <- file.path(
    projeto, "resultados", "modelos", "etapa71"
  )
  
  pasta_tabelas <- file.path(
    projeto, "resultados", "tabelas"
  )
  
  if (!file.exists(arquivo_base)) {
    stop("Base não encontrada: ", arquivo_base)
  }
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_tabelas, recursive = TRUE, showWarnings = FALSE)
  
  hash_antes <- unname(tools::md5sum(arquivo_base))
  
  message("1/4 — Lendo e conferindo a base dos modelos...")
  
  original <- readRDS(arquivo_base)
  
  campos <- c(
    "municipio", "ano", "regiao", "renda",
    "populacao", "casos_atual", "casos_restrito"
  )
  
  faltantes <- setdiff(campos, names(original))
  
  if (length(faltantes) > 0L) {
    stop("Campos ausentes: ", paste(faltantes, collapse = ", "))
  }
  
  base <- tibble::as_tibble(original[, campos])
  
  if (anyNA(base)) {
    stop("Há valores ausentes nos campos necessários. Conferir a base.")
  }
  
  numericos <- c("populacao", "casos_atual", "casos_restrito")
  
  for (campo in numericos) {
    if (!is.numeric(base[[campo]]) ||
        any(!is.finite(base[[campo]]))) {
      stop("Campo não numérico ou com valores não finitos: ", campo)
    }
  }
  
  if (any(base$populacao <= 0) ||
      any(base$casos_atual < 0) ||
      any(base$casos_restrito < 0) ||
      any(base$casos_restrito > base$casos_atual)) {
    stop("Inconsistência em população ou contagens.")
  }
  
  for (campo in c("casos_atual", "casos_restrito")) {
    if (any(abs(base[[campo]] - round(base[[campo]])) > 1e-8)) {
      stop("Contagem não inteira em: ", campo)
    }
  }
  
  base <- base |>
    dplyr::mutate(
      municipio = as.character(municipio),
      ano = suppressWarnings(as.integer(as.character(ano))),
      regiao = as.character(regiao),
      renda = as.character(renda)
    )
  
  regioes <- c(
    "Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste"
  )
  
  quintis <- paste0("Q", 1:5)
  anos <- 2022:2025
  
  if (anyNA(base$ano) ||
      !setequal(unique(base$ano), anos) ||
      !setequal(unique(base$regiao), regioes) ||
      !setequal(unique(base$renda), quintis)) {
    stop("Anos, regiões ou categorias de renda diferentes do esperado.")
  }
  
  if (anyDuplicated(base[c("municipio", "ano")])) {
    stop("Duplicidade de município e ano.")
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
    stop("A base não corresponde ao painel esperado de 5.570 municípios.")
  }
  
  rotulos_porte <- c(
    "Até 20 mil",
    "Mais de 20 até 50 mil",
    "Mais de 50 até 100 mil",
    "Mais de 100 até 500 mil",
    "Mais de 500 mil"
  )
  
  base <- base |>
    dplyr::mutate(
      porte = as.character(
        cut(
          populacao,
          breaks = c(0, 20000, 50000, 100000, 500000, Inf),
          labels = rotulos_porte,
          right = TRUE,
          include.lowest = TRUE
        )
      )
    )
  
  if (anyNA(base$porte)) {
    stop("Algum município ficou sem classificação de porte.")
  }
  
  message("2/4 — Descrevendo composição e sobreposição populacional...")
  
  # Composição completa: inclui células sem municípios.
  composicao_observada <- base |>
    dplyr::group_by(ano, regiao, renda, porte) |>
    dplyr::summarise(
      municipios = dplyr::n(),
      populacao_total = sum(populacao),
      registros_atual = sum(casos_atual),
      registros_restrito = sum(casos_restrito),
      .groups = "drop"
    )
  
  composicao <- tidyr::expand_grid(
    ano = anos,
    regiao = regioes,
    renda = quintis,
    porte = rotulos_porte
  ) |>
    dplyr::left_join(
      composicao_observada,
      by = c("ano", "regiao", "renda", "porte")
    ) |>
    dplyr::mutate(
      dplyr::across(
        c(
          municipios, populacao_total,
          registros_atual, registros_restrito
        ),
        ~ tidyr::replace_na(.x, 0)
      ),
      celula_vazia = municipios == 0,
      taxa_atual_100mil = dplyr::if_else(
        populacao_total > 0,
        registros_atual / populacao_total * 1e5,
        NA_real_
      ),
      taxa_restrita_100mil = dplyr::if_else(
        populacao_total > 0,
        registros_restrito / populacao_total * 1e5,
        NA_real_
      )
    )
  
  # Distribuição do porte sem categorizar a população.
  distribuicao <- base |>
    dplyr::group_by(ano, regiao, renda) |>
    dplyr::summarise(
      municipios = dplyr::n(),
      populacao_total = sum(populacao),
      minimo = min(populacao),
      p10 = unname(stats::quantile(populacao, 0.10)),
      p25 = unname(stats::quantile(populacao, 0.25)),
      mediana = stats::median(populacao),
      p75 = unname(stats::quantile(populacao, 0.75)),
      p90 = unname(stats::quantile(populacao, 0.90)),
      maximo = max(populacao),
      .groups = "drop"
    )
  
  # Sobreposição Q1–Q5 por região e ano.
  grade <- tidyr::expand_grid(ano = anos, regiao = regioes)
  
  sobreposicao <- dplyr::bind_rows(
    lapply(seq_len(nrow(grade)), function(i) {
      
      ano_i <- grade$ano[i]
      regiao_i <- grade$regiao[i]
      
      dados <- base[
        base$ano == ano_i & base$regiao == regiao_i,
      ]
      
      q1 <- dados[dados$renda == "Q1", ]
      q5 <- dados[dados$renda == "Q5", ]
      
      ambos_presentes <- nrow(q1) > 0L && nrow(q5) > 0L
      
      inferior <- superior <- NA_real_
      n1 <- n5 <- NA_integer_
      p1 <- p5 <- NA_real_
      
      situacao <- "Não avaliável: Q1 ou Q5 sem municípios"
      
      if (ambos_presentes) {
        
        inferior <- max(min(q1$populacao), min(q5$populacao))
        superior <- min(max(q1$populacao), max(q5$populacao))
        
        if (inferior <= superior) {
          
          dentro1 <- q1$populacao >= inferior &
            q1$populacao <= superior
          
          dentro5 <- q5$populacao >= inferior &
            q5$populacao <= superior
          
          n1 <- sum(dentro1)
          n5 <- sum(dentro5)
          
          p1 <- 100 * sum(q1$populacao[dentro1]) /
            sum(q1$populacao)
          
          p5 <- 100 * sum(q5$populacao[dentro5]) /
            sum(q5$populacao)
          
          situacao <- "Faixas populacionais com interseção"
          
        } else {
          
          n1 <- n5 <- 0L
          p1 <- p5 <- 0
          
          situacao <- "Faixas populacionais sem interseção"
          
          inferior <- superior <- NA_real_
        }
      }
      
      tibble::tibble(
        ano = ano_i,
        regiao = regiao_i,
        municipios_q1 = nrow(q1),
        municipios_q5 = nrow(q5),
        limite_inferior_comum = inferior,
        limite_superior_comum = superior,
        q1_municipios_na_faixa = n1,
        q5_municipios_na_faixa = n5,
        q1_pct_municipios_na_faixa =
          if (ambos_presentes) 100 * n1 / nrow(q1) else NA_real_,
        q5_pct_municipios_na_faixa =
          if (ambos_presentes) 100 * n5 / nrow(q5) else NA_real_,
        q1_pct_populacao_na_faixa = p1,
        q5_pct_populacao_na_faixa = p5,
        situacao = situacao
      )
    })
  )
  
  message("3/4 — Conferindo concentração e conservação das contagens...")
  
  # Maiores contribuições em cada região, quintil e ano.
  # Ordenação separada para cada definição do numerador.
  concentracao <- base |>
    tidyr::pivot_longer(
      cols = c(casos_atual, casos_restrito),
      names_to = "definicao",
      values_to = "registros"
    ) |>
    dplyr::group_by(ano, regiao, renda, definicao) |>
    dplyr::arrange(
      dplyr::desc(registros), municipio,
      .by_group = TRUE
    ) |>
    dplyr::mutate(
      posicao = dplyr::row_number(),
      municipios_grupo = dplyr::n(),
      registros_grupo = sum(registros),
      populacao_grupo = sum(populacao),
      percentual_registros = dplyr::if_else(
        registros_grupo > 0,
        100 * registros / registros_grupo,
        NA_real_
      ),
      percentual_acumulado = dplyr::if_else(
        registros_grupo > 0,
        100 * cumsum(registros) / registros_grupo,
        NA_real_
      ),
      percentual_populacao = 100 * populacao / populacao_grupo
    ) |>
    dplyr::filter(posicao <= 10L) |>
    dplyr::ungroup()
  
  antes <- base |>
    dplyr::group_by(ano) |>
    dplyr::summarise(
      municipios = dplyr::n(),
      populacao = sum(populacao),
      atual = sum(casos_atual),
      restrito = sum(casos_restrito),
      .groups = "drop"
    )
  
  depois <- composicao |>
    dplyr::group_by(ano) |>
    dplyr::summarise(
      municipios = sum(municipios),
      populacao = sum(populacao_total),
      atual = sum(registros_atual),
      restrito = sum(registros_restrito),
      .groups = "drop"
    )
  
  conferencia <- dplyr::inner_join(
    antes, depois, by = "ano",
    suffix = c("_antes", "_depois")
  ) |>
    dplyr::transmute(
      ano,
      diferenca_municipios = municipios_depois - municipios_antes,
      diferenca_populacao = populacao_depois - populacao_antes,
      diferenca_atual = atual_depois - atual_antes,
      diferenca_restrito = restrito_depois - restrito_antes
    )
  
  if (any(as.matrix(conferencia[, -1]) != 0)) {
    stop("Falha na conservação das contagens ou da população.")
  }
  
  if (!identical(
    hash_antes, unname(tools::md5sum(arquivo_base))
  )) {
    stop("O arquivo de entrada foi alterado durante a execução.")
  }
  
  notas <- c(
    "Análise descritiva do suporte das comparações; nenhum modelo ajustado.",
    "População utilizada: mesma série anual da base dos modelos.",
    "Porte definido a cada ano; municípios podem mudar de categoria.",
    "Renda e região foram conferidas como constantes por município.",
    "Células vazias têm zero municípios e taxa não estimável.",
    "Zeros nas células vazias são totais agregados de conjuntos vazios.",
    "Nenhuma contagem municipal foi imputada nesta etapa.",
    "Sobreposição usa a interseção dos mínimos e máximos de Q1 e Q5.",
    "Uma interseção ampla pode depender de municípios extremos.",
    "Consultar também p10, p25, mediana, p75 e p90.",
    "Sobreposição de porte não garante comparabilidade dos grupos.",
    "Maiores contribuições não equivalem a influência sobre coeficientes.",
    "Não foram identificados ou excluídos outliers automaticamente.",
    "Municipio contém o identificador utilizado na base dos modelos.",
    "Permanecem as ressalvas de cobertura e compatibilização territorial."
  )
  
  resultado <- list(
    composicao = composicao,
    distribuicao_populacional = distribuicao,
    sobreposicao_q1_q5 = sobreposicao,
    maiores_contribuicoes = concentracao,
    conferencia = conferencia,
    notas = notas,
    arquivo_entrada = arquivo_base,
    hash_entrada = hash_antes
  )
  
  message("4/4 — Salvando, relendo e exibindo os resultados...")
  
  arquivo_rds <- file.path(
    pasta_saida, "br_71_suporte_renda_porte.rds"
  )
  
  saveRDS(resultado, arquivo_rds)
  
  if (!identical(resultado, readRDS(arquivo_rds))) {
    stop("Falha na conferência do RDS salvo.")
  }
  
  tabelas <- list(
    composicao = composicao,
    distribuicao_populacional = distribuicao,
    sobreposicao_q1_q5 = sobreposicao,
    maiores_contribuicoes = concentracao,
    conferencia = conferencia
  )
  
  for (nome in names(tabelas)) {
    
    caminho <- file.path(
      pasta_tabelas,
      paste0("br_71_", nome, ".csv")
    )
    
    utils::write.csv2(
      tabelas[[nome]],
      caminho,
      row.names = FALSE,
      fileEncoding = "UTF-8",
      na = ""
    )
    
    relida <- utils::read.csv2(
      caminho,
      fileEncoding = "UTF-8",
      check.names = FALSE,
      colClasses = "character",
      na.strings = ""
    )
    
    if (nrow(relida) != nrow(tabelas[[nome]]) ||
        !identical(names(relida), names(tabelas[[nome]]))) {
      stop("Falha na estrutura do CSV: ", caminho)
    }
  }
  
  writeLines(
    notas,
    file.path(pasta_saida, "br_71_notas.txt"),
    useBytes = TRUE
  )
  
  capture.output(
    sessionInfo(),
    file = file.path(pasta_saida, "br_71_sessionInfo.txt")
  )
  
  cat("\nPORTE POPULACIONAL DE Q1 E Q5 — 2022\n")
  
  distribuicao |>
    dplyr::filter(ano == 2022L, renda %in% c("Q1", "Q5")) |>
    print(n = Inf, width = Inf)
  
  cat("\nSOBREPOSIÇÃO Q1–Q5 — 2022\n")
  
  sobreposicao |>
    dplyr::filter(ano == 2022L) |>
    print(n = Inf, width = Inf)
  
  cat("\nMUNICÍPIOS POR PORTE, REGIÃO E RENDA — 2022\n")
  
  composicao |>
    dplyr::filter(ano == 2022L, renda %in% c("Q1", "Q5")) |>
    dplyr::select(regiao, renda, porte, municipios) |>
    tidyr::pivot_wider(
      names_from = porte,
      values_from = municipios
    ) |>
    print(n = Inf, width = Inf)
  
  cat("\nMAIORES CONTRIBUIÇÕES — Q5 EM 2022 — REGRA ATUAL\n")
  
  concentracao |>
    dplyr::filter(
      ano == 2022L,
      renda == "Q5",
      definicao == "casos_atual",
      posicao <= 3L
    ) |>
    dplyr::select(
      regiao, municipio, populacao, registros,
      percentual_registros, percentual_acumulado
    ) |>
    print(n = Inf, width = Inf)
  
  cat("\nCONSERVAÇÃO — DIFERENÇAS DEVEM SER ZERO\n")
  print(conferencia, n = Inf, width = Inf)
  
  message(
    "\nEtapa 71 concluída.",
    "\nComposição, sobreposição e concentração salvas.",
    "\nRDS relido e conferido; estrutura dos CSVs conferida.",
    "\nBase de entrada preservada.",
    "\nNenhum município excluído e nenhum modelo ajustado."
  )
  
  invisible(resultado)
}

suporte71 <- executar_etapa71()