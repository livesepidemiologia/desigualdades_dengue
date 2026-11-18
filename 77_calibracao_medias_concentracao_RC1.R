# ============================================================
# 77 — Calibração das médias e concentração dos erros — RC1
# Brasil, 2022–2025
#
# - Reutiliza os modelos e as simulações da etapa 75.
# - Compara médias previstas diretamente e médias simuladas.
# - Quantifica o erro-padrão de Monte Carlo.
# - Identifica contribuições municipais aos erros.
# - Não reajusta modelos nem modifica contagens.
# ============================================================

executar_etapa77 <- function(
    pasta_projeto = path.expand("~/desigualdades_dengue")
) {
  
  if (!requireNamespace("glmmTMB", quietly = TRUE)) {
    stop("Instale o pacote glmmTMB antes de executar.")
  }
  
  pasta74 <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa74"
  )
  
  pasta75 <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa75"
  )
  
  pasta77 <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa77"
  )
  
  arquivo_base <- file.path(
    pasta74, "br_74_preparacao_renda_continua.rds"
  )
  
  nomes <- c("atual_RC1", "restrito_RC1")
  
  arquivos_modelos <- setNames(
    file.path(
      pasta75,
      paste0("br_75_modelo_", nomes, ".rds")
    ),
    nomes
  )
  
  arquivos_simulacoes <- setNames(
    file.path(
      pasta75,
      paste0("br_75_simulacoes_", nomes, ".rds")
    ),
    nomes
  )
  
  entradas <- c(
    arquivo_base,
    unname(arquivos_modelos),
    unname(arquivos_simulacoes)
  )
  
  faltantes <- entradas[!file.exists(entradas)]
  
  if (length(faltantes)) {
    stop(
      "Arquivos ausentes:\n",
      paste(faltantes, collapse = "\n")
    )
  }
  
  hashes_antes <- tools::md5sum(entradas)
  
  conferir <- function(x, y, descricao) {
    if (!isTRUE(all.equal(
      x, y,
      tolerance = 0,
      check.attributes = FALSE
    ))) {
      stop("Divergência: ", descricao)
    }
  }
  
  percentual <- function(numerador, denominador) {
    if (is.finite(denominador) && denominador > 0) {
      100 * numerador / denominador
    } else {
      NA_real_
    }
  }
  
  message("1/4 — Conferindo entradas e alinhamento dos registros...")
  
  preparacao <- readRDS(arquivo_base)
  base <- preparacao$base
  
  if (!is.data.frame(base)) {
    stop("A preparação não contém uma base de dados válida.")
  }
  
  obrigatorias <- c(
    "municipio", "ano_fator", "regiao",
    "populacao", "log_populacao", "renda_log2_c",
    "pop_s1", "pop_s2", "pop_s3",
    "casos_atual", "casos_restrito"
  )
  
  ausentes <- setdiff(obrigatorias, names(base))
  
  if (length(ausentes)) {
    stop("Colunas ausentes: ", paste(ausentes, collapse = ", "))
  }
  
  anos <- suppressWarnings(
    as.integer(as.character(base$ano_fator))
  )
  
  municipios <- as.character(base$municipio)
  regioes <- as.character(base$regiao)
  
  if (
    anyNA(anos) ||
    anyNA(municipios) ||
    anyNA(regioes) ||
    !setequal(unique(anos), 2022:2025)
  ) {
    stop("Identificadores, regiões ou anos inválidos.")
  }
  
  if (anyDuplicated(paste(municipios, anos, sep = "|"))) {
    stop("Existem chaves município-ano duplicadas.")
  }
  
  painel <- table(municipios, anos)
  
  if (ncol(painel) != 4L || any(painel != 1L)) {
    stop("O painel não contém uma linha por município em cada ano.")
  }
  
  if (
    any(!is.finite(base$populacao)) ||
    any(base$populacao <= 0)
  ) {
    stop("População ausente, não finita ou não positiva.")
  }
  
  tabelas_calibracao <- list()
  tabelas_municipais <- list()
  tabelas_concentracao <- list()
  tabelas_top <- list()
  conferencias <- list()
  configuracoes <- list()
  
  for (nome in nomes) {
    
    message("   Modelo: ", nome)
    
    resposta <- if (nome == "atual_RC1") {
      "casos_atual"
    } else {
      "casos_restrito"
    }
    
    modelo <- readRDS(arquivos_modelos[[nome]])
    salvo <- readRDS(arquivos_simulacoes[[nome]])
    
    if (!inherits(modelo, "glmmTMB")) {
      stop(nome, ": objeto não é glmmTMB.")
    }
    
    if (
      !isTRUE(modelo$fit$convergence == 0) ||
      !isTRUE(modelo$sdr$pdHess)
    ) {
      stop(nome, ": convergência ou Hessiana não aprovada.")
    }
    
    simulacao <- salvo$simulacao
    
    if (!inherits(simulacao, "DHARMa")) {
      stop(nome, ": simulação DHARMa não encontrada.")
    }
    
    configuracoes[[nome]] <- salvo$configuracao
    
    # Se a configuração estiver explicitamente registrada,
    # exige simulações condicionais.
    modo <- salvo$configuracao$simulateREs
    
    if (
      !is.null(modo) &&
      !identical(as.character(modo), "conditional")
    ) {
      stop(nome, ": simulações não registradas como condicionais.")
    }
    
    quadro <- stats::model.frame(modelo)
    
    if (nrow(quadro) != nrow(base)) {
      stop(nome, ": número de linhas incompatível.")
    }
    
    for (coluna in c("municipio", "ano_fator", "regiao")) {
      
      if (!coluna %in% names(quadro)) {
        stop(nome, ": coluna ausente no modelo: ", coluna)
      }
      
      conferir(
        as.character(quadro[[coluna]]),
        as.character(base[[coluna]]),
        paste(nome, "ordem de", coluna)
      )
    }
    
    for (coluna in c(
      "renda_log2_c", "pop_s1", "pop_s2", "pop_s3"
    )) {
      
      if (!coluna %in% names(quadro)) {
        stop(nome, ": preditor ausente no modelo: ", coluna)
      }
      
      conferir(
        as.numeric(quadro[[coluna]]),
        as.numeric(base[[coluna]]),
        paste(nome, coluna)
      )
    }
    
    conferir(
      as.numeric(stats::model.offset(quadro)),
      as.numeric(base$log_populacao),
      paste(nome, "offset")
    )
    
    observado <- as.numeric(base[[resposta]])
    
    if (
      any(!is.finite(observado)) ||
      any(observado < 0) ||
      any(observado != floor(observado))
    ) {
      stop(nome, ": contagens observadas inválidas.")
    }
    
    conferir(
      as.numeric(stats::model.response(quadro)),
      observado,
      paste(nome, "resposta do modelo")
    )
    
    conferir(
      as.numeric(simulacao$observedResponse),
      observado,
      paste(nome, "resposta da simulação")
    )
    
    simulados <- as.matrix(simulacao$simulatedResponse)
    
    if (
      nrow(simulados) != nrow(base) ||
      ncol(simulados) < 2L ||
      any(!is.finite(simulados)) ||
      any(simulados < 0)
    ) {
      stop(nome, ": matriz de simulações inválida.")
    }
    
    numero_simulacoes <- ncol(simulados)
    
    message("2/4 — Extraindo médias previstas: ", nome)
    
    # Sem newdata: utiliza exatamente as linhas do ajuste.
    # re.form = NULL: inclui efeitos municipais estimados.
    previsto <- as.numeric(stats::predict(
      modelo,
      type = "response",
      re.form = NULL
    ))
    
    if (
      length(previsto) != nrow(base) ||
      any(!is.finite(previsto)) ||
      any(previsto < 0)
    ) {
      stop(nome, ": médias previstas inválidas.")
    }
    
    municipal <- data.frame(
      modelo = nome,
      codigo_ibge = municipios,
      regiao = regioes,
      ano = anos,
      populacao = as.numeric(base$populacao),
      observado = observado,
      previsto = previsto,
      erro_previsto_menos_observado = previsto - observado,
      erro_absoluto = abs(previsto - observado),
      stringsAsFactors = FALSE
    )
    
    # Os códigos são preservados. Não são atribuídos nomes
    # municipais sem um dicionário conferido.
    tabelas_municipais[[nome]] <- municipal
    
    grupos <- split(
      seq_len(nrow(base)),
      interaction(regioes, anos, drop = TRUE)
    )
    
    calibracao_modelo <- list()
    concentracao_modelo <- list()
    top_modelo <- list()
    
    message("3/4 — Calculando calibração e concentração: ", nome)
    
    for (j in seq_along(grupos)) {
      
      i <- grupos[[j]]
      
      total_observado <- sum(observado[i])
      total_previsto <- sum(previsto[i])
      
      # Cada coluna corresponde a uma simulação completa.
      totais_simulados <- colSums(
        simulados[i, , drop = FALSE]
      )
      
      media_simulada <- mean(totais_simulados)
      
      # Erro-padrão de Monte Carlo da média das simulações.
      ep_mc <- stats::sd(totais_simulados) /
        sqrt(numero_simulacoes)
      
      diferenca_mc <- media_simulada - total_previsto
      
      discrepancia_em_ep_mc <- if (ep_mc > 0) {
        diferenca_mc / ep_mc
      } else {
        NA_real_
      }
      
      # Intervalo aproximado para a média das simulações.
      # NÃO é intervalo preditivo nem IC dos parâmetros.
      margem_mc <- stats::qt(
        0.975,
        df = numero_simulacoes - 1L
      ) * ep_mc
      
      calibracao_modelo[[j]] <- data.frame(
        modelo = nome,
        regiao = regioes[i[1]],
        ano = anos[i[1]],
        municipios = length(i),
        observado = total_observado,
        previsto_direto = total_previsto,
        media_simulada = media_simulada,
        erro_direto = total_previsto - total_observado,
        erro_direto_percentual = percentual(
          total_previsto - total_observado,
          total_observado
        ),
        diferenca_simulada_menos_direta = diferenca_mc,
        ep_monte_carlo = ep_mc,
        mc_media_limite_inferior = media_simulada - margem_mc,
        mc_media_limite_superior = media_simulada + margem_mc,
        discrepancia_em_ep_mc = discrepancia_em_ep_mc,
        stringsAsFactors = FALSE
      )
      
      d <- municipal[i, , drop = FALSE]
      
      # Desempate por código municipal para resultado reproduzível.
      d <- d[
        order(-d$erro_absoluto, d$codigo_ibge),
        ,
        drop = FALSE
      ]
      
      soma_erros_absolutos <- sum(d$erro_absoluto)
      soma_erros_assinados <- sum(
        d$erro_previsto_menos_observado
      )
      
      d$posicao_erro_absoluto <- seq_len(nrow(d))
      
      d$participacao_erro_absoluto_pct <- if (
        soma_erros_absolutos > 0
      ) {
        100 * d$erro_absoluto / soma_erros_absolutos
      } else {
        NA_real_
      }
      
      d$participacao_acumulada_pct <- cumsum(
        d$participacao_erro_absoluto_pct
      )
      
      top_modelo[[j]] <- utils::head(d, 10L)
      
      n_top10 <- min(10L, nrow(d))
      n_top1pct <- max(1L, ceiling(0.01 * nrow(d)))
      
      n_para_50pct <- if (soma_erros_absolutos > 0) {
        which(d$participacao_acumulada_pct >= 50)[1]
      } else {
        NA_integer_
      }
      
      concentracao_modelo[[j]] <- data.frame(
        modelo = nome,
        regiao = regioes[i[1]],
        ano = anos[i[1]],
        municipios = nrow(d),
        observado = total_observado,
        previsto = total_previsto,
        erro_agregado_assinado = soma_erros_assinados,
        soma_erros_absolutos_municipais = soma_erros_absolutos,
        erro_absoluto_municipal_pct_observado = percentual(
          soma_erros_absolutos,
          total_observado
        ),
        municipios_superestimados = sum(
          d$erro_previsto_menos_observado > 0
        ),
        municipios_subestimados = sum(
          d$erro_previsto_menos_observado < 0
        ),
        municipios_para_50pct_erro_absoluto = n_para_50pct,
        top10_municipios = n_top10,
        top10_pct_erro_absoluto = percentual(
          sum(d$erro_absoluto[seq_len(n_top10)]),
          soma_erros_absolutos
        ),
        top10_pct_populacao_grupo = percentual(
          sum(d$populacao[seq_len(n_top10)]),
          sum(d$populacao)
        ),
        top1pct_municipios = n_top1pct,
        top1pct_pct_erro_absoluto = percentual(
          sum(d$erro_absoluto[seq_len(n_top1pct)]),
          soma_erros_absolutos
        ),
        stringsAsFactors = FALSE
      )
    }
    
    calibracao <- do.call(rbind, calibracao_modelo)
    concentracao <- do.call(rbind, concentracao_modelo)
    top <- do.call(rbind, top_modelo)
    
    conferir(
      sum(calibracao$observado),
      sum(observado),
      paste(nome, "conservação dos observados")
    )
    
    # Tolerância apenas para soma de valores de ponto flutuante.
    if (!isTRUE(all.equal(
      sum(calibracao$previsto_direto),
      sum(previsto),
      tolerance = 1e-10
    ))) {
      stop(nome, ": falha na reconciliação das previsões.")
    }
    
    tabelas_calibracao[[nome]] <- calibracao
    tabelas_concentracao[[nome]] <- concentracao
    tabelas_top[[nome]] <- top
    
    conferencias[[nome]] <- data.frame(
      modelo = nome,
      observacoes = nrow(base),
      municipios = length(unique(municipios)),
      simulacoes = numero_simulacoes,
      registros_observados = sum(observado),
      registros_previstos = sum(previsto),
      resposta_ordem_preditores_conferidos = TRUE,
      stringsAsFactors = FALSE
    )
    
    rm(modelo, salvo, simulacao, simulados)
  }
  
  juntar <- function(x) {
    y <- do.call(rbind, x)
    rownames(y) <- NULL
    y
  }
  
  conferencia <- juntar(conferencias)
  calibracao <- juntar(tabelas_calibracao)
  concentracao <- juntar(tabelas_concentracao)
  top_municipios <- juntar(tabelas_top)
  municipal <- juntar(tabelas_municipais)
  
  maiores_erros <- calibracao[
    order(-abs(calibracao$erro_direto)),
    ,
    drop = FALSE
  ]
  
  if (!identical(hashes_antes, tools::md5sum(entradas))) {
    stop("Um arquivo de entrada foi alterado durante a execução.")
  }
  
  notas <- c(
    "Previsões condicionadas aos efeitos municipais estimados.",
    "Avaliação nos dados usados no ajuste; não é validação externa.",
    "Nenhum modelo reajustado e nenhuma contagem modificada.",
    paste(
      "Erro positivo indica superestimação;",
      "erro negativo indica subestimação."
    ),
    paste(
      "Erro-padrão de Monte Carlo = desvio-padrão dos",
      "totais simulados dividido pela raiz do número de simulações."
    ),
    paste(
      "Os limites de Monte Carlo são aproximações para a média",
      "das simulações, não intervalos de confiança dos parâmetros."
    ),
    paste(
      "Discrepância em erros-padrão de Monte Carlo é descritiva;",
      "não foi utilizada como regra automática de aprovação."
    ),
    paste(
      "Concentração calculada sobre a soma dos erros absolutos",
      "municipais, evitando cancelamento entre erros de sinais opostos."
    ),
    paste(
      "Maior contribuição ao erro não prova influência sobre",
      "coeficientes e não justifica exclusão do município."
    ),
    "Códigos IBGE preservados, sem atribuição de nomes não conferidos.",
    "Nenhum modelo declarado final."
  )
  
  resultado <- list(
    conferencia = conferencia,
    calibracao = calibracao,
    concentracao = concentracao,
    top_municipios = top_municipios,
    previsoes_municipais = municipal,
    configuracoes_simulacoes = configuracoes,
    notas = notas,
    hashes_entrada = hashes_antes,
    sessao = utils::sessionInfo()
  )
  
  message("4/4 — Salvando e conferindo os resultados...")
  
  dir.create(pasta77, recursive = TRUE, showWarnings = FALSE)
  
  arquivo_rds <- file.path(
    pasta77, "br_77_calibracao_medias_concentracao_RC1.rds"
  )
  
  saveRDS(resultado, arquivo_rds)
  
  if (!identical(resultado, readRDS(arquivo_rds))) {
    stop("Falha na releitura do RDS.")
  }
  
  tabelas <- list(
    conferencia = conferencia,
    calibracao = calibracao,
    concentracao = concentracao,
    top_municipios = top_municipios,
    previsoes_municipais = municipal
  )
  
  for (nome_tabela in names(tabelas)) {
    
    arquivo_csv <- file.path(
      pasta77,
      paste0("br_77_", nome_tabela, ".csv")
    )
    
    utils::write.csv(
      tabelas[[nome_tabela]],
      arquivo_csv,
      row.names = FALSE,
      fileEncoding = "UTF-8",
      na = ""
    )
    
    relido <- utils::read.csv(
      arquivo_csv,
      check.names = FALSE,
      fileEncoding = "UTF-8"
    )
    
    if (
      !identical(dim(relido), dim(tabelas[[nome_tabela]])) ||
      !identical(names(relido), names(tabelas[[nome_tabela]]))
    ) {
      stop("Falha estrutural no CSV: ", nome_tabela)
    }
  }
  
  cat("\nCONFERÊNCIA GERAL\n")
  print(conferencia, row.names = FALSE)
  
  cat("\nDEZ MAIORES ERROS DAS MÉDIAS PREVISTAS DIRETAMENTE\n")
  print(
    utils::head(
      maiores_erros[, c(
        "modelo", "regiao", "ano", "observado",
        "previsto_direto", "media_simulada",
        "erro_direto_percentual",
        "ep_monte_carlo",
        "discrepancia_em_ep_mc"
      )],
      10L
    ),
    row.names = FALSE
  )
  
  # Exibe concentração nos mesmos dez grupos acima.
  selecionados <- utils::head(maiores_erros, 10L)
  
  chave <- function(d) {
    paste(d$modelo, d$regiao, d$ano, sep = "|")
  }
  
  posicoes <- match(
    chave(selecionados),
    chave(concentracao)
  )
  
  cat("\nCONCENTRAÇÃO DOS ERROS NESSES GRUPOS\n")
  print(
    concentracao[posicoes, c(
      "modelo", "regiao", "ano",
      "municipios",
      "municipios_para_50pct_erro_absoluto",
      "top10_pct_erro_absoluto",
      "top10_pct_populacao_grupo",
      "municipios_superestimados",
      "municipios_subestimados"
    )],
    row.names = FALSE
  )
  
  cat("\nCINCO MAIORES CONTRIBUIÇÕES POR GRUPO SELECIONADO\n")
  
  mostrar <- top_municipios[
    chave(top_municipios) %in% chave(selecionados) &
      top_municipios$posicao_erro_absoluto <= 5L,
    c(
      "modelo", "regiao", "ano", "codigo_ibge",
      "populacao", "observado", "previsto",
      "erro_previsto_menos_observado",
      "participacao_erro_absoluto_pct"
    ),
    drop = FALSE
  ]
  
  print(mostrar, row.names = FALSE)
  
  message(
    "\nEtapa 77 concluída.",
    "\nMédias previstas e simuladas comparadas.",
    "\nContribuições municipais aos erros quantificadas.",
    "\nRDS relido e estrutura dos CSVs conferida.",
    "\nEntradas preservadas; nenhum modelo reajustado."
  )
  
  invisible(resultado)
}

calibracao77 <- executar_etapa77()