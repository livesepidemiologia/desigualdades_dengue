# ============================================================
# 76 — Diagnósticos localizados dos modelos RC1
# Brasil, 2022–2025
#
# Reutiliza a preparação, os modelos e as simulações salvas.
# Não ajusta modelos, não exclui municípios e não altera casos.
# Correlações são descritivas, sem testes de significância.
# ============================================================

executar_etapa76 <- function(
    pasta_projeto = path.expand("~/desigualdades_dengue")
) {
  
  if (!requireNamespace("glmmTMB", quietly = TRUE)) {
    stop("O pacote glmmTMB precisa estar instalado.")
  }
  
  pasta74 <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa74"
  )
  
  pasta75 <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa75"
  )
  
  pasta76 <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa76"
  )
  
  arquivo_preparacao <- file.path(
    pasta74, "br_74_preparacao_renda_continua.rds"
  )
  
  nomes_modelos <- c("atual_RC1", "restrito_RC1")
  
  arquivos_modelos <- setNames(
    file.path(
      pasta75,
      paste0("br_75_modelo_", nomes_modelos, ".rds")
    ),
    nomes_modelos
  )
  
  arquivos_simulacoes <- setNames(
    file.path(
      pasta75,
      paste0("br_75_simulacoes_", nomes_modelos, ".rds")
    ),
    nomes_modelos
  )
  
  entradas <- c(
    arquivo_preparacao,
    unname(arquivos_modelos),
    unname(arquivos_simulacoes)
  )
  
  faltantes <- entradas[!file.exists(entradas)]
  
  if (length(faltantes) > 0L) {
    stop(
      "Arquivos não encontrados:\n",
      paste(faltantes, collapse = "\n")
    )
  }
  
  hashes_antes <- tools::md5sum(entradas)
  
  correlacao_segura <- function(x, y) {
    ok <- is.finite(x) & is.finite(y)
    
    if (
      sum(ok) < 3L ||
      length(unique(x[ok])) < 2L ||
      length(unique(y[ok])) < 2L
    ) {
      return(NA_real_)
    }
    
    unname(stats::cor(
      x[ok], y[ok],
      method = "spearman"
    ))
  }
  
  conferir_igualdade <- function(x, y, descricao) {
    if (!isTRUE(all.equal(
      x, y,
      check.attributes = FALSE,
      tolerance = 0
    ))) {
      stop("Divergência na conferência: ", descricao)
    }
  }
  
  resumir_simulacoes <- function(observado, simulado) {
    
    limites <- unname(stats::quantile(
      simulado,
      probs = c(0.025, 0.975),
      names = FALSE
    ))
    
    media <- mean(simulado)
    erro <- media - observado
    
    data.frame(
      observado = observado,
      simulado_medio = media,
      limite_simulado_2_5 = limites[1],
      limite_simulado_97_5 = limites[2],
      erro_simulado_menos_observado = erro,
      erro_percentual = if (observado > 0) {
        100 * erro / observado
      } else {
        NA_real_
      },
      posicao_observado = if (observado < limites[1]) {
        "Abaixo"
      } else if (observado > limites[2]) {
        "Acima"
      } else {
        "Dentro"
      },
      stringsAsFactors = FALSE
    )
  }
  
  message("1/4 — Conferindo preparação, modelos e simulações...")
  
  preparacao <- readRDS(arquivo_preparacao)
  
  if (!is.list(preparacao) || !is.data.frame(preparacao$base)) {
    stop("A preparação da etapa 74 não contém a base esperada.")
  }
  
  base <- preparacao$base
  
  obrigatorias <- c(
    "municipio", "ano_fator", "regiao",
    "renda_log2_c", "log_populacao",
    "casos_atual", "casos_restrito"
  )
  
  if (!all(obrigatorias %in% names(base))) {
    stop(
      "Colunas ausentes na base: ",
      paste(setdiff(obrigatorias, names(base)), collapse = ", ")
    )
  }
  
  ano <- suppressWarnings(
    as.integer(as.character(base$ano_fator))
  )
  
  if (anyNA(ano) || !setequal(unique(ano), 2022:2025)) {
    stop("Anos ausentes ou diferentes de 2022–2025.")
  }
  
  chave <- paste(as.character(base$municipio), ano, sep = "|")
  
  if (
    anyNA(base$municipio) ||
    anyNA(base$regiao) ||
    anyDuplicated(chave)
  ) {
    stop("Município/região ausente ou chave município-ano duplicada.")
  }
  
  painel <- table(as.character(base$municipio), ano)
  
  if (ncol(painel) != 4L || any(painel != 1L)) {
    stop("O painel não possui exatamente uma linha por município-ano.")
  }
  
  if (
    any(!is.finite(base$renda_log2_c)) ||
    any(!is.finite(base$log_populacao))
  ) {
    stop("Renda ou log da população contém valores não finitos.")
  }
  
  resultados_grupos <- list()
  resultados_temporais <- list()
  conferencias <- list()
  dados_residuais <- list()
  
  for (nome in nomes_modelos) {
    
    message("   Conferindo: ", nome)
    
    resposta <- if (nome == "atual_RC1") {
      "casos_atual"
    } else {
      "casos_restrito"
    }
    
    modelo <- readRDS(arquivos_modelos[[nome]])
    salvo <- readRDS(arquivos_simulacoes[[nome]])
    
    if (!inherits(modelo, "glmmTMB")) {
      stop(nome, ": o arquivo não contém um modelo glmmTMB.")
    }
    
    simulacao <- salvo$simulacao
    
    if (!inherits(simulacao, "DHARMa")) {
      stop(nome, ": objeto de simulação DHARMa não encontrado.")
    }
    
    quadro_modelo <- stats::model.frame(modelo)
    
    if (nrow(quadro_modelo) != nrow(base)) {
      stop(nome, ": número de linhas diferente da preparação.")
    }
    
    conferir_igualdade(
      as.numeric(stats::model.response(quadro_modelo)),
      as.numeric(base[[resposta]]),
      paste(nome, "resposta do modelo")
    )
    
    for (coluna in c("municipio", "ano_fator", "regiao")) {
      
      if (!coluna %in% names(quadro_modelo)) {
        stop(nome, ": coluna ausente no model.frame: ", coluna)
      }
      
      conferir_igualdade(
        as.character(quadro_modelo[[coluna]]),
        as.character(base[[coluna]]),
        paste(nome, "ordem de", coluna)
      )
    }
    
    for (coluna in c("renda_log2_c", "log_populacao")) {
      
      valor_modelo <- if (coluna == "log_populacao") {
        stats::model.offset(quadro_modelo)
      } else {
        quadro_modelo[[coluna]]
      }
      
      conferir_igualdade(
        as.numeric(valor_modelo),
        as.numeric(base[[coluna]]),
        paste(nome, coluna)
      )
    }
    
    observado <- as.numeric(base[[resposta]])
    residuos <- as.numeric(simulacao$scaledResiduals)
    simulados <- as.matrix(simulacao$simulatedResponse)
    
    conferir_igualdade(
      as.numeric(simulacao$observedResponse),
      observado,
      paste(nome, "resposta armazenada nas simulações")
    )
    
    if (
      length(residuos) != nrow(base) ||
      nrow(simulados) != nrow(base) ||
      ncol(simulados) < 2L
    ) {
      stop(nome, ": dimensões incompatíveis nas simulações.")
    }
    
    if (
      any(!is.finite(residuos)) ||
      any(residuos < 0 | residuos > 1) ||
      any(!is.finite(simulados)) ||
      any(simulados < 0)
    ) {
      stop(nome, ": resíduos ou simulações inválidos.")
    }
    
    if (
      any(!is.finite(observado)) ||
      any(observado < 0) ||
      any(observado != floor(observado))
    ) {
      stop(nome, ": contagens observadas inválidas.")
    }
    
    dados <- data.frame(
      municipio = as.character(base$municipio),
      ano = ano,
      regiao = as.character(base$regiao),
      renda_log2_c = base$renda_log2_c,
      log_populacao = base$log_populacao,
      observado = observado,
      residuo = residuos,
      stringsAsFactors = FALSE
    )
    
    dados_residuais[[nome]] <- dados
    
    message("2/4 — Localizando erros por região e ano: ", nome)
    
    indices <- split(
      seq_len(nrow(dados)),
      interaction(dados$regiao, dados$ano, drop = TRUE)
    )
    
    tabelas_modelo <- lapply(indices, function(i) {
      
      registros_simulados <- colSums(
        simulados[i, , drop = FALSE]
      )
      
      zeros_simulados <- colSums(
        simulados[i, , drop = FALSE] == 0
      )
      
      identificacao <- data.frame(
        modelo = nome,
        regiao = dados$regiao[i[1]],
        ano = dados$ano[i[1]],
        municipios = length(i),
        residuo_mediano = stats::median(residuos[i]),
        proporcao_residuo_abaixo_025 = mean(residuos[i] < 0.25),
        proporcao_residuo_acima_075 = mean(residuos[i] > 0.75),
        rho_residuo_renda = correlacao_segura(
          residuos[i], dados$renda_log2_c[i]
        ),
        rho_residuo_populacao = correlacao_segura(
          residuos[i], dados$log_populacao[i]
        ),
        stringsAsFactors = FALSE
      )
      
      rbind(
        cbind(
          identificacao,
          estatistica = "Registros",
          resumir_simulacoes(
            sum(observado[i]),
            registros_simulados
          )
        ),
        cbind(
          identificacao,
          estatistica = "Zeros",
          resumir_simulacoes(
            sum(observado[i] == 0),
            zeros_simulados
          )
        )
      )
    })
    
    tabela_grupos <- do.call(rbind, tabelas_modelo)
    rownames(tabela_grupos) <- NULL
    
    resultados_grupos[[nome]] <- tabela_grupos
    
    conferir_igualdade(
      sum(tabela_grupos$observado[
        tabela_grupos$estatistica == "Registros"
      ]),
      sum(observado),
      paste(nome, "conservação dos registros")
    )
    
    conferir_igualdade(
      sum(tabela_grupos$observado[
        tabela_grupos$estatistica == "Zeros"
      ]),
      sum(observado == 0),
      paste(nome, "conservação dos zeros")
    )
    
    message("3/4 — Conferindo pares de anos: ", nome)
    
    tabelas_temporais <- list()
    contador <- 0L
    
    for (regiao_atual in c("Brasil", unique(dados$regiao))) {
      
      d <- if (regiao_atual == "Brasil") {
        dados
      } else {
        dados[dados$regiao == regiao_atual, , drop = FALSE]
      }
      
      for (ano_inicial in 2022:2024) {
        
        a <- d[
          d$ano == ano_inicial,
          c("municipio", "residuo"),
          drop = FALSE
        ]
        
        b <- d[
          d$ano == ano_inicial + 1L,
          c("municipio", "residuo"),
          drop = FALSE
        ]
        
        posicao <- match(a$municipio, b$municipio)
        
        if (
          anyNA(posicao) ||
          nrow(a) != nrow(b)
        ) {
          stop(
            nome, ": painel incompleto no par ",
            ano_inicial, "–", ano_inicial + 1L,
            ", ", regiao_atual
          )
        }
        
        contador <- contador + 1L
        
        tabelas_temporais[[contador]] <- data.frame(
          modelo = nome,
          regiao = regiao_atual,
          ano_inicial = ano_inicial,
          ano_final = ano_inicial + 1L,
          municipios_pareados = nrow(a),
          rho_residuos_anos_consecutivos = correlacao_segura(
            a$residuo,
            b$residuo[posicao]
          ),
          stringsAsFactors = FALSE
        )
      }
    }
    
    resultados_temporais[[nome]] <- do.call(
      rbind, tabelas_temporais
    )
    
    conferencias[[nome]] <- data.frame(
      modelo = nome,
      observacoes = nrow(dados),
      municipios = length(unique(dados$municipio)),
      simulacoes = ncol(simulados),
      registros_observados = sum(observado),
      zeros_observados = sum(observado == 0),
      zeros_simulados_media = mean(colSums(simulados == 0)),
      resposta_e_ordem_conferidas = TRUE,
      stringsAsFactors = FALSE
    )
    
    rm(modelo, salvo, simulacao, simulados)
  }
  
  grupos <- do.call(rbind, resultados_grupos)
  temporais <- do.call(rbind, resultados_temporais)
  conferencia <- do.call(rbind, conferencias)
  
  rownames(grupos) <- NULL
  rownames(temporais) <- NULL
  rownames(conferencia) <- NULL
  
  grupos <- grupos[
    order(grupos$modelo, grupos$regiao, grupos$ano,
          grupos$estatistica),
    ,
    drop = FALSE
  ]
  
  # Ordenação por magnitude absoluta do erro de registros.
  # O sinal permanece disponível em coluna separada.
  maiores_erros <- grupos[
    grupos$estatistica == "Registros",
    ,
    drop = FALSE
  ]
  
  maiores_erros <- maiores_erros[
    order(
      -abs(maiores_erros$erro_simulado_menos_observado)
    ),
    ,
    drop = FALSE
  ]
  
  hashes_depois <- tools::md5sum(entradas)
  
  if (!identical(hashes_antes, hashes_depois)) {
    stop("Um arquivo de entrada mudou durante a execução.")
  }
  
  notas <- c(
    "Modelos e simulações da etapa 75 reutilizados, sem reajuste.",
    "Nenhuma contagem ou classificação municipal foi modificada.",
    paste(
      "Intervalos são quantis das simulações condicionais salvas;",
      "não são intervalos de confiança dos parâmetros."
    ),
    paste(
      "Erro positivo: média simulada maior que o observado.",
      "Erro negativo: média simulada menor que o observado."
    ),
    paste(
      "Correlações de Spearman são descritivas;",
      "não foram calculados p-valores."
    ),
    paste(
      "Correlação próxima de zero não exclui",
      "relações não monotônicas nos resíduos."
    ),
    paste(
      "Correlações temporais comparam os mesmos municípios",
      "entre dois anos; não constituem testes formais",
      "de autocorrelação de séries individuais."
    ),
    paste(
      "Os diagnósticos condicionais não avaliam, sozinhos,",
      "toda a estrutura dos efeitos aleatórios."
    ),
    "Nenhum modelo foi declarado final."
  )
  
  resultado <- list(
    conferencia = conferencia,
    grupos_regiao_ano = grupos,
    maiores_erros_registros = maiores_erros,
    correlacoes_temporais = temporais,
    dados_residuais = dados_residuais,
    notas = notas,
    hashes_entrada = hashes_antes,
    sessao = utils::sessionInfo()
  )
  
  message("4/4 — Salvando, relendo e exibindo os resultados...")
  
  dir.create(pasta76, recursive = TRUE, showWarnings = FALSE)
  
  arquivo_rds <- file.path(
    pasta76, "br_76_diagnosticos_localizados_RC1.rds"
  )
  
  saveRDS(resultado, arquivo_rds)
  
  if (!identical(resultado, readRDS(arquivo_rds))) {
    stop("Falha na conferência do RDS salvo.")
  }
  
  tabelas <- list(
    conferencia = conferencia,
    grupos_regiao_ano = grupos,
    maiores_erros_registros = maiores_erros,
    correlacoes_temporais = temporais
  )
  
  for (nome_tabela in names(tabelas)) {
    
    arquivo_csv <- file.path(
      pasta76,
      paste0("br_76_", nome_tabela, ".csv")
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
      stop("Falha na conferência estrutural: ", nome_tabela)
    }
  }
  
  cat("\nCONFERÊNCIA DOS ARQUIVOS REUTILIZADOS\n")
  print(conferencia, row.names = FALSE)
  
  cat("\nDEZ MAIORES ERROS ABSOLUTOS DE REGISTROS\n")
  print(
    utils::head(
      maiores_erros[, c(
        "modelo", "regiao", "ano", "municipios",
        "observado", "simulado_medio",
        "erro_simulado_menos_observado",
        "erro_percentual", "posicao_observado"
      )],
      10L
    ),
    row.names = FALSE
  )
  
  cat("\nRESÍDUOS POR REGIÃO E ANO\n")
  print(
    grupos[
      grupos$estatistica == "Registros",
      c(
        "modelo", "regiao", "ano",
        "residuo_mediano",
        "rho_residuo_renda",
        "rho_residuo_populacao"
      )
    ],
    row.names = FALSE
  )
  
  cat("\nCORRELAÇÕES DESCRITIVAS ENTRE ANOS CONSECUTIVOS\n")
  print(temporais, row.names = FALSE)
  
  message(
    "\nEtapa 76 concluída.",
    "\nModelos e simulações reutilizados.",
    "\nEntradas preservadas; nenhum modelo reajustado.",
    "\nRDS relido e estrutura dos CSVs conferida.",
    "\nCorrelações descritivas; nenhum modelo declarado final."
  )
  
  invisible(resultado)
}

diagnosticos76 <- executar_etapa76()