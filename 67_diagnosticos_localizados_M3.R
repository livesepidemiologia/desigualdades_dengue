# ============================================================
# 67 — Diagnósticos localizados dos modelos M3
# Brasil, 2022–2025
#
# Reutiliza modelos e simulações da etapa 66.
# Não modifica bases, modelos ou classificações.
# ============================================================

executar_etapa67 <- function() {
  
  pacotes <- c("dplyr", "tibble", "glmmTMB", "DHARMa")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0) {
    stop(
      "Instale os pacotes antes de continuar: ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  pasta64 <- "resultados/modelos/etapa64"
  pasta66 <- "resultados/modelos/etapa66"
  pasta67 <- "resultados/modelos/etapa67"
  pasta_tabelas <- "resultados/tabelas"
  
  dir.create(pasta67, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_tabelas, recursive = TRUE, showWarnings = FALSE)
  
  ler <- function(caminho) {
    if (!file.exists(caminho)) {
      stop("Arquivo não encontrado: ", caminho)
    }
    readRDS(caminho)
  }
  
  exibir <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  correlacao <- function(x, y) {
    ok <- is.finite(x) & is.finite(y)
    
    if (sum(ok) < 3L ||
        stats::sd(x[ok]) == 0 ||
        stats::sd(y[ok]) == 0) {
      return(NA_real_)
    }
    
    stats::cor(x[ok], y[ok], method = "spearman")
  }
  
  message("1/4 — Conferindo a base e os arquivos...")
  
  base <- as.data.frame(
    ler(file.path(pasta64, "br_64_base_modelos.rds"))
  )
  
  obrigatorias <- c(
    "codigo_ibge", "ano", "populacao",
    "casos_atual", "casos_restrito",
    "renda", "regiao", "ano_fator",
    "municipio", "log_populacao"
  )
  
  if (!all(obrigatorias %in% names(base))) {
    stop("A base não contém todas as colunas esperadas.")
  }
  
  if (anyNA(base[obrigatorias]) ||
      anyDuplicated(base[c("codigo_ibge", "ano")]) > 0L ||
      nrow(base) != 22280L) {
    stop("Ausências, duplicações ou número inesperado de linhas.")
  }
  
  if (any(!is.finite(base$populacao) | base$populacao <= 0)) {
    stop("População inválida.")
  }
  
  base$porte_populacional <- cut(
    base$populacao,
    breaks = c(-Inf, 20000, 50000, 100000, 500000, Inf),
    labels = c(
      "Até 20 mil",
      ">20 a 50 mil",
      ">50 a 100 mil",
      ">100 a 500 mil",
      ">500 mil"
    ),
    right = TRUE
  )
  
  versoes <- data.frame(
    pacote = pacotes,
    versao = vapply(
      pacotes,
      function(p) as.character(utils::packageVersion(p)),
      character(1)
    )
  )
  
  # Estes argumentos descrevem a versão atualmente instalada.
  # Não comprovam a configuração histórica das simulações salvas.
  assinatura_simulacao <- capture.output(
    print(formals(DHARMa::simulateResiduals))
  )
  
  resultados <- list()
  configuracoes <- list()
  
  for (definicao in c("atual", "restrito")) {
    
    nome <- paste0(definicao, "_M3")
    
    message("2/4 — Examinando ", nome, "...")
    
    caminho_modelo <- file.path(
      pasta66,
      paste0("br_66_modelo_", nome, ".rds")
    )
    
    caminho_simulacao <- file.path(
      pasta66,
      paste0("br_66_simulacoes_", nome, ".rds")
    )
    
    modelo <- ler(caminho_modelo)
    simulacao <- ler(caminho_simulacao)
    
    if (!inherits(modelo, "glmmTMB") ||
        !inherits(simulacao, "DHARMa")) {
      stop("Classe inesperada de modelo ou simulação: ", nome)
    }
    
    mf <- stats::model.frame(modelo)
    observado <- as.numeric(stats::model.response(mf))
    
    esperado_base <- if (definicao == "atual") {
      base$casos_atual
    } else {
      base$casos_restrito
    }
    
    if (!isTRUE(all.equal(
      observado,
      as.numeric(esperado_base),
      check.attributes = FALSE
    ))) {
      stop("Resposta do modelo não coincide com a base: ", nome)
    }
    
    for (campo in c("renda", "regiao", "ano_fator", "municipio")) {
      if (!identical(
        as.character(mf[[campo]]),
        as.character(base[[campo]])
      )) {
        stop("Ordem incompatível no campo ", campo, ": ", nome)
      }
    }
    
    if (!isTRUE(all.equal(
      as.numeric(stats::model.offset(mf)),
      as.numeric(base$log_populacao),
      check.attributes = FALSE
    ))) {
      stop("Offset incompatível: ", nome)
    }
    
    if (!isTRUE(all.equal(
      as.numeric(simulacao$observedResponse),
      observado,
      check.attributes = FALSE
    ))) {
      stop("Simulação e resposta observada incompatíveis: ", nome)
    }
    
    S <- as.matrix(simulacao$simulatedResponse)
    residuos <- as.numeric(simulacao$scaledResiduals)
    
    if (nrow(S) != nrow(base) ||
        ncol(S) < 100L ||
        length(residuos) != nrow(base) ||
        any(!is.finite(S)) ||
        any(S < 0) ||
        any(!is.finite(residuos))) {
      stop("Simulações ou resíduos inválidos: ", nome)
    }
    
    # Resume cada estatística frente à distribuição simulada.
    resumir_estatistica <- function(obs, valores) {
      
      limites <- stats::quantile(
        valores,
        probs = c(0.025, 0.975),
        names = FALSE
      )
      
      media <- mean(valores)
      
      data.frame(
        observado = obs,
        simulado_medio = media,
        simulado_p025 = limites[1],
        simulado_p975 = limites[2],
        razao_observado_simulado = if (media > 0) {
          obs / media
        } else {
          NA_real_
        },
        posicao = if (obs < limites[1]) {
          "Abaixo do intervalo"
        } else if (obs > limites[2]) {
          "Acima do intervalo"
        } else {
          "Dentro do intervalo"
        }
      )
    }
    
    agrupar_diagnosticos <- function(campos, identificacao) {
      
      chave <- do.call(
        interaction,
        c(
          lapply(base[campos], as.character),
          list(drop = TRUE, lex.order = TRUE)
        )
      )
      
      indices <- split(seq_len(nrow(base)), chave)
      
      tabelas <- lapply(indices, function(idx) {
        
        subS <- S[idx, , drop = FALSE]
        
        sim_registros <- colSums(subS)
        sim_zeros <- colSums(subS == 0)
        
        identificadores <- base[idx[1], campos, drop = FALSE]
        
        comum <- data.frame(
          modelo = nome,
          agrupamento = identificacao,
          observacoes = length(idx),
          municipios = length(unique(base$codigo_ibge[idx])),
          populacao_total = sum(base$populacao[idx]),
          residuo_medio = mean(residuos[idx]),
          residuo_mediano = stats::median(residuos[idx]),
          percentual_residuos_abaixo_025 =
            100 * mean(residuos[idx] < 0.25),
          percentual_residuos_acima_075 =
            100 * mean(residuos[idx] > 0.75)
        )
        
        registros <- resumir_estatistica(
          sum(observado[idx]),
          sim_registros
        )
        
        zeros <- resumir_estatistica(
          sum(observado[idx] == 0),
          sim_zeros
        )
        
        dplyr::bind_rows(
          cbind(
            comum, identificadores,
            estatistica = "Registros", registros
          ),
          cbind(
            comum, identificadores,
            estatistica = "Zeros", zeros
          )
        )
      })
      
      dplyr::bind_rows(tabelas)
    }
    
    regiao_ano <- agrupar_diagnosticos(
      c("regiao", "ano"), "Região e ano"
    )
    
    renda_ano <- agrupar_diagnosticos(
      c("renda", "ano"), "Renda e ano"
    )
    
    porte_ano <- agrupar_diagnosticos(
      c("porte_populacional", "ano"), "Porte populacional e ano"
    )
    
    # Associação residual entre anos consecutivos.
    # Resultado descritivo: não é teste formal de autocorrelação.
    dados_residuos <- data.frame(
      codigo_ibge = as.character(base$codigo_ibge),
      ano = as.integer(as.character(base$ano)),
      regiao = as.character(base$regiao),
      residuo = residuos
    )
    
    anterior <- dados_residuos
    anterior$ano_anterior <- anterior$ano
    anterior$ano <- anterior$ano + 1L
    
    names(anterior)[names(anterior) == "residuo"] <-
      "residuo_anterior"
    
    pares <- merge(
      dados_residuos,
      anterior[c(
        "codigo_ibge", "ano", "ano_anterior", "residuo_anterior"
      )],
      by = c("codigo_ibge", "ano"),
      all = FALSE,
      sort = FALSE
    )
    
    pares$transicao <- paste0(
      pares$ano_anterior, "–", pares$ano
    )
    
    resumir_temporal <- function(d, local) {
      data.frame(
        modelo = nome,
        local = local,
        transicao = unique(d$transicao),
        pares_municipais = nrow(d),
        correlacao_spearman = correlacao(
          d$residuo_anterior, d$residuo
        )
      )
    }
    
    temporal_brasil <- dplyr::bind_rows(
      lapply(
        split(pares, pares$transicao),
        resumir_temporal,
        local = "Brasil"
      )
    )
    
    temporal_regional <- dplyr::bind_rows(
      lapply(
        split(
          pares,
          interaction(pares$regiao, pares$transicao, drop = TRUE)
        ),
        function(d) resumir_temporal(d, unique(d$regiao))
      )
    )
    
    configuracoes[[nome]] <- list(
      modelo = nome,
      arquivo_modelo = caminho_modelo,
      md5_modelo = unname(tools::md5sum(caminho_modelo)),
      arquivo_simulacao = caminho_simulacao,
      numero_simulacoes = ncol(S),
      formula_condicional = paste(
        deparse(stats::formula(modelo, component = "cond")),
        collapse = " "
      ),
      formula_dispersao = paste(
        deparse(stats::formula(modelo, component = "disp")),
        collapse = " "
      ),
      chamada_modelo = capture.output(print(modelo$call)),
      chamada_simulacao = if (!is.null(simulacao$call)) {
        capture.output(print(simulacao$call))
      } else {
        "Chamada não armazenada no objeto."
      },
      observacao = paste(
        "Não inferir a configuração condicional dos efeitos",
        "aleatórios apenas pelas versões atualmente instaladas.",
        "Consultar também o script e a sessão da etapa 66."
      )
    )
    
    resultados[[nome]] <- list(
      regiao_ano = regiao_ano,
      renda_ano = renda_ano,
      porte_ano = porte_ano,
      temporal = dplyr::bind_rows(
        temporal_brasil, temporal_regional
      )
    )
    
    rm(S, simulacao, modelo)
    invisible(gc())
  }
  
  message("3/4 — Salvando e conferindo os resultados...")
  
  reunir <- function(componente) {
    dplyr::bind_rows(
      lapply(resultados, function(x) x[[componente]])
    )
  }
  
  regiao_ano <- reunir("regiao_ano")
  renda_ano <- reunir("renda_ano")
  porte_ano <- reunir("porte_ano")
  temporal <- reunir("temporal")
  
  todos <- dplyr::bind_rows(
    regiao_ano, renda_ano, porte_ano
  )
  
  resumo <- todos |>
    dplyr::group_by(modelo, agrupamento, estatistica) |>
    dplyr::summarise(
      grupos = dplyr::n(),
      abaixo = sum(posicao == "Abaixo do intervalo"),
      dentro = sum(posicao == "Dentro do intervalo"),
      acima = sum(posicao == "Acima do intervalo"),
      .groups = "drop"
    )
  
  notas <- c(
    "Nenhum novo modelo foi ajustado.",
    "Nenhuma observação foi excluída ou reclassificada.",
    "As simulações existentes da etapa 66 foram reutilizadas.",
    paste(
      "Intervalos de 95% são quantis das estatísticas simuladas",
      "nos parâmetros ajustados; não incorporam toda a",
      "incerteza da estimação dos parâmetros."
    ),
    paste(
      "As comparações por grupos são exploratórias.",
      "Grupos fora dos intervalos não constituem, isoladamente,",
      "evidência confirmatória após múltiplas comparações."
    ),
    paste(
      "Correlação residual entre anos é descritiva.",
      "Não substituir por um teste temporal único com anos",
      "repetidos de municípios diferentes."
    ),
    paste(
      "Com quatro anos por município, há informação limitada",
      "para caracterizar estruturas temporais complexas."
    ),
    paste(
      "Versões atuais não comprovam as versões nem o tratamento",
      "dos efeitos aleatórios usados ao criar simulações antigas."
    )
  )
  
  resultado <- list(
    resumo = resumo,
    regiao_ano = regiao_ano,
    renda_ano = renda_ano,
    porte_ano = porte_ano,
    temporal = temporal,
    configuracoes = configuracoes,
    versoes_atuais = versoes,
    argumentos_simulateResiduals_atuais = assinatura_simulacao,
    notas = notas
  )
  
  arquivo_saida <- file.path(
    pasta67, "br_67_diagnosticos_localizados_M3.rds"
  )
  
  saveRDS(resultado, arquivo_saida)
  
  if (!identical(resultado, readRDS(arquivo_saida))) {
    stop("Falha na conferência do arquivo salvo.")
  }
  
  tabelas <- list(
    resumo = resumo,
    regiao_ano = regiao_ano,
    renda_ano = renda_ano,
    porte_ano = porte_ano,
    temporal = temporal
  )
  
  for (nome_tabela in names(tabelas)) {
    utils::write.csv2(
      tabelas[[nome_tabela]],
      file.path(
        pasta_tabelas,
        paste0("br_67_", nome_tabela, ".csv")
      ),
      row.names = FALSE,
      fileEncoding = "UTF-8"
    )
  }
  
  writeLines(
    capture.output(utils::sessionInfo()),
    file.path(pasta67, "br_67_sessao.txt")
  )
  
  writeLines(
    c(
      notas,
      "",
      capture.output(str(configuracoes)),
      "",
      assinatura_simulacao
    ),
    file.path(pasta67, "br_67_configuracao_e_notas.txt")
  )
  
  message("4/4 — Exibindo os resultados...")
  
  cat("\nVERSÕES ATUALMENTE INSTALADAS\n")
  exibir(versoes)
  
  cat("\nRESUMO DAS COMPARAÇÕES COM AS SIMULAÇÕES\n")
  exibir(resumo)
  
  cat("\nZEROS POR REGIÃO E ANO\n")
  exibir(
    regiao_ano |>
      dplyr::filter(estatistica == "Zeros") |>
      dplyr::select(
        modelo, regiao, ano,
        observado, simulado_medio,
        simulado_p025, simulado_p975,
        razao_observado_simulado, posicao
      ) |>
      dplyr::arrange(modelo, regiao, ano)
  )
  
  cat("\nREGISTROS POR RENDA E ANO\n")
  exibir(
    renda_ano |>
      dplyr::filter(estatistica == "Registros") |>
      dplyr::select(
        modelo, renda, ano,
        observado, simulado_medio,
        razao_observado_simulado, posicao,
        residuo_medio
      ) |>
      dplyr::arrange(modelo, renda, ano)
  )
  
  cat("\nASSOCIAÇÃO RESIDUAL ENTRE ANOS — DESCRITIVA\n")
  exibir(
    temporal |>
      dplyr::arrange(modelo, local, transicao)
  )
  
  message(
    "\nEtapa 67 concluída.",
    "\nDiagnósticos localizados salvos e relidos.",
    "\nModelos e base municipal preservados.",
    "\nNenhum modelo foi declarado final."
  )
  
  invisible(resultado)
}

diagnosticos67 <- executar_etapa67()