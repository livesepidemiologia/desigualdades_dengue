# ============================================================
# 75 — Renda contínua: ajustes e diagnósticos
# VERSÃO COMPLETA CORRIGIDA
#
# Entrada: preparação da etapa 74.
# Recupera modelos salvos somente após conferir compatibilidade.
# Não altera a base original.
# ============================================================

executar_etapa75 <- function(
    projeto = path.expand("~/desigualdades_dengue")) {
  
  pacotes <- c("glmmTMB", "DHARMa", "dplyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes)) {
    stop("Instale: ", paste(faltantes, collapse = ", "))
  }
  
  suppressPackageStartupMessages(
    library("glmmTMB", character.only = TRUE)
  )
  
  if (!"simulateREs" %in%
      names(formals(DHARMa::simulateResiduals))) {
    stop("A versão do DHARMa não oferece simulateREs explicitamente.")
  }
  
  arquivo_entrada <- file.path(
    projeto, "resultados", "modelos", "etapa74",
    "br_74_preparacao_renda_continua.rds"
  )
  
  pasta_saida <- file.path(
    projeto, "resultados", "modelos", "etapa75"
  )
  
  if (!file.exists(arquivo_entrada)) {
    stop("Preparação da etapa 74 não encontrada: ", arquivo_entrada)
  }
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  
  hash_antes <- unname(tools::md5sum(arquivo_entrada))
  
  versoes <- vapply(
    pacotes,
    function(p) as.character(utils::packageVersion(p)),
    character(1)
  )
  
  message("1/4 — Conferindo a preparação...")
  
  preparacao <- readRDS(arquivo_entrada)
  base <- preparacao$base
  
  campos <- c(
    "municipio", "ano", "ano_fator", "regiao", "renda",
    "populacao", "log_populacao", "renda_log2_c",
    "renda_continua_2022", "pop_s1", "pop_s2", "pop_s3",
    "casos_atual", "casos_restrito"
  )
  
  if (!is.data.frame(base) ||
      !all(campos %in% names(base)) ||
      nrow(base) != 22280L ||
      anyNA(base[, campos])) {
    stop("Base incompatível com a preparação esperada.")
  }
  
  codigos <- as.character(base$municipio)
  anos <- as.character(base$ano)
  
  if (length(unique(codigos)) != 5570L ||
      any(table(codigos) != 4L) ||
      anyDuplicated(data.frame(municipio = codigos, ano = anos)) ||
      !setequal(unique(anos), as.character(2022:2025)) ||
      !identical(anos, as.character(base$ano_fator))) {
    stop("Inconsistência no painel municipal.")
  }
  
  campos_numericos <- c(
    "populacao", "log_populacao", "renda_log2_c",
    "renda_continua_2022", "pop_s1", "pop_s2", "pop_s3",
    "casos_atual", "casos_restrito"
  )
  
  for (campo in campos_numericos) {
    if (!is.numeric(base[[campo]]) ||
        any(!is.finite(base[[campo]]))) {
      stop("Campo numérico inválido: ", campo)
    }
  }
  
  igual <- function(a, b) {
    isTRUE(all.equal(a, b, check.attributes = FALSE))
  }
  
  if (any(base$populacao <= 0) ||
      any(base$renda_continua_2022 <= 0) ||
      any(base$casos_atual < 0) ||
      any(base$casos_restrito < 0) ||
      any(base$casos_restrito > base$casos_atual) ||
      !igual(base$log_populacao, log(base$populacao))) {
    stop("Inconsistência nas contagens, população, renda ou offset.")
  }
  
  for (campo in c("casos_atual", "casos_restrito")) {
    if (any(abs(base[[campo]] - round(base[[campo]])) > 1e-8)) {
      stop("Contagem não inteira: ", campo)
    }
  }
  
  if (!identical(preparacao$familia, "nbinom2") ||
      !identical(preparacao$ligacao, "log") ||
      !identical(preparacao$ziformula, "~0") ||
      !identical(preparacao$REML, FALSE) ||
      !setequal(names(preparacao$formulas_modelos),
                c("atual", "restrito"))) {
    stop("Especificação diferente da planejada.")
  }
  
  formula_fixa <- stats::as.formula(
    preparacao$formula_fixa_texto
  )
  
  formula_disp <- stats::as.formula(
    preparacao$formula_dispersao_texto
  )
  
  X <- stats::model.matrix(formula_fixa, data = base)
  Z <- stats::model.matrix(formula_disp, data = base)
  
  if (qr(X)$rank != ncol(X) || qr(Z)$rank != ncol(Z)) {
    stop("Matriz sem posto completo.")
  }
  
  # Compara a estrutura da fórmula sem depender do ambiente.
  mesma_formula <- function(a, b) {
    identical(
      paste(deparse(a, width.cutoff = 500L), collapse = ""),
      paste(deparse(b, width.cutoff = 500L), collapse = "")
    )
  }
  
  conferir_modelo <- function(modelo, resposta, formula_esperada) {
    
    if (!inherits(modelo, "glmmTMB")) {
      stop(
        "Objeto salvo não é glmmTMB. Classe: ",
        paste(class(modelo), collapse = ", ")
      )
    }
    
    if (!mesma_formula(
      stats::formula(modelo, component = "cond"),
      formula_esperada
    ) ||
    !mesma_formula(
      stats::formula(modelo, component = "disp"),
      formula_disp
    ) ||
    !mesma_formula(
      stats::formula(modelo, component = "zi"),
      ~0
    )) {
      stop("As fórmulas do modelo diferem da preparação.")
    }
    
    familia <- stats::family(modelo)
    
    if (familia$family != "nbinom2" || familia$link != "log") {
      stop("Família ou ligação diferente da especificada.")
    }
    
    mf <- stats::model.frame(modelo)
    
    if (nrow(mf) != nrow(base) ||
        !igual(as.numeric(stats::model.response(mf)),
               as.numeric(base[[resposta]])) ||
        !identical(as.character(mf$municipio), codigos) ||
        !identical(as.character(mf$ano_fator), anos) ||
        !igual(as.numeric(stats::model.offset(mf)),
               as.numeric(base$log_populacao))) {
      stop("Modelo e base não estão alinhados.")
    }
    
    for (campo in c(
      "regiao", "renda_log2_c", "pop_s1", "pop_s2", "pop_s3"
    )) {
      if (!campo %in% names(mf) ||
          !igual(mf[[campo]], base[[campo]])) {
        stop("Variável do modelo diferente da base: ", campo)
      }
    }
    
    Xm <- stats::model.matrix(modelo, component = "cond")
    Zm <- stats::model.matrix(modelo, component = "disp")
    
    if (!identical(colnames(Xm), colnames(X)) ||
        !igual(unname(Xm), unname(X)) ||
        !identical(colnames(Zm), colnames(Z)) ||
        !igual(unname(Zm), unname(Z))) {
      stop("Matrizes do modelo diferentes das planejadas.")
    }
    
    nrow(mf)
  }
  
  porte <- cut(
    base$populacao,
    breaks = c(0, 20000, 50000, 100000, 500000, Inf),
    labels = c(
      "Até 20 mil", "20–50 mil", "50–100 mil",
      "100–500 mil", "Mais de 500 mil"
    ),
    include.lowest = TRUE
  )
  
  grupos <- list(
    regiao_ano = paste(base$regiao, anos, sep = " | "),
    renda_ano = paste(base$renda, anos, sep = " | "),
    porte_ano = paste(porte, anos, sep = " | ")
  )
  
  avaliar_grupos <- function(y, sim, identificador, nome, agrupamento) {
    
    indices <- split(seq_along(y), identificador)
    
    dplyr::bind_rows(lapply(names(indices), function(grupo) {
      
      idx <- indices[[grupo]]
      matriz <- sim[idx, , drop = FALSE]
      
      medidas <- list(
        Registros = list(
          observado = sum(y[idx]),
          simulados = colSums(matriz)
        ),
        Zeros = list(
          observado = sum(y[idx] == 0),
          simulados = colSums(matriz == 0)
        )
      )
      
      dplyr::bind_rows(lapply(names(medidas), function(tipo) {
        
        m <- medidas[[tipo]]
        limites <- stats::quantile(
          m$simulados, c(0.025, 0.975), names = FALSE
        )
        
        media <- mean(m$simulados)
        
        tibble::tibble(
          modelo = nome,
          agrupamento = agrupamento,
          grupo = grupo,
          estatistica = tipo,
          municipios_ano = length(idx),
          observado = m$observado,
          simulado_medio = media,
          limite_inferior = limites[1],
          limite_superior = limites[2],
          erro_absoluto = abs(media - m$observado),
          posicao = if (m$observado < limites[1]) {
            "Abaixo"
          } else if (m$observado > limites[2]) {
            "Acima"
          } else {
            "Dentro"
          }
        )
      }))
    }))
  }
  
  salvar_graficos <- function(simulacao, caminho) {
    
    grDevices::pdf(caminho, width = 9, height = 7)
    on.exit(grDevices::dev.off(), add = TRUE)
    
    DHARMa::plotResiduals(
      simulacao, form = base$renda_log2_c, quantreg = FALSE
    )
    
    DHARMa::plotResiduals(
      simulacao, form = base$log_populacao, quantreg = FALSE
    )
    
    DHARMa::plotResiduals(simulacao, form = base$regiao)
    DHARMa::plotResiduals(simulacao, form = base$ano_fator)
  }
  
  resumos <- list()
  diagnosticos <- list()
  calibracoes <- list()
  avisos <- list()
  
  definicoes <- c("atual", "restrito")
  respostas <- c(atual = "casos_atual", restrito = "casos_restrito")
  
  message("2/4 — Recuperando ou ajustando os modelos...")
  
  for (i in seq_along(definicoes)) {
    
    definicao <- definicoes[i]
    nome <- paste0(definicao, "_RC1")
    resposta <- respostas[[definicao]]
    
    formula_modelo <- stats::as.formula(
      preparacao$formulas_modelos[[definicao]]
    )
    
    arquivo_modelo <- file.path(
      pasta_saida, paste0("br_75_modelo_", nome, ".rds")
    )
    
    arquivo_avisos <- file.path(
      pasta_saida, paste0("br_75_avisos_ajuste_", nome, ".rds")
    )
    
    avisos_ajuste <- character()
    recuperado <- file.exists(arquivo_modelo)
    
    if (recuperado) {
      
      message(i, "/2 — Recuperando ", nome, "...")
      
      modelo <- readRDS(arquivo_modelo)
      
      if (file.exists(arquivo_avisos)) {
        avisos_ajuste <- readRDS(arquivo_avisos)
      } else {
        avisos_ajuste <- paste(
          "Modelo recuperado.",
          "Avisos da execução original não disponíveis."
        )
      }
      
    } else {
      
      message(i, "/2 — Ajustando ", nome, "...")
      
      modelo <- withCallingHandlers(
        glmmTMB::glmmTMB(
          formula = formula_modelo,
          data = base,
          family = glmmTMB::nbinom2(link = "log"),
          dispformula = formula_disp,
          ziformula = ~0,
          REML = FALSE,
          na.action = stats::na.fail
        ),
        warning = function(w) {
          avisos_ajuste <<- c(
            avisos_ajuste, conditionMessage(w)
          )
        }
      )
      
      if (!inherits(modelo, "glmmTMB")) {
        stop("O ajuste não retornou um objeto glmmTMB: ", nome)
      }
      
      saveRDS(modelo, arquivo_modelo)
      saveRDS(unique(avisos_ajuste), arquivo_avisos)
    }
    
    # Sem chamada direta a nobs().
    n_observacoes <- conferir_modelo(
      modelo, resposta, formula_modelo
    )
    
    convergencia <- modelo$fit$convergence
    hessiana <- isTRUE(modelo$sdr$pdHess)
    apto <- isTRUE(convergencia == 0) && hessiana
    
    # Falha em critérios de informação é registrada explicitamente.
    criterios <- tryCatch({
      
      ll <- stats::logLik(modelo)
      k <- as.numeric(attr(ll, "df"))
      valor_ll <- as.numeric(ll)
      
      if (length(k) != 1L || !is.finite(k) ||
          length(valor_ll) != 1L || !is.finite(valor_ll)) {
        stop("Log-verossimilhança ou número de parâmetros inválido.")
      }
      
      list(
        parametros = k,
        AIC = -2 * valor_ll + 2 * k,
        BIC = -2 * valor_ll + log(n_observacoes) * k,
        erro = ""
      )
      
    }, error = function(e) {
      list(
        parametros = NA_real_,
        AIC = NA_real_,
        BIC = NA_real_,
        erro = conditionMessage(e)
      )
    })
    
    resumos[[nome]] <- tibble::tibble(
      modelo = nome,
      recuperado = recuperado,
      observacoes = n_observacoes,
      convergencia = convergencia,
      hessiana_positiva = hessiana,
      apto_diagnosticos = apto,
      parametros = criterios$parametros,
      AIC = criterios$AIC,
      BIC = criterios$BIC,
      erro_criterios = criterios$erro
    )
    
    avisos[[nome]] <- list(
      ajuste = unique(avisos_ajuste),
      diagnosticos = character(),
      graficos = character()
    )
    
    if (!apto) {
      
      diagnosticos[[nome]] <- tibble::tibble(
        modelo = nome,
        situacao = "Não calculado: convergência ou Hessiana inadequada"
      )
      
    } else {
      
      message("   Gerando 500 simulações condicionais: ", nome)
      
      avisos_diag <- character()
      y <- base[[resposta]]
      
      diagnostico <- tryCatch(
        withCallingHandlers({
          
          simulacao <- DHARMa::simulateResiduals(
            fittedModel = modelo,
            n = 500,
            simulateREs = "conditional",
            refit = FALSE,
            method = "PIT",
            seed = 7500L + i,
            plot = FALSE
          )
          
          sim <- as.matrix(simulacao$simulatedResponse)
          
          if (nrow(sim) != length(y) ||
              ncol(sim) != 500L ||
              any(!is.finite(sim)) ||
              !igual(
                as.numeric(simulacao$observedResponse),
                as.numeric(y)
              )) {
            stop("Simulações incompatíveis com a resposta observada.")
          }
          
          saveRDS(
            list(
              configuracao = list(
                n = 500L,
                simulateREs = "conditional",
                refit = FALSE,
                method = "PIT",
                seed = 7500L + i,
                versoes = versoes
              ),
              simulacao = simulacao
            ),
            file.path(
              pasta_saida,
              paste0("br_75_simulacoes_", nome, ".rds")
            )
          )
          
          tu <- DHARMa::testUniformity(simulacao, plot = FALSE)
          td <- DHARMa::testDispersion(simulacao, plot = FALSE)
          tz <- DHARMa::testZeroInflation(simulacao, plot = FALSE)
          
          saveRDS(
            list(uniformidade = tu, dispersao = td, zeros = tz),
            file.path(
              pasta_saida, paste0("br_75_testes_", nome, ".rds")
            )
          )
          
          media_zeros <- mean(colSums(sim == 0))
          
          tabela_diag <- tibble::tibble(
            modelo = nome,
            zeros_observados = sum(y == 0),
            zeros_simulados_media = media_zeros,
            razao_zeros = if (media_zeros > 0) {
              sum(y == 0) / media_zeros
            } else {
              NA_real_
            },
            estatistica_dispersao = as.numeric(td$statistic),
            p_uniformidade = tu$p.value,
            p_dispersao = td$p.value,
            p_zeros = tz$p.value,
            situacao = "Calculado"
          )
          
          tabela_grupos <- dplyr::bind_rows(
            lapply(names(grupos), function(g) {
              avaliar_grupos(y, sim, grupos[[g]], nome, g)
            })
          )
          
          avisos_graficos <- character()
          
          erro_grafico <- tryCatch(
            withCallingHandlers({
              
              salvar_graficos(
                simulacao,
                file.path(
                  pasta_saida,
                  paste0("br_75_residuos_", nome, ".pdf")
                )
              )
              
              NULL
              
            }, warning = function(w) {
              avisos_graficos <<- c(
                avisos_graficos, conditionMessage(w)
              )
            }),
            error = function(e) conditionMessage(e)
          )
          
          list(
            resumo = tabela_diag,
            grupos = tabela_grupos,
            graficos = unique(c(avisos_graficos, erro_grafico))
          )
          
        }, warning = function(w) {
          avisos_diag <<- c(
            avisos_diag, conditionMessage(w)
          )
        }),
        error = function(e) list(erro = conditionMessage(e))
      )
      
      avisos[[nome]]$diagnosticos <- unique(avisos_diag)
      
      if (!is.null(diagnostico$erro)) {
        
        diagnosticos[[nome]] <- tibble::tibble(
          modelo = nome,
          situacao = paste("Falha:", diagnostico$erro)
        )
        
        warning("Diagnóstico incompleto: ", nome, " — ",
                diagnostico$erro)
        
      } else {
        
        diagnosticos[[nome]] <- diagnostico$resumo
        calibracoes[[nome]] <- diagnostico$grupos
        avisos[[nome]]$graficos <- diagnostico$graficos
      }
    }
    
    saveRDS(
      list(
        resumos = resumos,
        diagnosticos = diagnosticos,
        calibracoes = calibracoes,
        avisos = avisos
      ),
      file.path(pasta_saida, "br_75_checkpoint.rds")
    )
    
    rm(modelo)
    invisible(gc())
  }
  
  message("3/4 — Consolidando e conferindo os resultados...")
  
  resumo <- dplyr::bind_rows(resumos)
  diagnosticos_final <- dplyr::bind_rows(diagnosticos)
  grupos_final <- dplyr::bind_rows(calibracoes)
  resumo_grupos <- tibble::tibble()
  
  if (nrow(grupos_final) > 0L) {
    
    resumo_grupos <- grupos_final |>
      dplyr::group_by(modelo, agrupamento, estatistica) |>
      dplyr::summarise(
        grupos = dplyr::n(),
        abaixo = sum(posicao == "Abaixo"),
        dentro = sum(posicao == "Dentro"),
        acima = sum(posicao == "Acima"),
        observado_total = sum(observado),
        erro_absoluto_total = sum(erro_absoluto),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        erro_absoluto_percentual = dplyr::if_else(
          observado_total > 0,
          100 * erro_absoluto_total / observado_total,
          NA_real_
        )
      )
  }
  
  if (!identical(
    hash_antes, unname(tools::md5sum(arquivo_entrada))
  )) {
    stop("Arquivo de entrada alterado durante a execução.")
  }
  
  notas <- c(
    "Contagem de observações obtida diretamente do model.frame.",
    "Modelos recuperados conferidos contra a base e especificação.",
    "Nenhum modelo declarado final.",
    "Não comparar AIC/BIC entre numeradores diferentes.",
    "Simulações condicionais aos efeitos aleatórios estimados.",
    "Limites dos grupos: percentis 2,5 e 97,5 dos totais simulados.",
    "Esses limites não incorporam toda a incerteza dos parâmetros.",
    "Calibração na amostra de ajuste; não é validação externa.",
    "Erro absoluto percentual calculado sobre totais agrupados.",
    "Valor p exibido como zero não é probabilidade literalmente zero.",
    "Convergência não comprova adequação estatística.",
    "Dependência espacial e temporal não avaliada nesta etapa.",
    "Falhas de diagnóstico ou de gráficos são registradas.",
    "Nenhuma contagem observada foi substituída por simulação."
  )
  
  resultado <- list(
    resumo = resumo,
    diagnosticos = diagnosticos_final,
    calibracao_grupos = grupos_final,
    resumo_grupos = resumo_grupos,
    avisos = avisos,
    notas = notas,
    versoes = versoes,
    hash_entrada = hash_antes,
    formulas = preparacao$formulas_modelos
  )
  
  arquivo_resultado <- file.path(
    pasta_saida, "br_75_resultados_renda_continua.rds"
  )
  
  saveRDS(resultado, arquivo_resultado)
  
  if (!identical(resultado, readRDS(arquivo_resultado))) {
    stop("Falha na releitura do resultado consolidado.")
  }
  
  tabelas <- list(
    resumo = resumo,
    diagnosticos = diagnosticos_final,
    calibracao_grupos = grupos_final,
    resumo_grupos = resumo_grupos
  )
  
  for (nome in names(tabelas)) {
    
    if (ncol(tabelas[[nome]]) == 0L) next
    
    caminho <- file.path(
      pasta_saida, paste0("br_75_", nome, ".csv")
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
      check.names = FALSE,
      fileEncoding = "UTF-8",
      na.strings = ""
    )
    
    if (nrow(relida) != nrow(tabelas[[nome]]) ||
        !identical(names(relida), names(tabelas[[nome]]))) {
      stop("Falha na estrutura do CSV: ", caminho)
    }
  }
  
  writeLines(
    notas,
    file.path(pasta_saida, "br_75_notas.txt"),
    useBytes = TRUE
  )
  
  capture.output(
    sessionInfo(),
    file = file.path(pasta_saida, "br_75_sessionInfo.txt")
  )
  
  message("4/4 — Exibindo os resultados...")
  
  cat("\nCONVERGÊNCIA E CRITÉRIOS DE AJUSTE\n")
  print(resumo, n = Inf, width = Inf)
  
  cat("\nDIAGNÓSTICOS CONDICIONAIS\n")
  print(diagnosticos_final, n = Inf, width = Inf)
  
  cat("\nCALIBRAÇÃO POR GRUPOS\n")
  print(resumo_grupos, n = Inf, width = Inf)
  
  cat("\nAVISOS\n")
  print(avisos)
  
  message(
    "\nEtapa 75 encerrada.",
    "\nResultados disponíveis salvos e RDS relido.",
    "\nEstrutura dos CSVs conferida.",
    "\nArquivo de entrada preservado.",
    "\nConfira eventuais falhas e avisos nas tabelas.",
    "\nNenhum modelo declarado final."
  )
  
  invisible(resultado)
}

resultados75 <- executar_etapa75()