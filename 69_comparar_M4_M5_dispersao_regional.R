# ============================================================
# 69 — Comparar M4 e M5
# Única mudança planejada:
# dispersão ~ ano_fator  ->  ~ ano_fator + regiao
#
# Dados observados preservados.
# Simulações usadas exclusivamente para diagnóstico.
# ============================================================

executar_etapa69 <- function() {
  
  pacotes <- c("glmmTMB", "DHARMa", "dplyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes)) {
    stop("Instale: ", paste(faltantes, collapse = ", "))
  }
  
  if (!"simulateREs" %in%
      names(formals(DHARMa::simulateResiduals))) {
    stop("DHARMa sem suporte explícito a simulateREs.")
  }
  
  p64 <- "resultados/modelos/etapa64"
  p68 <- "resultados/modelos/etapa68"
  p69 <- "resultados/modelos/etapa69"
  pt <- "resultados/tabelas"
  
  dir.create(p69, recursive = TRUE, showWarnings = FALSE)
  dir.create(pt, recursive = TRUE, showWarnings = FALSE)
  
  ler <- function(p) {
    if (!file.exists(p)) stop("Arquivo ausente: ", p)
    readRDS(p)
  }
  
  exibir <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  iguais <- function(x, y) {
    isTRUE(all.equal(x, y, check.attributes = FALSE))
  }
  
  arquivos_entrada <- c(
    file.path(p64, "br_64_base_modelos.rds"),
    file.path(p68, "br_68_especificacao_spline.rds"),
    file.path(p68, "br_68_modelo_atual_M4.rds"),
    file.path(p68, "br_68_modelo_restrito_M4.rds")
  )
  
  if (!all(file.exists(arquivos_entrada))) {
    stop(
      "Arquivos ausentes: ",
      paste(
        arquivos_entrada[!file.exists(arquivos_entrada)],
        collapse = "; "
      )
    )
  }
  
  hashes_antes <- tools::md5sum(arquivos_entrada)
  
  versoes <- vapply(
    pacotes,
    function(p) as.character(utils::packageVersion(p)),
    character(1)
  )
  
  message("1/4 — Conferindo dados e reconstruindo a spline salva...")
  
  original <- ler(arquivos_entrada[1])
  base <- as.data.frame(original)
  esp <- ler(arquivos_entrada[2])
  
  campos <- c(
    "codigo_ibge", "ano", "populacao",
    "casos_atual", "casos_restrito",
    "renda", "regiao", "ano_fator",
    "municipio", "log_populacao"
  )
  
  if (!all(campos %in% names(base))) {
    stop("Colunas obrigatórias ausentes.")
  }
  
  if (nrow(base) != 22280L ||
      anyNA(base[campos]) ||
      anyDuplicated(base[c("codigo_ibge", "ano")]) > 0L ||
      length(unique(base$codigo_ibge)) != 5570L) {
    stop("Estrutura municipal incompatível.")
  }
  
  if (!setequal(as.character(base$ano), as.character(2022:2025)) ||
      any(table(base$codigo_ibge) != 4L)) {
    stop("Painel diferente de quatro anos por município.")
  }
  
  if (!identical(
    as.character(base$codigo_ibge),
    as.character(base$municipio)
  ) || !identical(
    as.character(base$ano),
    as.character(base$ano_fator)
  )) {
    stop("Identificadores ou anos não correspondem aos fatores.")
  }
  
  if (any(!is.finite(base$populacao) | base$populacao <= 0) ||
      !iguais(base$log_populacao, log(base$populacao))) {
    stop("População ou offset inválidos.")
  }
  
  for (v in c("casos_atual", "casos_restrito")) {
    x <- base[[v]]
    if (any(!is.finite(x) | x < 0 | x != floor(x))) {
      stop("Contagens inválidas: ", v)
    }
  }
  
  if (any(base$casos_restrito > base$casos_atual)) {
    stop("Contagem restrita maior que a atual.")
  }
  
  Spline <- splines::ns(
    base$log_populacao,
    knots = esp$nos,
    Boundary.knots = esp$limites,
    intercept = FALSE
  )
  
  if (ncol(Spline) != 3L) {
    stop("Spline diferente da especificação da etapa 68.")
  }
  
  for (j in 1:3) {
    base[[paste0("pop_s", j)]] <- Spline[, j]
  }
  
  base$porte <- cut(
    base$populacao,
    breaks = c(-Inf, 20000, 50000, 100000, 500000, Inf),
    labels = c(
      "Até 20 mil", ">20 a 50 mil", ">50 a 100 mil",
      ">100 a 500 mil", ">500 mil"
    ),
    right = TRUE
  )
  
  conferir <- function(m, d) {
    
    mf <- stats::model.frame(m)
    
    if (!iguais(
      as.numeric(stats::model.response(mf)),
      as.numeric(d$casos)
    )) stop("Resposta observada incompatível com o modelo.")
    
    for (v in c("renda", "regiao", "ano_fator", "municipio")) {
      if (!identical(
        as.character(mf[[v]]), as.character(d[[v]])
      )) stop("Ordem incompatível: ", v)
    }
    
    for (v in c("pop_s1", "pop_s2", "pop_s3")) {
      if (!iguais(mf[[v]], d[[v]])) {
        stop("Spline incompatível: ", v)
      }
    }
    
    if (!iguais(
      as.numeric(stats::model.offset(mf)),
      as.numeric(d$log_populacao)
    )) stop("Offset incompatível.")
  }
  
  resumir_grupos <- function(sim, d, nome) {
    
    matriz <- as.matrix(sim$simulatedResponse)
    saidas <- list()
    
    agrupamentos <- list(
      porte_ano = c("porte", "ano"),
      regiao_ano = c("regiao", "ano"),
      renda_ano = c("renda", "ano")
    )
    
    for (a in names(agrupamentos)) {
      
      cols <- agrupamentos[[a]]
      
      chave <- do.call(
        interaction,
        c(lapply(d[cols], as.character), list(drop = TRUE))
      )
      
      indices <- split(seq_len(nrow(d)), chave)
      
      saidas[[a]] <- dplyr::bind_rows(lapply(indices, function(i) {
        
        z <- matriz[i, , drop = FALSE]
        
        valores <- list(
          Registros = colSums(z),
          Zeros = colSums(z == 0)
        )
        
        obs <- c(
          Registros = sum(d$casos[i]),
          Zeros = sum(d$casos[i] == 0)
        )
        
        dplyr::bind_rows(lapply(names(valores), function(e) {
          
          media <- mean(valores[[e]])
          limites <- stats::quantile(
            valores[[e]], c(0.025, 0.975), names = FALSE
          )
          observado <- unname(obs[e])
          
          cbind(
            data.frame(
              modelo = nome,
              agrupamento = a,
              estatistica = e
            ),
            d[i[1], cols, drop = FALSE],
            data.frame(
              municipios = length(i),
              observado = observado,
              simulado_medio = media,
              simulado_p025 = limites[1],
              simulado_p975 = limites[2],
              largura_intervalo = limites[2] - limites[1],
              erro_simulado_menos_observado = media - observado,
              erro_absoluto = abs(media - observado),
              razao_observado_simulado = if (media > 0) {
                observado / media
              } else NA_real_,
              posicao = if (observado < limites[1]) {
                "Abaixo"
              } else if (observado > limites[2]) {
                "Acima"
              } else "Dentro"
            )
          )
        }))
      }))
    }
    
    dplyr::bind_rows(saidas)
  }
  
  ajustes <- list()
  diagnosticos <- list()
  grupos <- list()
  avisos <- list()
  contador <- 0L
  
  message("2/4 — Comparando M4 e M5...")
  
  for (def in c("atual", "restrito")) {
    
    dados <- base
    dados$casos <- dados[[paste0("casos_", def)]]
    
    caminho_M4 <- file.path(
      p68, paste0("br_68_modelo_", def, "_M4.rds")
    )
    
    referencia <- ler(caminho_M4)
    conferir(referencia, dados)
    
    # Recupera a fórmula efetivamente usada em M4.
    formula_media <- stats::formula(
      referencia, component = "cond"
    )
    
    if (!identical(all.vars(formula_media[[2]]), "casos")) {
      stop("Resposta inesperada na fórmula de M4.")
    }
    
    formula_disp_M4 <- stats::formula(
      referencia, component = "disp"
    )
    
    if (!setequal(all.vars(formula_disp_M4), "ano_fator")) {
      stop("Dispersão de M4 diferente da especificação esperada.")
    }
    
    semente <- if (def == "atual") 6901L else 6902L
    
    for (tipo in c("M4", "M5")) {
      
      contador <- contador + 1L
      nome <- paste(def, tipo, sep = "_")
      message(contador, "/4 — ", nome)
      
      w <- character()
      
      if (tipo == "M4") {
        
        modelo <- ler(caminho_M4)
        
      } else {
        
        modelo <- withCallingHandlers(
          glmmTMB::glmmTMB(
            formula = formula_media,
            data = dados,
            family = glmmTMB::nbinom2(link = "log"),
            dispformula = ~ ano_fator + regiao,
            ziformula = ~ 0,
            REML = FALSE,
            na.action = stats::na.fail,
            control = glmmTMB::glmmTMBControl(
              optCtrl = list(iter.max = 10000, eval.max = 10000)
            )
          ),
          warning = function(x) {
            w <<- c(w, conditionMessage(x))
            invokeRestart("muffleWarning")
          }
        )
        
        saveRDS(
          modelo,
          file.path(p69, paste0("br_69_modelo_", nome, ".rds"))
        )
      }
      
      conferir(modelo, dados)
      
      # Confere a mesma matriz de efeitos fixos.
      if (!iguais(
        stats::model.matrix(modelo, component = "cond"),
        stats::model.matrix(referencia, component = "cond")
      )) stop("Matriz da média mudou entre M4 e M5.")
      
      apto <- isTRUE(modelo$fit$convergence == 0) &&
        isTRUE(modelo$sdr$pdHess) &&
        is.finite(as.numeric(stats::logLik(modelo)))
      
      ajustes[[nome]] <- data.frame(
        modelo = nome,
        definicao = def,
        convergencia = modelo$fit$convergence,
        hessiana_positiva = isTRUE(modelo$sdr$pdHess),
        apto = apto,
        observacoes = stats::nobs(modelo),
        parametros = if (apto) {
          attr(stats::logLik(modelo), "df")
        } else NA_real_,
        AIC = if (apto) stats::AIC(modelo) else NA_real_,
        BIC = if (apto) stats::BIC(modelo) else NA_real_
      )
      
      avisos[[nome]] <- unique(w)
      
      saveRDS(
        list(ajustes = ajustes, avisos = avisos),
        file.path(p69, "br_69_progresso.rds")
      )
      
      if (!apto) {
        message("Diagnósticos omitidos: ajuste não apto.")
        next
      }
      
      message("   Gerando 500 simulações condicionais...")
      
      sim <- DHARMa::simulateResiduals(
        fittedModel = modelo,
        n = 500,
        simulateREs = "conditional",
        refit = FALSE,
        method = "PIT",
        seed = semente,
        plot = FALSE
      )
      
      if (!iguais(
        as.numeric(sim$observedResponse),
        as.numeric(dados$casos)
      ) ||
      nrow(sim$simulatedResponse) != nrow(dados) ||
      any(!is.finite(sim$simulatedResponse))) {
        stop("Simulações incompatíveis: ", nome)
      }
      
      saveRDS(
        list(
          configuracao = list(
            modelo = nome,
            n = 500L,
            simulateREs = "conditional",
            refit = FALSE,
            method = "PIT",
            seed = semente,
            versoes = versoes
          ),
          simulacao = sim
        ),
        file.path(p69, paste0("br_69_simulacoes_", nome, ".rds"))
      )
      
      tu <- DHARMa::testUniformity(sim, plot = FALSE)
      td <- DHARMa::testDispersion(sim, plot = FALSE)
      tz <- DHARMa::testZeroInflation(sim, plot = FALSE)
      
      zobs <- sum(dados$casos == 0)
      zsim <- mean(colSums(sim$simulatedResponse == 0))
      
      diagnosticos[[nome]] <- data.frame(
        modelo = nome,
        zeros_observados = zobs,
        zeros_simulados_media = zsim,
        razao_zeros = if (zsim > 0) zobs / zsim else NA_real_,
        estatistica_dispersao = unname(td$statistic),
        p_uniformidade = tu$p.value,
        p_dispersao = td$p.value,
        p_zeros = tz$p.value
      )
      
      grupos[[nome]] <- resumir_grupos(sim, dados, nome)
      
      saveRDS(
        list(
          ajuste = ajustes[[nome]],
          diagnosticos = diagnosticos[[nome]],
          grupos = grupos[[nome]],
          avisos = avisos[[nome]]
        ),
        file.path(p69, paste0("br_69_resultados_", nome, ".rds"))
      )
      
      rm(modelo, sim)
      invisible(gc())
    }
  }
  
  message("3/4 — Conferindo preservação e salvando resultados...")
  
  if (!identical(hashes_antes, tools::md5sum(arquivos_entrada))) {
    stop("Um arquivo de entrada mudou durante a execução.")
  }
  
  if (!identical(original, readRDS(arquivos_entrada[1]))) {
    stop("A base original não corresponde ao arquivo de entrada.")
  }
  
  comparacao <- dplyr::bind_rows(ajustes) |>
    dplyr::group_by(definicao) |>
    dplyr::mutate(
      delta_AIC = if (all(is.na(AIC))) {
        NA_real_
      } else AIC - min(AIC, na.rm = TRUE),
      delta_BIC = if (all(is.na(BIC))) {
        NA_real_
      } else BIC - min(BIC, na.rm = TRUE)
    ) |>
    dplyr::ungroup()
  
  diag <- dplyr::bind_rows(diagnosticos)
  detalhe <- dplyr::bind_rows(grupos)
  
  resumo <- if (nrow(detalhe)) {
    detalhe |>
      dplyr::group_by(modelo, agrupamento, estatistica) |>
      dplyr::summarise(
        grupos = dplyr::n(),
        abaixo = sum(posicao == "Abaixo"),
        dentro = sum(posicao == "Dentro"),
        acima = sum(posicao == "Acima"),
        erro_absoluto_total = sum(erro_absoluto),
        observado_total = sum(observado),
        largura_media_intervalo = mean(largura_intervalo),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        erro_absoluto_percentual = dplyr::if_else(
          observado_total > 0,
          100 * erro_absoluto_total / observado_total,
          NA_real_
        )
      )
  } else data.frame()
  
  resultado <- list(
    comparacao = comparacao,
    diagnosticos = diag,
    resumo_grupos = resumo,
    grupos = detalhe,
    avisos = avisos,
    hashes_entrada = hashes_antes,
    versoes = versoes,
    notas = c(
      "Dados observados não foram alterados.",
      "M5 difere de M4 apenas na fórmula da dispersão.",
      "Simulações condicionais não são casos observados.",
      "Avaliação nos mesmos dados usados para ajustar os modelos.",
      "Intervalos dos grupos são quantis das simulações.",
      "Não incorporam toda a incerteza dos parâmetros.",
      "Comparações exploratórias; nenhum modelo declarado final.",
      "Erros agregados podem ocultar diferenças entre municípios."
    )
  )
  
  destino <- file.path(p69, "br_69_comparacao_M4_M5.rds")
  saveRDS(resultado, destino)
  
  if (!identical(resultado, readRDS(destino))) {
    stop("Falha na conferência do resultado salvo.")
  }
  
  tabelas <- list(
    comparacao = comparacao,
    diagnosticos = diag,
    resumo_grupos = resumo,
    grupos = detalhe
  )
  
  for (n in names(tabelas)) {
    utils::write.csv2(
      tabelas[[n]],
      file.path(pt, paste0("br_69_", n, ".csv")),
      row.names = FALSE,
      fileEncoding = "UTF-8"
    )
  }
  
  writeLines(
    capture.output(utils::sessionInfo()),
    file.path(p69, "br_69_sessao.txt")
  )
  
  message("4/4 — Exibindo os resultados...")
  
  cat("\nCONVERGÊNCIA E COMPARAÇÃO\n")
  exibir(comparacao)
  
  cat("\nDIAGNÓSTICOS CONDICIONAIS\n")
  exibir(diag)
  
  cat("\nCALIBRAÇÃO E MAGNITUDE DOS ERROS POR GRUPOS\n")
  exibir(resumo)
  
  cat("\nAVISOS DOS AJUSTES\n")
  print(avisos)
  
  message(
    "\nEtapa 69 concluída.",
    "\nArquivos de entrada preservados.",
    "\nResultados salvos e relidos.",
    "\nNenhum modelo declarado final."
  )
  
  invisible(resultado)
}

comparacao69 <- executar_etapa69()