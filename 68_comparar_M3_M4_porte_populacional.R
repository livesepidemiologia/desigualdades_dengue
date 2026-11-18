# ============================================================
# 68 — Comparar M3 e M4: tamanho populacional e ano
#
# M3: renda * ano + regiao * ano
# M4: M3 + spline natural(log_populacao, df = 3) * ano
#
# Ambos:
# - binomial negativa NB2, ligação log
# - offset(log_populacao)
# - intercepto aleatório municipal
# - dispersão por ano
#
# Diagnósticos: 500 simulações condicionais explícitas.
# Preserva arquivos das etapas anteriores.
# ============================================================

executar_etapa68 <- function() {
  
  pacotes <- c("glmmTMB", "DHARMa", "dplyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes)) {
    stop("Instale: ", paste(faltantes, collapse = ", "))
  }
  
  if (!"simulateREs" %in%
      names(formals(DHARMa::simulateResiduals))) {
    stop(
      "A versão do DHARMa precisa aceitar o argumento simulateREs."
    )
  }
  
  pasta64 <- "resultados/modelos/etapa64"
  pasta66 <- "resultados/modelos/etapa66"
  pasta68 <- "resultados/modelos/etapa68"
  pasta_tab <- "resultados/tabelas"
  
  dir.create(pasta68, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_tab, recursive = TRUE, showWarnings = FALSE)
  
  ler <- function(arquivo) {
    if (!file.exists(arquivo)) {
      stop("Arquivo não encontrado: ", arquivo)
    }
    readRDS(arquivo)
  }
  
  exibir <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  versoes <- vapply(
    pacotes,
    function(p) as.character(utils::packageVersion(p)),
    character(1)
  )
  
  message("1/4 — Conferindo a base e preparando a spline...")
  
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
    stop("Colunas obrigatórias ausentes.")
  }
  
  if (nrow(base) != 22280L ||
      anyNA(base[obrigatorias]) ||
      anyDuplicated(base[c("codigo_ibge", "ano")]) > 0L) {
    stop("Número de linhas, ausências ou duplicações inesperadas.")
  }
  
  if (length(unique(base$codigo_ibge)) != 5570L ||
      !setequal(as.character(base$ano), as.character(2022:2025))) {
    stop("Municípios ou anos incompatíveis com a análise.")
  }
  
  if (any(!is.finite(base$populacao) | base$populacao <= 0) ||
      !isTRUE(all.equal(
        as.numeric(base$log_populacao),
        log(as.numeric(base$populacao)),
        check.attributes = FALSE
      ))) {
    stop("População ou log da população inválidos.")
  }
  
  for (campo in c("casos_atual", "casos_restrito")) {
    x <- base[[campo]]
    
    if (any(!is.finite(x) | x < 0 | x != floor(x))) {
      stop("Contagens inválidas em ", campo)
    }
  }
  
  if (any(base$casos_restrito > base$casos_atual)) {
    stop("Contagem restrita maior que a contagem atual.")
  }
  
  # Preserva os fatores e os contrastes da base da etapa 64.
  for (campo in c("renda", "regiao", "ano_fator", "municipio")) {
    if (!is.factor(base[[campo]])) {
      stop("O campo ", campo, " deveria ser fator.")
    }
  }
  
  # Uma única base de spline para todas as definições e anos.
  # Nós calculados pela distribuição conjunta de log_populacao.
  spline_pop <- splines::ns(
    base$log_populacao,
    df = 3,
    intercept = FALSE
  )
  
  base$pop_s1 <- spline_pop[, 1]
  base$pop_s2 <- spline_pop[, 2]
  base$pop_s3 <- spline_pop[, 3]
  
  especificacao_spline <- list(
    variavel = "log_populacao",
    graus_liberdade = 3L,
    nos = attr(spline_pop, "knots"),
    limites = attr(spline_pop, "Boundary.knots"),
    intercept = FALSE,
    referencia = "Todas as observações de 2022–2025"
  )
  
  base$porte <- cut(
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
  
  formula_M4 <- casos ~
    renda * ano_fator +
    regiao * ano_fator +
    (pop_s1 + pop_s2 + pop_s3) * ano_fator +
    offset(log_populacao) +
    (1 | municipio)
  
  X <- stats::model.matrix(
    ~ renda * ano_fator +
      regiao * ano_fator +
      (pop_s1 + pop_s2 + pop_s3) * ano_fator,
    data = base
  )
  
  if (qr(X)$rank < ncol(X)) {
    stop("Matriz dos efeitos fixos de M4 sem posto completo.")
  }
  
  saveRDS(
    especificacao_spline,
    file.path(pasta68, "br_68_especificacao_spline.rds")
  )
  
  writeLines(
    capture.output(utils::sessionInfo()),
    file.path(pasta68, "br_68_sessao.txt")
  )
  
  ajustes <- list()
  diagnosticos <- list()
  grupos <- list()
  avisos <- list()
  
  # Conferência de alinhamento entre modelo e base.
  conferir_modelo <- function(modelo, dados) {
    
    mf <- stats::model.frame(modelo)
    
    if (!isTRUE(all.equal(
      as.numeric(stats::model.response(mf)),
      as.numeric(dados$casos),
      check.attributes = FALSE
    ))) {
      stop("Resposta do modelo incompatível com a base.")
    }
    
    for (campo in c("renda", "regiao", "ano_fator", "municipio")) {
      if (!identical(
        as.character(mf[[campo]]),
        as.character(dados[[campo]])
      )) {
        stop("Ordem incompatível no campo ", campo)
      }
    }
    
    if (!isTRUE(all.equal(
      as.numeric(stats::model.offset(mf)),
      as.numeric(dados$log_populacao),
      check.attributes = FALSE
    ))) {
      stop("Offset incompatível.")
    }
  }
  
  # Diagnósticos agregados: totais de registros e número de zeros.
  resumir_grupos <- function(sim, dados, nome) {
    
    S <- as.matrix(sim$simulatedResponse)
    observado <- dados$casos
    
    conjuntos <- list(
      regiao_ano = c("regiao", "ano"),
      renda_ano = c("renda", "ano"),
      porte_ano = c("porte", "ano")
    )
    
    saidas <- list()
    
    for (agrupamento in names(conjuntos)) {
      
      campos <- conjuntos[[agrupamento]]
      
      chave <- do.call(
        interaction,
        c(
          lapply(dados[campos], as.character),
          list(drop = TRUE, lex.order = TRUE)
        )
      )
      
      indices <- split(seq_len(nrow(dados)), chave)
      
      saidas[[agrupamento]] <- dplyr::bind_rows(
        lapply(indices, function(idx) {
          
          subS <- S[idx, , drop = FALSE]
          
          simulados <- list(
            Registros = colSums(subS),
            Zeros = colSums(subS == 0)
          )
          
          observados <- c(
            Registros = sum(observado[idx]),
            Zeros = sum(observado[idx] == 0)
          )
          
          dplyr::bind_rows(
            lapply(names(simulados), function(estatistica) {
              
              valores <- simulados[[estatistica]]
              obs <- unname(observados[estatistica])
              
              limites <- stats::quantile(
                valores,
                c(0.025, 0.975),
                names = FALSE
              )
              
              media <- mean(valores)
              
              cbind(
                data.frame(
                  modelo = nome,
                  agrupamento = agrupamento,
                  estatistica = estatistica
                ),
                dados[idx[1], campos, drop = FALSE],
                data.frame(
                  municipios = length(idx),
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
                    "Abaixo"
                  } else if (obs > limites[2]) {
                    "Acima"
                  } else {
                    "Dentro"
                  },
                  residuo_medio = mean(
                    sim$scaledResiduals[idx]
                  )
                )
              )
            })
          )
        })
      )
    }
    
    dplyr::bind_rows(saidas)
  }
  
  message("2/4 — Comparando M3 e M4 nas duas definições...")
  
  contador <- 0L
  
  for (definicao in c("atual", "restrito")) {
    
    dados <- base
    dados$casos <- dados[[paste0("casos_", definicao)]]
    
    # Mesma semente entre M3 e M4 dentro de cada definição.
    semente <- if (definicao == "atual") 6801L else 6802L
    
    for (especificacao in c("M3", "M4")) {
      
      contador <- contador + 1L
      nome <- paste(definicao, especificacao, sep = "_")
      
      message(contador, "/4 — ", nome)
      
      avisos_modelo <- character()
      
      if (especificacao == "M3") {
        
        modelo <- ler(
          file.path(
            pasta66,
            paste0("br_66_modelo_", nome, ".rds")
          )
        )
        
      } else {
        
        modelo <- withCallingHandlers(
          glmmTMB::glmmTMB(
            formula = formula_M4,
            data = dados,
            family = glmmTMB::nbinom2(link = "log"),
            dispformula = ~ ano_fator,
            ziformula = ~ 0,
            REML = FALSE,
            na.action = stats::na.fail,
            control = glmmTMB::glmmTMBControl(
              optCtrl = list(
                iter.max = 10000,
                eval.max = 10000
              )
            )
          ),
          warning = function(w) {
            avisos_modelo <<- c(
              avisos_modelo, conditionMessage(w)
            )
            invokeRestart("muffleWarning")
          }
        )
        
        # Salva o ajuste antes de executar os diagnósticos.
        saveRDS(
          modelo,
          file.path(
            pasta68,
            paste0("br_68_modelo_", nome, ".rds")
          )
        )
      }
      
      conferir_modelo(modelo, dados)
      
      convergencia <- modelo$fit$convergence
      hessiana <- isTRUE(modelo$sdr$pdHess)
      
      apto <- isTRUE(convergencia == 0) &&
        hessiana &&
        all(is.finite(glmmTMB::fixef(modelo)$cond)) &&
        is.finite(as.numeric(stats::logLik(modelo)))
      
      ajustes[[nome]] <- data.frame(
        modelo = nome,
        definicao = definicao,
        especificacao = especificacao,
        convergencia = convergencia,
        hessiana_positiva = hessiana,
        apto_comparacao = apto,
        observacoes = stats::nobs(modelo),
        parametros = if (apto) {
          attr(stats::logLik(modelo), "df")
        } else {
          NA_real_
        },
        AIC = if (apto) stats::AIC(modelo) else NA_real_,
        BIC = if (apto) stats::BIC(modelo) else NA_real_
      )
      
      avisos[[nome]] <- list(ajuste = unique(avisos_modelo))
      
      saveRDS(
        list(ajustes = ajustes, avisos = avisos),
        file.path(pasta68, "br_68_progresso.rds")
      )
      
      if (!apto) {
        message("Ajuste não apto; diagnósticos omitidos: ", nome)
        next
      }
      
      message("   Gerando 500 simulações condicionais...")
      
      avisos_sim <- character()
      
      sim <- withCallingHandlers(
        DHARMa::simulateResiduals(
          fittedModel = modelo,
          n = 500,
          simulateREs = "conditional",
          refit = FALSE,
          method = "PIT",
          plot = FALSE,
          seed = semente
        ),
        warning = function(w) {
          avisos_sim <<- c(avisos_sim, conditionMessage(w))
          invokeRestart("muffleWarning")
        }
      )
      
      if (!isTRUE(all.equal(
        as.numeric(sim$observedResponse),
        as.numeric(dados$casos),
        check.attributes = FALSE
      ))) {
        stop("Resposta das simulações incompatível: ", nome)
      }
      
      if (nrow(sim$simulatedResponse) != nrow(dados) ||
          any(!is.finite(sim$simulatedResponse))) {
        stop("Matriz de simulações inválida: ", nome)
      }
      
      configuracao <- list(
        modelo = nome,
        n = 500L,
        simulateREs = "conditional",
        refit = FALSE,
        method = "PIT",
        seed = semente,
        versoes = versoes,
        spline = especificacao_spline
      )
      
      saveRDS(
        list(
          configuracao = configuracao,
          simulacao = sim
        ),
        file.path(
          pasta68,
          paste0("br_68_simulacoes_", nome, ".rds")
        )
      )
      
      teste_u <- DHARMa::testUniformity(sim, plot = FALSE)
      teste_d <- DHARMa::testDispersion(sim, plot = FALSE)
      teste_z <- DHARMa::testZeroInflation(sim, plot = FALSE)
      
      zeros_sim <- colSums(sim$simulatedResponse == 0)
      zeros_obs <- sum(dados$casos == 0)
      
      diagnosticos[[nome]] <- data.frame(
        modelo = nome,
        zeros_observados = zeros_obs,
        zeros_simulados_media = mean(zeros_sim),
        razao_zeros = if (mean(zeros_sim) > 0) {
          zeros_obs / mean(zeros_sim)
        } else {
          NA_real_
        },
        estatistica_dispersao = unname(teste_d$statistic),
        p_uniformidade = teste_u$p.value,
        p_dispersao = teste_d$p.value,
        p_zeros = teste_z$p.value
      )
      
      grupos[[nome]] <- resumir_grupos(sim, dados, nome)
      
      avisos[[nome]]$simulacao <- unique(avisos_sim)
      
      saveRDS(
        list(
          ajuste = ajustes[[nome]],
          diagnosticos = diagnosticos[[nome]],
          grupos = grupos[[nome]],
          avisos = avisos[[nome]],
          configuracao = configuracao
        ),
        file.path(
          pasta68,
          paste0("br_68_resultados_", nome, ".rds")
        )
      )
      
      rm(sim, modelo)
      invisible(gc())
    }
  }
  
  message("3/4 — Organizando e salvando a comparação...")
  
  comparacao <- dplyr::bind_rows(ajustes) |>
    dplyr::group_by(definicao) |>
    dplyr::mutate(
      delta_AIC = if (all(is.na(AIC))) {
        NA_real_
      } else {
        AIC - min(AIC, na.rm = TRUE)
      },
      delta_BIC = if (all(is.na(BIC))) {
        NA_real_
      } else {
        BIC - min(BIC, na.rm = TRUE)
      }
    ) |>
    dplyr::ungroup()
  
  tabela_diag <- dplyr::bind_rows(diagnosticos)
  tabela_grupos <- dplyr::bind_rows(grupos)
  
  resumo_grupos <- if (nrow(tabela_grupos) > 0) {
    tabela_grupos |>
      dplyr::group_by(modelo, agrupamento, estatistica) |>
      dplyr::summarise(
        grupos = dplyr::n(),
        abaixo = sum(posicao == "Abaixo"),
        dentro = sum(posicao == "Dentro"),
        acima = sum(posicao == "Acima"),
        .groups = "drop"
      )
  } else {
    data.frame()
  }
  
  notas <- c(
    "M3 reutilizado; M4 ajustado com spline natural de 3 graus.",
    "A relação entre log da população e taxa varia por ano em M4.",
    "Offset populacional e dispersão por ano preservados.",
    "Simulações condicionais aos efeitos aleatórios estimados.",
    "Nenhum município excluído nesta etapa.",
    "AIC e BIC comparados apenas dentro da mesma definição.",
    "Intervalos dos grupos são quantis das simulações.",
    "Intervalos não incorporam toda a incerteza dos parâmetros.",
    "Diagnósticos por grupos são exploratórios.",
    "P-valor simulado igual a zero não significa probabilidade nula.",
    "Nenhum modelo foi declarado final.",
    "Porte populacional não equivale a densidade demográfica.",
    "As comparações são feitas nos dados usados para o ajuste."
  )
  
  resultado <- list(
    comparacao = comparacao,
    diagnosticos = tabela_diag,
    resumo_grupos = resumo_grupos,
    grupos = tabela_grupos,
    avisos = avisos,
    spline = especificacao_spline,
    versoes = versoes,
    notas = notas
  )
  
  arquivo_final <- file.path(
    pasta68, "br_68_comparacao_M3_M4.rds"
  )
  
  saveRDS(resultado, arquivo_final)
  
  if (!identical(resultado, readRDS(arquivo_final))) {
    stop("Falha na validação do resultado salvo.")
  }
  
  tabelas <- list(
    comparacao = comparacao,
    diagnosticos = tabela_diag,
    resumo_grupos = resumo_grupos,
    grupos = tabela_grupos
  )
  
  for (nome_tabela in names(tabelas)) {
    utils::write.csv2(
      tabelas[[nome_tabela]],
      file.path(
        pasta_tab,
        paste0("br_68_", nome_tabela, ".csv")
      ),
      row.names = FALSE,
      fileEncoding = "UTF-8"
    )
  }
  
  writeLines(
    notas,
    file.path(pasta68, "br_68_notas.txt")
  )
  
  message("4/4 — Exibindo os resultados...")
  
  cat("\nCONVERGÊNCIA E CRITÉRIOS DE AJUSTE\n")
  exibir(comparacao)
  
  cat("\nDIAGNÓSTICOS — SIMULAÇÕES CONDICIONAIS\n")
  exibir(tabela_diag)
  
  cat("\nCALIBRAÇÃO POR GRUPOS\n")
  exibir(resumo_grupos)
  
  cat("\nAVISOS DOS AJUSTES E SIMULAÇÕES\n")
  print(avisos)
  
  message(
    "\nEtapa 68 concluída.",
    "\nComparação M3–M4 salva e relida.",
    "\nBase e arquivos anteriores preservados.",
    "\nNenhum modelo foi declarado final."
  )
  
  invisible(resultado)
}

comparacao68 <- executar_etapa68()