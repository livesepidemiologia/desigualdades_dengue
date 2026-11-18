# ============================================================
# 66 — Comparar M1, M2 e M3
# Mesmos municípios, anos, denominadores e numeradores.
#
# M1: modelo salvo na etapa 64
# M2: renda * ano + regiao * ano
# M3: mesma média de M2, dispersão variável por ano
#
# Todos: NB2, offset populacional, intercepto municipal.
# Não seleciona automaticamente um modelo final.
# ============================================================

executar_etapa66 <- function() {
  
  pacotes <- c("glmmTMB", "DHARMa", "dplyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0) {
    stop("Instale: ", paste(faltantes, collapse = ", "))
  }
  
  suppressPackageStartupMessages(library(dplyr))
  
  entrada <- "resultados/modelos/etapa64"
  saida <- "resultados/modelos/etapa66"
  tabelas <- "resultados/tabelas"
  
  for (pasta in c(saida, tabelas)) {
    dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  }
  
  arquivo_base <- file.path(entrada, "br_64_base_modelos.rds")
  
  if (!file.exists(arquivo_base)) {
    stop("Base da etapa 64 não encontrada.")
  }
  
  dados <- readRDS(arquivo_base)
  
  necessarias <- c(
    "codigo_ibge", "ano", "populacao",
    "casos_atual", "casos_restrito",
    "renda", "regiao", "ano_fator",
    "municipio", "log_populacao"
  )
  
  if (!all(necessarias %in% names(dados))) {
    stop("Campos necessários ausentes na base da etapa 64.")
  }
  
  if (
    nrow(dados) != 22280 ||
    anyNA(dados[necessarias]) ||
    anyDuplicated(dados[c("codigo_ibge", "ano")]) ||
    any(!is.finite(dados$populacao)) ||
    any(dados$populacao <= 0) ||
    any(abs(dados$log_populacao - log(dados$populacao)) > 1e-10)
  ) {
    stop("Base incompatível com a análise anterior.")
  }
  
  for (campo in c("casos_atual", "casos_restrito")) {
    x <- dados[[campo]]
    
    if (
      !is.numeric(x) ||
      any(!is.finite(x) | x < 0 | x != floor(x))
    ) {
      stop("Contagem inválida: ", campo)
    }
  }
  
  if (any(dados$casos_restrito > dados$casos_atual)) {
    stop("Contagem restrita maior que a atual.")
  }
  
  formula_nova <- casos ~
    renda * ano_fator +
    regiao * ano_fator +
    offset(log_populacao) +
    (1 | municipio)
  
  # Conferência da identificação dos efeitos fixos.
  matriz <- stats::model.matrix(
    ~ renda * ano_fator + regiao * ano_fator,
    data = dados
  )
  
  if (qr(matriz)$rank < ncol(matriz)) {
    stop("A matriz dos efeitos fixos não tem posto completo.")
  }
  
  resumos <- list()
  diagnosticos <- list()
  avisos <- list()
  
  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  message("1/3 — Conferindo M1 e ajustando M2/M3...")
  
  contador <- 0L
  
  for (definicao in c("atual", "restrito")) {
    
    dados_modelo <- dados
    
    dados_modelo$casos <- if (definicao == "atual") {
      dados$casos_atual
    } else {
      dados$casos_restrito
    }
    
    arquivo_m1 <- file.path(
      entrada,
      paste0("br_64_modelo_", definicao, "_M1.rds")
    )
    
    if (!file.exists(arquivo_m1)) {
      stop("Modelo M1 não encontrado: ", arquivo_m1)
    }
    
    m1 <- readRDS(arquivo_m1)
    quadro_m1 <- stats::model.frame(m1)
    
    # Mesmas respostas, mesma ordem, mesmos fatores e offset.
    for (campo in c(
      "renda", "regiao", "ano_fator", "municipio"
    )) {
      if (!identical(
        as.character(quadro_m1[[campo]]),
        as.character(dados_modelo[[campo]])
      )) {
        stop("Dados diferentes de M1 no campo: ", campo)
      }
    }
    
    if (
      !isTRUE(all.equal(
        as.numeric(stats::model.response(quadro_m1)),
        as.numeric(dados_modelo$casos)
      )) ||
      !isTRUE(all.equal(
        as.numeric(stats::model.offset(quadro_m1)),
        as.numeric(dados_modelo$log_populacao)
      ))
    ) {
      stop("Respostas ou denominadores diferentes dos usados em M1.")
    }
    
    for (tipo in c("M1", "M2", "M3")) {
      
      contador <- contador + 1L
      nome <- paste(definicao, tipo, sep = "_")
      message(contador, "/6 — ", nome)
      
      avisos_modelo <- character()
      
      if (tipo == "M1") {
        
        ajuste <- m1
        
      } else {
        
        dispersao_formula <- if (tipo == "M2") {
          ~ 1
        } else {
          ~ ano_fator
        }
        
        ajuste <- tryCatch(
          withCallingHandlers(
            glmmTMB::glmmTMB(
              formula = formula_nova,
              dispformula = dispersao_formula,
              data = dados_modelo,
              family = glmmTMB::nbinom2(link = "log"),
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
                avisos_modelo,
                conditionMessage(w)
              )
              invokeRestart("muffleWarning")
            }
          ),
          error = function(e) e
        )
      }
      
      avisos[[nome]] <- unique(avisos_modelo)
      
      if (inherits(ajuste, "error")) {
        
        resumos[[nome]] <- tibble::tibble(
          modelo = nome,
          definicao = definicao,
          especificacao = tipo,
          convergencia = NA_integer_,
          hessiana_positiva = FALSE,
          apto_comparacao = FALSE,
          observacoes = nrow(dados_modelo),
          parametros = NA_real_,
          AIC = NA_real_,
          BIC = NA_real_,
          mensagem = conditionMessage(ajuste)
        )
        
        next
      }
      
      if (tipo != "M1") {
        saveRDS(
          ajuste,
          file.path(saida, paste0("br_66_modelo_", nome, ".rds"))
        )
      }
      
      apto <- isTRUE(ajuste$fit$convergence == 0) &&
        isTRUE(ajuste$sdr$pdHess)
      
      mensagem <- ajuste$fit$message
      if (is.null(mensagem)) mensagem <- ""
      
      resumos[[nome]] <- tibble::tibble(
        modelo = nome,
        definicao = definicao,
        especificacao = tipo,
        convergencia = as.integer(ajuste$fit$convergence),
        hessiana_positiva = isTRUE(ajuste$sdr$pdHess),
        apto_comparacao = apto,
        observacoes = stats::nobs(ajuste),
        parametros = if (apto) {
          as.numeric(attr(stats::logLik(ajuste), "df"))
        } else {
          NA_real_
        },
        AIC = if (apto) stats::AIC(ajuste) else NA_real_,
        BIC = if (apto) stats::BIC(ajuste) else NA_real_,
        mensagem = as.character(mensagem)
      )
      
      if (!apto) next
      
      message("   Diagnósticos simulados: ", nome)
      
      # Reutilizar as simulações de M1 quando o modelo,
      # os pacotes e o número de simulações correspondem.
      sim <- NULL
      
      if (tipo == "M1") {
        
        caminho_sim <- file.path(
          "resultados/modelos/etapa65",
          paste0("br_65_simulacoes_", nome, ".rds")
        )
        
        if (file.exists(caminho_sim)) {
          
          anterior <- readRDS(caminho_sim)
          
          versoes <- c(
            glmmTMB = as.character(
              utils::packageVersion("glmmTMB")
            ),
            DHARMa = as.character(
              utils::packageVersion("DHARMa")
            )
          )
          
          if (
            identical(
              anterior$assinatura_modelo,
              unname(tools::md5sum(arquivo_m1))
            ) &&
            identical(anterior$versoes, versoes) &&
            identical(anterior$n_simulacoes, 500L)
          ) {
            sim <- anterior$simulacao
          }
          
          rm(anterior)
        }
      }
      
      diagnosticos[[nome]] <- tryCatch({
        
        if (is.null(sim)) {
          sim <- DHARMa::simulateResiduals(
            fittedModel = ajuste,
            n = 500,
            refit = FALSE,
            plot = FALSE,
            seed = 6600 + contador
          )
          
          saveRDS(
            sim,
            file.path(
              saida,
              paste0("br_66_simulacoes_", nome, ".rds")
            )
          )
        }
        
        if (!isTRUE(all.equal(
          as.numeric(sim$observedResponse),
          as.numeric(dados_modelo$casos)
        ))) {
          stop("Respostas simuladas incompatíveis.")
        }
        
        uniformidade <- DHARMa::testUniformity(
          sim, plot = FALSE
        )
        
        dispersao <- DHARMa::testDispersion(
          sim, plot = FALSE
        )
        
        zeros <- DHARMa::testZeroInflation(
          sim, plot = FALSE
        )
        
        zeros_sim <- colSums(sim$simulatedResponse == 0)
        zeros_obs <- sum(dados_modelo$casos == 0)
        media_zeros <- mean(zeros_sim)
        
        tibble::tibble(
          modelo = nome,
          zeros_observados = zeros_obs,
          zeros_simulados_media = media_zeros,
          razao_zeros = if (media_zeros > 0) {
            zeros_obs / media_zeros
          } else {
            NA_real_
          },
          estatistica_dispersao =
            as.numeric(dispersao$statistic[1]),
          p_uniformidade = uniformidade$p.value,
          p_dispersao = dispersao$p.value,
          p_zeros = zeros$p.value,
          mensagem_diagnostico = "Calculado"
        )
        
      }, error = function(e) {
        
        tibble::tibble(
          modelo = nome,
          zeros_observados = NA_real_,
          zeros_simulados_media = NA_real_,
          razao_zeros = NA_real_,
          estatistica_dispersao = NA_real_,
          p_uniformidade = NA_real_,
          p_dispersao = NA_real_,
          p_zeros = NA_real_,
          mensagem_diagnostico = conditionMessage(e)
        )
      })
      
      # Checkpoint dos resultados já obtidos.
      saveRDS(
        list(
          resumo = bind_rows(resumos),
          diagnosticos = bind_rows(diagnosticos),
          avisos = avisos
        ),
        file.path(saida, "br_66_resultados_parciais.rds")
      )
      
      rm(sim, ajuste)
      invisible(gc())
    }
    
    rm(m1)
    invisible(gc())
  }
  
  message("2/3 — Organizando a comparação...")
  
  resumo <- bind_rows(resumos)
  diagnostico <- bind_rows(diagnosticos)
  
  # Calcular diferenças apenas dentro do mesmo numerador.
  delta_criterio <- function(x) {
    if (all(is.na(x))) return(rep(NA_real_, length(x)))
    x - min(x, na.rm = TRUE)
  }
  
  comparacao <- resumo |>
    group_by(definicao) |>
    mutate(
      delta_AIC = delta_criterio(AIC),
      delta_BIC = delta_criterio(BIC)
    ) |>
    ungroup() |>
    left_join(diagnostico, by = "modelo")
  
  notas <- c(
    "Comparação exploratória de especificações predefinidas.",
    "M1: associação da renda comum aos anos; dispersão constante.",
    "M2: renda por ano; dispersão constante.",
    "M3: renda por ano; dispersão por ano.",
    "Todos mantêm região por ano, offset populacional e intercepto municipal.",
    "A associação da renda continua comum às regiões dentro de cada ano.",
    "Todos usam a mesma base de 22.280 observações.",
    "AIC e BIC só são comparáveis dentro do mesmo numerador.",
    "Menor AIC/BIC não comprova adequação dos resíduos.",
    "Convergência e Hessiana positiva são condições numéricas,",
    "não garantias de validade epidemiológica.",
    "Nenhuma seleção automática de modelo foi realizada.",
    "Não foram excluídos municípios nem acrescentada inflação de zeros.",
    "Dependência espacial e temporal residual permanece a avaliar.",
    "Não interpretar efeitos principais de renda isoladamente",
    "como razões válidas para todos os anos em M2/M3."
  )
  
  resultado <- list(
    comparacao = as.data.frame(comparacao),
    avisos = avisos,
    notas = notas
  )
  
  destino <- file.path(
    saida,
    "br_66_comparacao_modelos_renda.rds"
  )
  
  saveRDS(resultado, destino)
  
  if (!identical(resultado, readRDS(destino))) {
    stop("Falha na validação do resultado salvo.")
  }
  
  write.csv2(
    comparacao,
    file.path(tabelas, "br_66_comparacao_modelos_renda.csv"),
    row.names = FALSE,
    na = "",
    fileEncoding = "UTF-8"
  )
  
  writeLines(
    notas,
    file.path(saida, "br_66_notas_metodologicas.txt")
  )
  
  capture.output(
    sessionInfo(),
    file = file.path(saida, "br_66_sessao_R.txt")
  )
  
  message("3/3 — Exibindo os resultados...")
  
  cat("\nCONVERGÊNCIA E CRITÉRIOS DE AJUSTE\n")
  mostrar(
    comparacao |>
      select(
        modelo, convergencia, hessiana_positiva,
        apto_comparacao, observacoes, parametros,
        AIC, delta_AIC, BIC, delta_BIC
      )
  )
  
  cat("\nCOMPARAÇÃO DOS DIAGNÓSTICOS\n")
  mostrar(
    comparacao |>
      select(
        modelo,
        zeros_observados, zeros_simulados_media,
        razao_zeros, estatistica_dispersao,
        p_uniformidade, p_dispersao, p_zeros,
        mensagem_diagnostico
      )
  )
  
  cat("\nAVISOS DOS AJUSTES\n")
  print(avisos)
  
  message(
    "\nEtapa 66 concluída.",
    "\nModelos novos e comparação salvos.",
    "\nNenhum modelo foi declarado final."
  )
  
  invisible(resultado)
}

comparacao66 <- executar_etapa66()