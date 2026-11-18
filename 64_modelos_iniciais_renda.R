# ============================================================
# 64 — Modelos iniciais de renda
# Município-ano, 2022–2025 | Cenário A
#
# Binomial negativa NB2, ligação log.
# Offset: log da população anual.
# Intercepto aleatório por município.
#
# Dois modelos para cada numerador:
# M0: renda + intercepto municipal
# M1: renda + região * ano + intercepto municipal
#
# Associação da renda comum às regiões e aos anos.
# Resultados exploratórios, sujeitos aos diagnósticos.
# ============================================================

executar_etapa64 <- function() {
  
  pacotes <- c("glmmTMB", "DHARMa", "dplyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0) {
    stop(
      "Instale os pacotes: ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  suppressPackageStartupMessages(library(dplyr))
  
  pasta <- "dados_tratados/integracao_nacional"
  pasta_modelos <- "resultados/modelos/etapa64"
  pasta_tabelas <- "resultados/tabelas"
  pasta_graficos <- "resultados/graficos/etapa64"
  
  arquivo <- file.path(
    pasta,
    "br_59_sensibilidade_municipios_sem_registros.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop("Arquivo da etapa 59 não encontrado: ", arquivo)
  }
  
  message("1/4 — Preparando a base municipal...")
  
  objeto <- readRDS(arquivo)
  base <- objeto$base
  
  necessarias <- c(
    "codigo_ibge", "ano", "quintil", "populacao",
    "elegivel_sensibilidade_59",
    "casos_fonte_sensibilidade_59",
    "classificados_a", "zero_registros_atribuido_59"
  )
  
  if (!is.data.frame(base) ||
      !all(necessarias %in% names(base))) {
    stop("Estrutura inesperada na base da etapa 59.")
  }
  
  dados <- base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    mutate(
      codigo_ibge = as.character(codigo_ibge),
      prefixo_uf = substr(codigo_ibge, 1, 2),
      
      regiao = case_when(
        prefixo_uf %in% c(
          "11", "12", "13", "14", "15", "16", "17"
        ) ~ "Norte",
        
        prefixo_uf %in% c(
          "21", "22", "23", "24", "25",
          "26", "27", "28", "29"
        ) ~ "Nordeste",
        
        prefixo_uf %in% c(
          "31", "32", "33", "35"
        ) ~ "Sudeste",
        
        prefixo_uf %in% c(
          "41", "42", "43"
        ) ~ "Sul",
        
        prefixo_uf %in% c(
          "50", "51", "52", "53"
        ) ~ "Centro-Oeste",
        
        TRUE ~ NA_character_
      )
    )
  
  if (
    anyNA(dados$codigo_ibge) ||
    anyNA(dados$ano) ||
    anyNA(dados$regiao) ||
    anyDuplicated(dados[c("codigo_ibge", "ano")])
  ) {
    stop("Chaves ou regiões inválidas.")
  }
  
  if (
    !is.numeric(dados$populacao) ||
    anyNA(dados$populacao) ||
    any(!is.finite(dados$populacao)) ||
    any(dados$populacao <= 0) ||
    anyNA(dados$quintil) ||
    any(!dados$quintil %in% 1:5) ||
    anyNA(dados$zero_registros_atribuido_59)
  ) {
    stop("População, quintil ou situação dos zeros inválidos.")
  }
  
  if (
    !is.numeric(dados$classificados_a) ||
    !is.numeric(dados$casos_fonte_sensibilidade_59)
  ) {
    stop("Os numeradores devem ser numéricos.")
  }
  
  conflito <- with(
    dados,
    zero_registros_atribuido_59 &
      !is.na(classificados_a) &
      classificados_a != 0
  )
  
  if (any(conflito)) {
    stop("Ausência verificada com contagem classificada diferente de zero.")
  }
  
  dados <- dados |>
    transmute(
      codigo_ibge,
      ano,
      populacao,
      zero_verificado = zero_registros_atribuido_59,
      
      casos_atual = as.numeric(
        casos_fonte_sensibilidade_59
      ),
      
      casos_restrito = if_else(
        zero_registros_atribuido_59,
        0,
        as.numeric(classificados_a)
      ),
      
      renda = factor(
        quintil,
        levels = 1:5,
        labels = paste0("Q", 1:5)
      ),
      
      regiao = factor(
        regiao,
        levels = c(
          "Norte", "Nordeste", "Sudeste",
          "Sul", "Centro-Oeste"
        )
      ),
      
      ano_fator = factor(ano, levels = 2022:2025),
      municipio = factor(codigo_ibge),
      log_populacao = log(populacao)
    )
  
  for (coluna in c("casos_atual", "casos_restrito")) {
    
    x <- dados[[coluna]]
    
    if (any(
      is.na(x) | !is.finite(x) |
      x < 0 | x != floor(x)
    )) {
      stop("Contagem inválida em: ", coluna)
    }
  }
  
  if (any(dados$casos_restrito > dados$casos_atual)) {
    stop("Classificações 10–12 excedem a regra atual.")
  }
  
  painel <- dados |>
    count(codigo_ibge, name = "anos")
  
  if (
    nrow(painel) != 5570 ||
    any(painel$anos != 4) ||
    nrow(dados) != 22280 ||
    anyNA(dados$ano_fator)
  ) {
    stop("O conjunto esperado é de 5.570 municípios nos quatro anos.")
  }
  
  # Garantir Q1 como referência, independentemente das
  # opções de contrastes da sessão do usuário.
  contrasts(dados$renda) <- stats::contr.treatment(5, base = 1)
  contrasts(dados$regiao) <- stats::contr.treatment(5, base = 1)
  contrasts(dados$ano_fator) <- stats::contr.treatment(4, base = 1)
  
  cobertura <- dados |>
    group_by(ano) |>
    summarise(
      municipios = n(),
      populacao = sum(populacao),
      registros_atual = sum(casos_atual),
      registros_restrito = sum(casos_restrito),
      municipios_zero_verificado = sum(zero_verificado),
      .groups = "drop"
    )
  
  dir.create(pasta_modelos, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_tabelas, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_graficos, recursive = TRUE, showWarnings = FALSE)
  
  # Salvar a base exata utilizada pelos modelos.
  saveRDS(
    as.data.frame(dados),
    file.path(pasta_modelos, "br_64_base_modelos.rds"),
    version = 2
  )
  
  formulas <- list(
    M0 = casos ~ renda +
      offset(log_populacao) + (1 | municipio),
    
    M1 = casos ~ renda + regiao * ano_fator +
      offset(log_populacao) + (1 | municipio)
  )
  
  modelos <- list()
  resumos <- list()
  coeficientes <- list()
  diagnosticos <- list()
  avisos <- list()
  
  message("2/4 — Ajustando os quatro modelos...")
  message("Esta etapa pode demorar; acompanhe o nome do modelo.")
  
  contador <- 0L
  
  for (definicao in c("atual", "restrito")) {
    for (tipo in names(formulas)) {
      
      contador <- contador + 1L
      identificador <- paste(definicao, tipo, sep = "_")
      
      message(
        contador, "/4 — Modelo: ", identificador
      )
      
      dados_modelo <- dados
      dados_modelo$casos <- if (definicao == "atual") {
        dados$casos_atual
      } else {
        dados$casos_restrito
      }
      
      avisos_modelo <- character()
      
      ajuste <- tryCatch(
        withCallingHandlers(
          glmmTMB::glmmTMB(
            formula = formulas[[tipo]],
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
      
      avisos[[identificador]] <- unique(avisos_modelo)
      
      if (inherits(ajuste, "error")) {
        
        resumos[[identificador]] <- tibble::tibble(
          modelo = identificador,
          definicao = definicao,
          especificacao = tipo,
          convergencia = NA_integer_,
          hessiana_positiva = FALSE,
          apto_extracao = FALSE,
          n_observacoes = nrow(dados_modelo),
          AIC = NA_real_,
          mensagem = conditionMessage(ajuste)
        )
        
        next
      }
      
      modelos[[identificador]] <- ajuste
      
      # Checkpoint: preservar cada ajuste antes dos diagnósticos.
      saveRDS(
        ajuste,
        file.path(
          pasta_modelos,
          paste0("br_64_modelo_", identificador, ".rds")
        )
      )
      
      convergencia <- ajuste$fit$convergence
      hessiana <- isTRUE(ajuste$sdr$pdHess)
      
      apto <- isTRUE(convergencia == 0) && hessiana
      
      mensagem <- ajuste$fit$message
      if (is.null(mensagem)) mensagem <- ""
      
      resumos[[identificador]] <- tibble::tibble(
        modelo = identificador,
        definicao = definicao,
        especificacao = tipo,
        convergencia = as.integer(convergencia),
        hessiana_positiva = hessiana,
        apto_extracao = apto,
        n_observacoes = stats::nobs(ajuste),
        AIC = if (apto) stats::AIC(ajuste) else NA_real_,
        mensagem = as.character(mensagem)
      )
      
      # Não produzir razões/IC para ajustes com problemas
      # de convergência ou Hessiana.
      if (!apto) next
      
      matriz <- summary(ajuste)$coefficients$cond
      
      # Como os contrastes foram explicitamente definidos,
      # os quatro coeficientes de renda correspondem a Q2–Q5.
      posicoes <- grep("^renda", rownames(matriz))
      
      if (length(posicoes) != 4) {
        stop("Não foram encontrados quatro coeficientes de renda.")
      }
      
      estimativas <- matriz[posicoes, "Estimate"]
      erros <- matriz[posicoes, "Std. Error"]
      z <- stats::qnorm(0.975)
      
      if (any(!is.finite(c(estimativas, erros)))) {
        stop("Coeficientes ou erros-padrão de renda não finitos.")
      }
      
      coeficientes[[identificador]] <- tibble::tibble(
        modelo = identificador,
        definicao = definicao,
        especificacao = tipo,
        comparacao = paste0("Q", 2:5, " / Q1"),
        razao_taxas = exp(estimativas),
        IC95_inferior = exp(estimativas - z * erros),
        IC95_superior = exp(estimativas + z * erros)
      )
      
      message("   Diagnósticos simulados: ", identificador)
      
      diagnostico <- tryCatch({
        
        sim <- DHARMa::simulateResiduals(
          fittedModel = ajuste,
          n = 250,
          refit = FALSE,
          plot = FALSE,
          seed = 6400 + contador
        )
        
        uniforme <- DHARMa::testUniformity(sim, plot = FALSE)
        dispersao <- DHARMa::testDispersion(sim, plot = FALSE)
        zeros <- DHARMa::testZeroInflation(sim, plot = FALSE)
        
        # Garante fechamento do dispositivo mesmo se plot() falhar.
        salvar_diagnostico <- function() {
          grDevices::pdf(
            file.path(
              pasta_graficos,
              paste0("br_64_diagnostico_", identificador, ".pdf")
            ),
            width = 10,
            height = 6
          )
          on.exit(grDevices::dev.off(), add = TRUE)
          plot(sim)
        }
        
        salvar_diagnostico()
        
        tibble::tibble(
          modelo = identificador,
          p_uniformidade = uniforme$p.value,
          p_dispersao = dispersao$p.value,
          p_zeros = zeros$p.value,
          mensagem = "Diagnósticos calculados"
        )
        
      }, error = function(e) {
        
        tibble::tibble(
          modelo = identificador,
          p_uniformidade = NA_real_,
          p_dispersao = NA_real_,
          p_zeros = NA_real_,
          mensagem = conditionMessage(e)
        )
      })
      
      diagnosticos[[identificador]] <- diagnostico
    }
  }
  
  message("3/4 — Salvando os resultados...")
  
  resumo_final <- bind_rows(resumos)
  coeficientes_finais <- bind_rows(coeficientes)
  diagnosticos_finais <- bind_rows(diagnosticos)
  
  notas <- c(
    "Modelos exploratórios de associação municipal.",
    "Distribuição binomial negativa NB2 com ligação log.",
    "Offset: log da população municipal anual.",
    "Intercepto aleatório por município nos quatro modelos.",
    "M0: renda, sem ajuste por região e ano.",
    "M1: renda e interação região por ano.",
    "M0 também é condicional ao intercepto aleatório municipal:",
    "suas razões não são necessariamente iguais às razões agregadas.",
    "Renda tratada como fator; Q1 é a referência.",
    "Associação da renda comum às regiões e aos anos nesta especificação.",
    "IC95% de Wald; somente extraídos quando convergência e Hessiana permitem.",
    "Convergência não comprova adequação do modelo.",
    "Os p-valores diagnósticos não devem ser interpretados isoladamente.",
    "Não foi modelada a dependência espacial entre municípios.",
    "Intercepto aleatório não garante ausência de dependência temporal residual.",
    "Cobertura incompleta e subnotificação não são corrigidas pelo ajuste.",
    "Não se pode inferir efeito causal ou risco individual.",
    "Q1 de renda não existe no Sul: não estimar contraste específico",
    "dessa região sem discutir a falta de suporte.",
    "Não comparar AIC entre numeradores diferentes.",
    "Nenhum componente de inflação de zeros foi acrescentado automaticamente."
  )
  
  resultado <- list(
    cobertura = as.data.frame(cobertura),
    resumo_modelos = as.data.frame(resumo_final),
    razoes_taxas = as.data.frame(coeficientes_finais),
    diagnosticos = as.data.frame(diagnosticos_finais),
    avisos = avisos,
    formulas = lapply(formulas, function(x) {
      paste(deparse(x), collapse = " ")
    }),
    notas = notas
  )
  
  destino <- file.path(
    pasta_modelos,
    "br_64_resultados_modelos_renda.rds"
  )
  
  saveRDS(resultado, destino, version = 2)
  
  if (!identical(resultado, readRDS(destino))) {
    stop("Falha na validação do resumo salvo.")
  }
  
  for (nome in c(
    "cobertura", "resumo_modelos", "razoes_taxas", "diagnosticos"
  )) {
    write.csv2(
      resultado[[nome]],
      file.path(
        pasta_tabelas,
        paste0("br_64_", nome, ".csv")
      ),
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
  }
  
  writeLines(
    notas,
    file.path(pasta_modelos, "br_64_notas_metodologicas.txt")
  )
  
  capture.output(
    sessionInfo(),
    file = file.path(pasta_modelos, "br_64_sessao_R.txt")
  )
  
  message("4/4 — Exibindo os resultados...")
  
  cat("\nCONVERGÊNCIA DOS MODELOS\n")
  print(
    tibble::as_tibble(resumo_final),
    n = Inf,
    width = Inf
  )
  
  cat("\nRAZÕES DE TAXAS — REFERÊNCIA Q1\n")
  print(
    tibble::as_tibble(coeficientes_finais),
    n = Inf,
    width = Inf
  )
  
  cat("\nDIAGNÓSTICOS INICIAIS\n")
  print(
    tibble::as_tibble(diagnosticos_finais),
    n = Inf,
    width = Inf
  )
  
  cat("\nAVISOS DOS AJUSTES\n")
  print(avisos)
  
  message(
    "\nEtapa 64 encerrada.",
    "\nAjustes e resultados salvos.",
    "\nA adequação dos modelos ainda precisa ser avaliada."
  )
  
  invisible(resultado)
}

modelos64 <- executar_etapa64()