# ============================================================
# 65 — Diagnósticos dos modelos ajustados de renda
# Usa os modelos M1 salvos na etapa 64.
# Não refaz ajustes nem exclui observações.
# ============================================================

executar_etapa65 <- function() {
  
  pacotes <- c("glmmTMB", "DHARMa", "dplyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0) {
    stop("Instale: ", paste(faltantes, collapse = ", "))
  }
  
  suppressPackageStartupMessages(library(dplyr))
  
  entrada <- "resultados/modelos/etapa64"
  saida <- "resultados/modelos/etapa65"
  graficos <- "resultados/graficos/etapa65"
  tabelas <- "resultados/tabelas"
  
  for (pasta in c(saida, graficos, tabelas)) {
    dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  }
  
  nomes <- c("atual_M1", "restrito_M1")
  n_simulacoes <- 500L
  n_bootstrap <- 500L
  
  resumos <- list()
  estratos <- list()
  testes_completos <- list()
  
  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  estatistica <- function(teste) {
    if (length(teste$statistic) == 0) return(NA_real_)
    as.numeric(teste$statistic[1])
  }
  
  for (i in seq_along(nomes)) {
    
    nome <- nomes[i]
    
    message(
      i, "/2 — Lendo o modelo ", nome, "..."
    )
    
    arquivo_modelo <- file.path(
      entrada,
      paste0("br_64_modelo_", nome, ".rds")
    )
    
    if (!file.exists(arquivo_modelo)) {
      stop("Modelo não encontrado: ", arquivo_modelo)
    }
    
    modelo <- readRDS(arquivo_modelo)
    
    if (
      !isTRUE(modelo$fit$convergence == 0) ||
      !isTRUE(modelo$sdr$pdHess)
    ) {
      stop("Modelo com problema de convergência: ", nome)
    }
    
    # Usar o próprio quadro de dados do modelo evita
    # desencontro entre a ordem dos resíduos e das observações.
    quadro <- stats::model.frame(modelo)
    
    necessarias <- c(
      "casos", "renda", "regiao", "ano_fator", "municipio"
    )
    
    if (!all(necessarias %in% names(quadro))) {
      stop("Campos esperados ausentes no quadro do modelo.")
    }
    
    observado <- as.numeric(stats::model.response(quadro))
    
    if (
      length(observado) != 22280 ||
      anyNA(observado)
    ) {
      stop("Número ou conteúdo inesperado de observações.")
    }
    
    arquivo_simulacao <- file.path(
      saida,
      paste0("br_65_simulacoes_", nome, ".rds")
    )
    
    assinatura <- unname(tools::md5sum(arquivo_modelo))
    versoes <- c(
      glmmTMB = as.character(utils::packageVersion("glmmTMB")),
      DHARMa = as.character(utils::packageVersion("DHARMa"))
    )
    
    reutilizar <- FALSE
    
    if (file.exists(arquivo_simulacao)) {
      
      salvo <- readRDS(arquivo_simulacao)
      
      reutilizar <-
        identical(salvo$assinatura_modelo, assinatura) &&
        identical(salvo$versoes, versoes) &&
        identical(salvo$n_simulacoes, n_simulacoes)
      
      if (reutilizar) {
        sim <- salvo$simulacao
        message("   Reutilizando simulações já salvas.")
      }
      
      rm(salvo)
    }
    
    if (!reutilizar) {
      
      message("   Gerando 500 simulações; aguarde...")
      
      sim <- DHARMa::simulateResiduals(
        fittedModel = modelo,
        n = n_simulacoes,
        refit = FALSE,
        plot = FALSE,
        seed = 6500 + i
      )
      
      saveRDS(
        list(
          assinatura_modelo = assinatura,
          versoes = versoes,
          n_simulacoes = n_simulacoes,
          simulacao = sim
        ),
        arquivo_simulacao
      )
    }
    
    if (
      !isTRUE(all.equal(
        as.numeric(sim$observedResponse),
        observado,
        check.attributes = FALSE
      )) ||
      nrow(sim$simulatedResponse) != length(observado)
    ) {
      stop("As simulações não correspondem às observações do modelo.")
    }
    
    message("   Calculando testes e comparando zeros...")
    
    teste_uniformidade <- DHARMa::testUniformity(
      sim, plot = FALSE
    )
    
    teste_dispersao <- DHARMa::testDispersion(
      sim, plot = FALSE
    )
    
    teste_zeros <- DHARMa::testZeroInflation(
      sim, plot = FALSE
    )
    
    set.seed(6600 + i)
    
    teste_outliers <- DHARMa::testOutliers(
      sim,
      type = "bootstrap",
      nBoot = n_bootstrap,
      plot = FALSE
    )
    
    zeros_simulados <- colSums(sim$simulatedResponse == 0)
    zeros_observados <- sum(observado == 0)
    media_zeros <- mean(zeros_simulados)
    
    razao_zeros <- if (media_zeros > 0) {
      zeros_observados / media_zeros
    } else {
      NA_real_
    }
    
    resumos[[nome]] <- tibble::tibble(
      modelo = nome,
      observacoes = length(observado),
      simulacoes = n_simulacoes,
      zeros_observados = zeros_observados,
      zeros_simulados_media = media_zeros,
      zeros_simulados_p025 = as.numeric(
        quantile(zeros_simulados, 0.025)
      ),
      zeros_simulados_p975 = as.numeric(
        quantile(zeros_simulados, 0.975)
      ),
      razao_zeros_observados_simulados = razao_zeros,
      estatistica_dispersao = estatistica(teste_dispersao),
      p_uniformidade = teste_uniformidade$p.value,
      p_dispersao = teste_dispersao$p.value,
      p_zeros = teste_zeros$p.value,
      p_outliers_bootstrap = teste_outliers$p.value
    )
    
    testes_completos[[nome]] <- list(
      uniformidade = teste_uniformidade,
      dispersao = teste_dispersao,
      zeros = teste_zeros,
      outliers_bootstrap = teste_outliers
    )
    
    diagnostico <- tibble::tibble(
      modelo = nome,
      municipio = as.character(quadro$municipio),
      ano = as.character(quadro$ano_fator),
      regiao = as.character(quadro$regiao),
      renda = as.character(quadro$renda),
      observado = observado,
      residuo = sim$scaledResiduals,
      probabilidade_zero_simulada = rowMeans(
        sim$simulatedResponse == 0
      )
    )
    
    resumir_estratos <- function(colunas) {
      
      diagnostico |>
        group_by(across(all_of(colunas))) |>
        summarise(
          observacoes = n(),
          zeros_observados = sum(observado == 0),
          zeros_esperados = sum(probabilidade_zero_simulada),
          residuo_medio = mean(residuo),
          residuo_mediano = median(residuo),
          percentual_residuos_abaixo_025 =
            100 * mean(residuo < 0.25),
          percentual_residuos_acima_075 =
            100 * mean(residuo > 0.75),
          .groups = "drop"
        ) |>
        mutate(
          modelo = nome,
          razao_zeros = if_else(
            zeros_esperados > 0,
            zeros_observados / zeros_esperados,
            NA_real_
          )
        )
    }
    
    estratos[[nome]] <- list(
      regiao_ano = resumir_estratos(c("regiao", "ano")),
      renda_ano = resumir_estratos(c("renda", "ano"))
    )
    
    saveRDS(
      as.data.frame(diagnostico),
      file.path(saida, paste0("br_65_residuos_", nome, ".rds"))
    )
    
    # Gráficos descritivos próprios, evitando repetir
    # o teste binomial de outliers do gráfico padrão.
    salvar_graficos <- function() {
      
      grDevices::pdf(
        file.path(graficos, paste0("br_65_residuos_", nome, ".pdf")),
        width = 11,
        height = 8
      )
      
      on.exit(grDevices::dev.off(), add = TRUE)
      
      graphics::par(mfrow = c(2, 2), mar = c(5, 4, 3, 1))
      
      graphics::hist(
        diagnostico$residuo,
        breaks = seq(0, 1, length.out = 21),
        probability = TRUE,
        main = paste(nome, "- residuos"),
        xlab = "Residuo simulado",
        col = "grey85",
        border = "white"
      )
      graphics::abline(h = 1, col = "red", lty = 2)
      
      graphics::boxplot(
        residuo ~ ano,
        data = diagnostico,
        main = "Residuos por ano",
        xlab = "Ano",
        ylab = "Residuo simulado"
      )
      graphics::abline(h = 0.5, col = "red", lty = 2)
      
      graphics::boxplot(
        residuo ~ regiao,
        data = diagnostico,
        main = "Residuos por regiao",
        xlab = "",
        ylab = "Residuo simulado",
        las = 2
      )
      graphics::abline(h = 0.5, col = "red", lty = 2)
      
      graphics::boxplot(
        residuo ~ renda,
        data = diagnostico,
        main = "Residuos por quintil de renda",
        xlab = "Quintil",
        ylab = "Residuo simulado"
      )
      graphics::abline(h = 0.5, col = "red", lty = 2)
      
      graphics::par(mfrow = c(1, 1), mar = c(5, 4, 4, 2))
      
      previstos <- as.numeric(
        stats::predict(modelo, type = "response")
      )
      
      graphics::plot(
        log1p(previstos),
        diagnostico$residuo,
        pch = 16,
        cex = 0.3,
        col = grDevices::adjustcolor("black", alpha.f = 0.15),
        xlab = "log(1 + contagem prevista), com efeitos municipais",
        ylab = "Residuo simulado",
        main = paste(nome, "- residuos versus valores previstos")
      )
      
      graphics::abline(
        h = c(0.25, 0.5, 0.75),
        col = c("grey60", "red", "grey60"),
        lty = 2
      )
      
      graphics::lines(
        stats::lowess(
          log1p(previstos),
          diagnostico$residuo
        ),
        col = "blue",
        lwd = 2
      )
    }
    
    salvar_graficos()
    
    rm(sim, modelo)
    invisible(gc())
  }
  
  resumo <- bind_rows(resumos)
  
  regiao_ano <- bind_rows(
    lapply(estratos, function(x) x$regiao_ano)
  )
  
  renda_ano <- bind_rows(
    lapply(estratos, function(x) x$renda_ano)
  )
  
  notas <- c(
    "Diagnósticos dos modelos M1 da etapa 64, sem novo ajuste.",
    "Simulações realizadas pelo método padrão de DHARMa/glmmTMB",
    "da versão registrada; não foram forçadas a efeitos aleatórios fixos.",
    "Razão de zeros >1: mais zeros observados que esperados.",
    "Razão de zeros <1: menos zeros observados que esperados.",
    "Os percentis dos zeros simulados são referências preditivas,",
    "não intervalos de confiança da quantidade observada.",
    "Resíduos uniformes têm média e mediana esperadas próximas de 0,5.",
    "Resumos por estrato são descritivos, não testes independentes.",
    "P-valores simulados dependem do número de simulações.",
    "Outlier de simulação não significa erro no registro.",
    "Nenhum município foi excluído.",
    "Dependência espacial e temporal residual ainda não foi testada."
  )
  
  resultado <- list(
    resumo = as.data.frame(resumo),
    regiao_ano = as.data.frame(regiao_ano),
    renda_ano = as.data.frame(renda_ano),
    testes = testes_completos,
    notas = notas
  )
  
  destino <- file.path(saida, "br_65_diagnosticos_renda.rds")
  saveRDS(resultado, destino)
  
  if (!identical(resultado, readRDS(destino))) {
    stop("Falha na validação do resultado salvo.")
  }
  
  for (nome in c("resumo", "regiao_ano", "renda_ano")) {
    write.csv2(
      resultado[[nome]],
      file.path(tabelas, paste0("br_65_", nome, ".csv")),
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
  }
  
  writeLines(notas, file.path(saida, "br_65_notas.txt"))
  
  capture.output(
    sessionInfo(),
    file = file.path(saida, "br_65_sessao_R.txt")
  )
  
  cat("\nDIAGNÓSTICOS GERAIS\n")
  mostrar(resumo)
  
  cat("\nZEROS E RESÍDUOS POR REGIÃO E ANO\n")
  mostrar(regiao_ano)
  
  cat("\nZEROS E RESÍDUOS POR RENDA E ANO\n")
  mostrar(renda_ano)
  
  message(
    "\nEtapa 65 concluída.",
    "\nSimulações, tabelas e gráficos salvos.",
    "\nNenhum modelo foi reajustado e nenhum município foi excluído."
  )
  
  invisible(resultado)
}

diagnosticos65 <- executar_etapa65()