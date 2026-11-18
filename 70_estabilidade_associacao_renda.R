# ============================================================
# 70 — Estabilidade da associação entre renda e registros
# Modelos M3, M4 e M5 | Definições atual e restrita
# Contrastes Q2–Q5 versus Q1, por ano
#
# Não ajusta novos modelos.
# Não modifica dados observados.
# IC95% de Wald, pontuais e dependentes do modelo.
# ============================================================

executar_etapa70 <- function() {
  
  pacotes70 <- c("glmmTMB", "dplyr", "tidyr", "tibble")
  
  faltantes70 <- pacotes70[
    !vapply(
      pacotes70,
      requireNamespace,
      logical(1),
      quietly = TRUE
    )
  ]
  
  if (length(faltantes70) > 0L) {
    stop(
      "Instale os pacotes: ",
      paste(faltantes70, collapse = ", ")
    )
  }
  
  # Caminhos explícitos: não utilizar a variável "pt".
  pasta_modelos70 <- "resultados/modelos/etapa70"
  pasta_tabelas70 <- "resultados/tabelas"
  
  dir.create(
    pasta_modelos70,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  dir.create(
    pasta_tabelas70,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  exibir70 <- function(x) {
    print(
      tibble::as_tibble(x),
      n = Inf,
      width = Inf
    )
  }
  
  iguais70 <- function(x, y) {
    isTRUE(
      all.equal(
        x, y,
        check.attributes = FALSE
      )
    )
  }
  
  arquivos70 <- expand.grid(
    definicao = c("atual", "restrito"),
    especificacao = c("M3", "M4", "M5"),
    stringsAsFactors = FALSE
  )
  
  mapa_etapas70 <- c(
    M3 = "66",
    M4 = "68",
    M5 = "69"
  )
  
  arquivos70$etapa <- unname(
    mapa_etapas70[arquivos70$especificacao]
  )
  
  arquivos70$modelo <- paste(
    arquivos70$definicao,
    arquivos70$especificacao,
    sep = "_"
  )
  
  arquivos70$caminho <- file.path(
    "resultados/modelos",
    paste0("etapa", arquivos70$etapa),
    paste0(
      "br_", arquivos70$etapa,
      "_modelo_", arquivos70$modelo,
      ".rds"
    )
  )
  
  ausentes70 <- !file.exists(arquivos70$caminho)
  
  if (any(ausentes70)) {
    stop(
      "Arquivos não encontrados: ",
      paste(
        arquivos70$caminho[ausentes70],
        collapse = "; "
      )
    )
  }
  
  hashes_antes70 <- tools::md5sum(
    arquivos70$caminho
  )
  
  resultados70 <- list()
  conferencias70 <- list()
  referencias70 <- list()
  
  message(
    "1/3 — Lendo modelos e calculando contrastes por ano..."
  )
  
  for (i in seq_len(nrow(arquivos70))) {
    
    nome70 <- arquivos70$modelo[i]
    definicao70 <- arquivos70$definicao[i]
    especificacao70 <- arquivos70$especificacao[i]
    
    message(i, "/6 — ", nome70)
    
    modelo70 <- readRDS(
      arquivos70$caminho[i]
    )
    
    if (!inherits(modelo70, "glmmTMB")) {
      stop(
        "Objeto não é um modelo glmmTMB: ",
        nome70
      )
    }
    
    if (!isTRUE(modelo70$fit$convergence == 0) ||
        !isTRUE(modelo70$sdr$pdHess)) {
      stop(
        "Modelo sem condições para extração: ",
        nome70
      )
    }
    
    mf70 <- stats::model.frame(modelo70)
    
    obrigatorias70 <- c(
      "renda",
      "ano_fator",
      "regiao",
      "municipio"
    )
    
    if (!all(obrigatorias70 %in% names(mf70))) {
      stop(
        "Campos esperados ausentes no modelo: ",
        nome70
      )
    }
    
    if (nrow(mf70) != 22280L ||
        anyNA(mf70[obrigatorias70])) {
      stop(
        "Estrutura inesperada do modelo: ",
        nome70
      )
    }
    
    if (!is.factor(mf70$renda) ||
        !is.factor(mf70$ano_fator) ||
        !setequal(
          levels(mf70$renda),
          paste0("Q", 1:5)
        ) ||
        !setequal(
          levels(mf70$ano_fator),
          as.character(2022:2025)
        )) {
      stop(
        "Níveis de renda ou ano inesperados: ",
        nome70
      )
    }
    
    # Confere mesmos registros, fatores e offset entre
    # os modelos de cada definição.
    assinatura70 <- list(
      municipio = as.character(mf70$municipio),
      ano = as.character(mf70$ano_fator),
      renda = as.character(mf70$renda),
      regiao = as.character(mf70$regiao),
      resposta = as.numeric(
        stats::model.response(mf70)
      ),
      offset = as.numeric(
        stats::model.offset(mf70)
      )
    )
    
    if (length(assinatura70$resposta) != nrow(mf70) ||
        length(assinatura70$offset) != nrow(mf70) ||
        any(!is.finite(assinatura70$resposta)) ||
        any(!is.finite(assinatura70$offset))) {
      stop(
        "Resposta ou offset inválidos: ",
        nome70
      )
    }
    
    if (is.null(referencias70[[definicao70]])) {
      
      referencias70[[definicao70]] <- assinatura70
      
    } else if (!identical(
      assinatura70,
      referencias70[[definicao70]]
    )) {
      
      stop(
        "Dados ou ordem diferentes entre modelos da definição ",
        definicao70
      )
    }
    
    beta70 <- glmmTMB::fixef(modelo70)$cond
    V70 <- as.matrix(
      stats::vcov(modelo70)$cond
    )
    
    if (any(!is.finite(beta70)) ||
        !all(names(beta70) %in% rownames(V70)) ||
        !all(names(beta70) %in% colnames(V70))) {
      stop(
        "Coeficientes ou covariâncias incompatíveis: ",
        nome70
      )
    }
    
    V70 <- V70[
      names(beta70),
      names(beta70),
      drop = FALSE
    ]
    
    if (any(!is.finite(V70))) {
      stop(
        "Covariâncias não finitas: ",
        nome70
      )
    }
    
    formula_fixa70 <- stats::formula(
      modelo70,
      component = "cond",
      fixed.only = TRUE
    )
    
    termos70 <- stats::delete.response(
      stats::terms(formula_fixa70)
    )
    
    # Recupera a matriz e os contrastes do ajuste.
    X_original70 <- stats::model.matrix(
      modelo70,
      component = "cond"
    )
    
    contrastes70 <- attr(
      X_original70,
      "contrasts"
    )
    
    # Reconstrói a matriz para conferir a extração.
    X_conferida70 <- stats::model.matrix(
      termos70,
      data = mf70,
      contrasts.arg = contrastes70
    )
    
    if (!all(names(beta70) %in% colnames(X_conferida70)) ||
        !all(names(beta70) %in% colnames(X_original70))) {
      stop(
        "Matriz sem todos os coeficientes: ",
        nome70
      )
    }
    
    X_conferida70 <- X_conferida70[
      , names(beta70),
      drop = FALSE
    ]
    
    X_original70 <- X_original70[
      , names(beta70),
      drop = FALSE
    ]
    
    if (!iguais70(
      unname(X_conferida70),
      unname(X_original70)
    )) {
      stop(
        "Matriz reconstruída diferente da original: ",
        nome70
      )
    }
    
    # Usa contextos de regiões distintas para conferir
    # se o contraste comum de renda é independente da região.
    outra_regiao70 <- which(
      as.character(mf70$regiao) !=
        as.character(mf70$regiao[1])
    )
    
    linhas_teste70 <- 1L
    
    if (length(outra_regiao70) > 0L) {
      linhas_teste70 <- c(
        linhas_teste70,
        outra_regiao70[1]
      )
    }
    
    criar_contraste70 <- function(linha, ano, quintil) {
      
      novo70 <- mf70[
        rep(linha, 2),
        ,
        drop = FALSE
      ]
      
      novo70$renda <- factor(
        c("Q1", quintil),
        levels = levels(mf70$renda),
        ordered = is.ordered(mf70$renda)
      )
      
      novo70$ano_fator <- factor(
        rep(as.character(ano), 2),
        levels = levels(mf70$ano_fator),
        ordered = is.ordered(mf70$ano_fator)
      )
      
      X70 <- stats::model.matrix(
        termos70,
        data = novo70,
        contrasts.arg = contrastes70
      )
      
      if (!all(names(beta70) %in% colnames(X70))) {
        stop(
          "Contraste incompatível com os coeficientes: ",
          nome70
        )
      }
      
      X70 <- X70[
        , names(beta70),
        drop = FALSE
      ]
      
      # Diferença Qk - Q1 no preditor linear.
      # As demais características são mantidas iguais.
      as.numeric(X70[2, ] - X70[1, ])
    }
    
    linhas70 <- list()
    k70 <- 0L
    
    for (ano70 in 2022:2025) {
      
      for (quintil70 in paste0("Q", 2:5)) {
        
        k70 <- k70 + 1L
        
        L70 <- criar_contraste70(
          linhas_teste70[1],
          ano70,
          quintil70
        )
        
        if (length(linhas_teste70) > 1L) {
          
          L2_70 <- criar_contraste70(
            linhas_teste70[2],
            ano70,
            quintil70
          )
          
          if (!iguais70(L70, L2_70)) {
            stop(
              "Contraste depende do contexto; ",
              "a extração precisa ser revista: ",
              nome70
            )
          }
        }
        
        log_rt70 <- sum(L70 * beta70)
        
        variancia70 <- as.numeric(
          t(L70) %*% V70 %*% L70
        )
        
        if (!is.finite(variancia70) ||
            variancia70 <= 0) {
          stop(
            "Variância inválida do contraste: ",
            nome70
          )
        }
        
        ep70 <- sqrt(variancia70)
        z70 <- stats::qnorm(0.975)
        
        valores70 <- exp(
          c(
            log_rt70,
            log_rt70 - z70 * ep70,
            log_rt70 + z70 * ep70
          )
        )
        
        if (any(!is.finite(valores70)) ||
            any(valores70 <= 0)) {
          stop(
            "Estimativas inválidas: ",
            nome70
          )
        }
        
        linhas70[[k70]] <- data.frame(
          modelo = nome70,
          definicao = definicao70,
          especificacao = especificacao70,
          ano = ano70,
          comparacao = paste0(quintil70, "/Q1"),
          log_razao_taxas = log_rt70,
          erro_padrao_log = ep70,
          razao_taxas = valores70[1],
          IC95_inferior = valores70[2],
          IC95_superior = valores70[3]
        )
      }
    }
    
    resultados70[[nome70]] <- dplyr::bind_rows(
      linhas70
    )
    
    conferencias70[[nome70]] <- data.frame(
      modelo = nome70,
      observacoes = nrow(mf70),
      convergencia = modelo70$fit$convergence,
      hessiana_positiva = isTRUE(
        modelo70$sdr$pdHess
      ),
      matriz_reconstruida_conferida = TRUE,
      contrastes_calculados = length(linhas70)
    )
  }
  
  message(
    "2/3 — Comparando estimativas e salvando resultados..."
  )
  
  estimativas70 <- dplyr::bind_rows(
    resultados70
  )
  
  if (nrow(estimativas70) != 96L ||
      anyDuplicated(
        estimativas70[c(
          "modelo", "ano", "comparacao"
        )]
      ) > 0L) {
    stop(
      "Número de contrastes ou duplicações inesperadas."
    )
  }
  
  estabilidade70 <- estimativas70 |>
    dplyr::select(
      definicao,
      ano,
      comparacao,
      especificacao,
      razao_taxas
    ) |>
    tidyr::pivot_wider(
      names_from = especificacao,
      values_from = razao_taxas
    ) |>
    dplyr::mutate(
      mudanca_percentual_M4_vs_M3 =
        100 * (M4 / M3 - 1),
      
      mudanca_percentual_M5_vs_M4 =
        100 * (M5 / M4 - 1),
      
      mudanca_percentual_M5_vs_M3 =
        100 * (M5 / M3 - 1),
      
      menor_RT = pmin(M3, M4, M5),
      maior_RT = pmax(M3, M4, M5),
      
      direcao_pontual = dplyr::case_when(
        menor_RT > 1 ~ "Todas acima de 1",
        maior_RT < 1 ~ "Todas abaixo de 1",
        TRUE ~ "Varia ou inclui estimativa igual a 1"
      )
    ) |>
    dplyr::arrange(
      definicao,
      ano,
      comparacao
    )
  
  if (nrow(estabilidade70) != 32L ||
      anyNA(estabilidade70[c("M3", "M4", "M5")])) {
    stop("Tabela de estabilidade incompleta.")
  }
  
  notas70 <- c(
    "Nenhum modelo novo foi ajustado.",
    "Nenhum dado observado foi modificado.",
    "Contrastes calculados por diferenças da matriz de desenho.",
    "Os termos de interação renda–ano foram considerados.",
    "Variância calculada com a matriz completa de covariância.",
    "IC95% de Wald, pontuais e sem ajuste por multiplicidade.",
    "Intervalos dependem das suposições dos modelos.",
    paste(
      "Não incorporam a incerteza da seleção",
      "exploratória de modelos."
    ),
    "Razões são condicionais à estrutura dos modelos.",
    paste(
      "Não são razões marginais das taxas",
      "nacionais agregadas."
    ),
    "Associações municipais não demonstram efeitos individuais.",
    "Estabilidade entre modelos não comprova ausência de viés.",
    paste(
      "Mudança percentual da razão de taxas",
      "não é percentual de casos explicado."
    ),
    paste(
      "O contraste comum entre regiões",
      "é uma suposição dos modelos."
    ),
    paste(
      "Estes contrastes não devem ser interpretados",
      "como estimativas específicas de cada região."
    ),
    "Estimativas e intervalos permanecem provisórios."
  )
  
  hashes_depois70 <- tools::md5sum(
    arquivos70$caminho
  )
  
  if (!identical(
    hashes_antes70,
    hashes_depois70
  )) {
    stop(
      "Um arquivo de modelo mudou durante a execução."
    )
  }
  
  resultado70 <- list(
    estimativas = estimativas70,
    estabilidade = estabilidade70,
    conferencias = dplyr::bind_rows(conferencias70),
    arquivos_modelos = arquivos70,
    hashes_modelos = hashes_antes70,
    notas = notas70
  )
  
  destino_rds70 <- file.path(
    pasta_modelos70,
    "br_70_estabilidade_associacao_renda.rds"
  )
  
  saveRDS(
    resultado70,
    destino_rds70
  )
  
  if (!identical(
    resultado70,
    readRDS(destino_rds70)
  )) {
    stop(
      "Falha na conferência do arquivo RDS salvo."
    )
  }
  
  # ==========================================================
  # EXPORTAÇÕES — CAMINHOS CORRIGIDOS
  # ==========================================================
  
  arquivo_estimativas70 <- file.path(
    pasta_tabelas70,
    "br_70_razoes_taxas_renda_por_ano.csv"
  )
  
  arquivo_estabilidade70 <- file.path(
    pasta_tabelas70,
    "br_70_estabilidade_entre_modelos.csv"
  )
  
  utils::write.csv2(
    estimativas70,
    arquivo_estimativas70,
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  utils::write.csv2(
    estabilidade70,
    arquivo_estabilidade70,
    row.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  # Confere estrutura e valores numéricos dos CSVs exportados.
  csv_estimativas70 <- utils::read.csv2(
    arquivo_estimativas70,
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8"
  )
  
  csv_estabilidade70 <- utils::read.csv2(
    arquivo_estabilidade70,
    stringsAsFactors = FALSE,
    fileEncoding = "UTF-8"
  )
  
  if (nrow(csv_estimativas70) != 96L ||
      nrow(csv_estabilidade70) != 32L ||
      !identical(
        names(csv_estimativas70),
        names(estimativas70)
      ) ||
      !identical(
        names(csv_estabilidade70),
        names(estabilidade70)
      )) {
    stop("Estrutura dos CSVs exportados incompatível.")
  }
  
  for (coluna70 in c(
    "razao_taxas",
    "IC95_inferior",
    "IC95_superior"
  )) {
    if (!iguais70(
      csv_estimativas70[[coluna70]],
      estimativas70[[coluna70]]
    )) {
      stop(
        "Diferença após exportação na coluna: ",
        coluna70
      )
    }
  }
  
  for (coluna70 in c("M3", "M4", "M5")) {
    if (!iguais70(
      csv_estabilidade70[[coluna70]],
      estabilidade70[[coluna70]]
    )) {
      stop(
        "Diferença após exportação na coluna: ",
        coluna70
      )
    }
  }
  
  writeLines(
    notas70,
    file.path(
      pasta_modelos70,
      "br_70_notas.txt"
    )
  )
  
  writeLines(
    capture.output(
      utils::sessionInfo()
    ),
    file.path(
      pasta_modelos70,
      "br_70_sessao.txt"
    )
  )
  
  message("3/3 — Exibindo resultados...")
  
  cat("\nCONFERÊNCIAS DA EXTRAÇÃO\n")
  
  exibir70(
    resultado70$conferencias
  )
  
  cat(
    "\nQ5 VERSUS Q1 — RAZÕES DE TAXAS E IC95%\n"
  )
  
  exibir70(
    estimativas70 |>
      dplyr::filter(
        comparacao == "Q5/Q1"
      ) |>
      dplyr::select(
        definicao,
        ano,
        especificacao,
        razao_taxas,
        IC95_inferior,
        IC95_superior
      ) |>
      dplyr::arrange(
        definicao,
        ano,
        especificacao
      )
  )
  
  cat(
    "\nESTABILIDADE DE TODOS OS CONTRASTES\n"
  )
  
  exibir70(
    estabilidade70
  )
  
  message(
    "\nEtapa 70 concluída.",
    "\n96 contrastes calculados e salvos.",
    "\nRDS e CSVs relidos e conferidos.",
    "\nArquivos dos modelos preservados.",
    "\nEstimativas e intervalos permanecem provisórios."
  )
  
  invisible(resultado70)
}

estabilidade70 <- executar_etapa70()