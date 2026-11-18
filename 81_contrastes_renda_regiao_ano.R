# ============================================================
# 81 — Contrastes de renda por região e ano
# VERSÃO CORRIGIDA — sem conflito entre objeto e coluna "modelo"
#
# RC1: P75 versus P25 regional da renda municipal de 2022.
# Percentis fixos nos quatro anos, sem ponderação populacional.
#
# Não ajusta modelos nem modifica os arquivos de entrada.
# IC95% pontuais de Wald. Resultados permanecem provisórios.
# ============================================================

executar_etapa81 <- function(
    projeto = path.expand("~/desigualdades_dengue")) {
  
  pacotes <- c("glmmTMB", "dplyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes)) {
    stop("Instale: ", paste(faltantes, collapse = ", "))
  }
  
  igual <- function(a, b, tolerancia = 1e-8) {
    isTRUE(all.equal(
      a, b, tolerance = tolerancia,
      check.attributes = FALSE
    ))
  }
  
  mesma_formula <- function(a, b) {
    texto <- function(x) {
      paste(deparse(x, width.cutoff = 500L), collapse = "")
    }
    identical(texto(a), texto(b))
  }
  
  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  arquivo_preparacao <- file.path(
    projeto, "resultados", "modelos", "etapa74",
    "br_74_preparacao_renda_continua.rds"
  )
  
  arquivos_modelos <- c(
    atual = file.path(
      projeto, "resultados", "modelos", "etapa75",
      "br_75_modelo_atual_RC1.rds"
    ),
    restrito = file.path(
      projeto, "resultados", "modelos", "etapa75",
      "br_75_modelo_restrito_RC1.rds"
    )
  )
  
  entradas <- c(arquivo_preparacao, unname(arquivos_modelos))
  
  if (!all(file.exists(entradas))) {
    stop(
      "Arquivo não encontrado:\n",
      paste(entradas[!file.exists(entradas)], collapse = "\n")
    )
  }
  
  hashes_antes <- tools::md5sum(entradas)
  
  message("1/4 — Conferindo a preparação e os percentis regionais...")
  
  preparacao <- readRDS(arquivo_preparacao)
  
  campos_preparacao <- c(
    "base", "centros_regionais", "formulas_modelos",
    "formula_fixa_texto", "formula_dispersao_texto",
    "familia", "ligacao", "ziformula", "REML"
  )
  
  if (!is.list(preparacao) ||
      !all(campos_preparacao %in% names(preparacao))) {
    stop("Preparação da etapa 74 incompleta.")
  }
  
  base <- preparacao$base
  
  campos <- c(
    "municipio", "ano", "ano_fator", "regiao",
    "populacao", "log_populacao",
    "renda_continua_2022", "renda_log2_c",
    "pop_s1", "pop_s2", "pop_s3",
    "casos_atual", "casos_restrito"
  )
  
  if (!is.data.frame(base) ||
      !all(campos %in% names(base)) ||
      nrow(base) != 22280L ||
      anyNA(base[, campos])) {
    stop("Base incompatível com o painel esperado.")
  }
  
  codigos <- as.character(base$municipio)
  anos <- as.character(base$ano)
  
  if (length(unique(codigos)) != 5570L ||
      any(table(codigos) != 4L) ||
      anyDuplicated(data.frame(municipio = codigos, ano = anos)) ||
      !setequal(anos, as.character(2022:2025)) ||
      !identical(anos, as.character(base$ano_fator))) {
    stop("Inconsistência nas chaves ou anos do painel.")
  }
  
  for (campo in c("municipio", "regiao", "ano_fator")) {
    if (!is.factor(base[[campo]])) {
      stop("Campo deveria ser fator: ", campo)
    }
  }
  
  numericos <- c(
    "populacao", "log_populacao", "renda_continua_2022",
    "renda_log2_c", "pop_s1", "pop_s2", "pop_s3",
    "casos_atual", "casos_restrito"
  )
  
  for (campo in numericos) {
    if (!is.numeric(base[[campo]]) ||
        any(!is.finite(base[[campo]]))) {
      stop("Campo numérico inválido: ", campo)
    }
  }
  
  if (any(base$populacao <= 0) ||
      any(base$renda_continua_2022 <= 0) ||
      any(base$casos_atual < 0) ||
      any(base$casos_restrito < 0) ||
      any(base$casos_restrito > base$casos_atual) ||
      !igual(base$log_populacao, log(base$populacao))) {
    stop("Inconsistência nas contagens, renda, população ou offset.")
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
      !setequal(
        names(preparacao$formulas_modelos),
        c("atual", "restrito")
      )) {
    stop("Especificação diferente da prevista para RC1.")
  }
  
  referencia <- base[anos == "2022", , drop = FALSE]
  
  if (nrow(referencia) != 5570L ||
      anyDuplicated(as.character(referencia$municipio))) {
    stop("Referência de 2022 inválida.")
  }
  
  indice_ref <- match(codigos, as.character(referencia$municipio))
  
  if (anyNA(indice_ref) ||
      !igual(
        base$renda_continua_2022,
        referencia$renda_continua_2022[indice_ref]
      ) ||
      !identical(
        as.character(base$regiao),
        as.character(referencia$regiao[indice_ref])
      )) {
    stop("Renda ou região não está fixa por município.")
  }
  
  centros <- preparacao$centros_regionais
  regioes <- levels(base$regiao)
  
  if (!is.data.frame(centros) ||
      !all(c("regiao", "renda_mediana_2022") %in% names(centros)) ||
      anyDuplicated(as.character(centros$regiao)) ||
      length(regioes) != 5L ||
      !setequal(regioes, as.character(centros$regiao))) {
    stop("Centros regionais incompatíveis.")
  }
  
  percentis <- dplyr::bind_rows(lapply(regioes, function(r) {
    
    valores <- referencia$renda_continua_2022[
      as.character(referencia$regiao) == r
    ]
    
    q <- stats::quantile(
      valores, c(0.25, 0.50, 0.75),
      names = FALSE, type = 7
    )
    
    centro_salvo <- centros$renda_mediana_2022[
      as.character(centros$regiao) == r
    ]
    
    if (length(centro_salvo) != 1L ||
        !igual(q[2], centro_salvo) ||
        q[1] <= 0 || q[3] <= q[1]) {
      stop("Mediana ou percentis inválidos: ", r)
    }
    
    tibble::tibble(
      regiao = r,
      municipios_referencia = length(valores),
      renda_minima = min(valores),
      renda_p25 = q[1],
      renda_mediana = q[2],
      renda_p75 = q[3],
      renda_maxima = max(valores),
      razao_rendas_p75_p25 = q[3] / q[1],
      incremento_log2 = log2(q[3] / q[1])
    )
  }))
  
  centro_por_linha <- percentis$renda_mediana[
    match(as.character(base$regiao), percentis$regiao)
  ]
  
  if (!igual(
    base$renda_log2_c,
    log2(base$renda_continua_2022 / centro_por_linha)
  )) {
    stop("Centralização da renda diferente da registrada.")
  }
  
  formula_fixa <- stats::as.formula(
    preparacao$formula_fixa_texto
  )
  
  formula_disp <- stats::as.formula(
    preparacao$formula_dispersao_texto
  )
  
  message("2/4 — Conferindo modelos e calculando os contrastes...")
  
  estimativas_lista <- list()
  conferencias_lista <- list()
  matrizes_contrastes <- list()
  
  for (definicao in names(arquivos_modelos)) {
    
    nome_modelo <- paste0(definicao, "_RC1")
    message("   Modelo: ", nome_modelo)
    
    # Nome diferente da coluna "modelo" usada nas tabelas.
    ajuste <- readRDS(arquivos_modelos[[definicao]])
    
    if (!inherits(ajuste, "glmmTMB") || !is.list(ajuste)) {
      stop("Objeto não é uma lista glmmTMB: ", nome_modelo)
    }
    
    if (!is.list(ajuste$fit) || !is.list(ajuste$sdr)) {
      stop("Componentes fit/sdr incompatíveis: ", nome_modelo)
    }
    
    # Extrai antes de construir qualquer tabela.
    convergencia_ajuste <- ajuste$fit$convergence
    hessiana_ajuste <- isTRUE(ajuste$sdr$pdHess)
    
    if (!isTRUE(convergencia_ajuste == 0) || !hessiana_ajuste) {
      stop("Convergência ou Hessiana inadequada: ", nome_modelo)
    }
    
    familia_ajuste <- stats::family(ajuste)
    
    if (familia_ajuste$family != "nbinom2" ||
        familia_ajuste$link != "log") {
      stop("Família ou ligação inesperada: ", nome_modelo)
    }
    
    formula_esperada <- stats::as.formula(
      preparacao$formulas_modelos[[definicao]]
    )
    
    if (!mesma_formula(
      stats::formula(ajuste, component = "cond"),
      formula_esperada
    ) ||
    !mesma_formula(
      stats::formula(ajuste, component = "disp"),
      formula_disp
    ) ||
    !mesma_formula(
      stats::formula(ajuste, component = "zi"), ~0
    )) {
      stop("Fórmulas incompatíveis: ", nome_modelo)
    }
    
    resposta <- paste0("casos_", definicao)
    mf <- stats::model.frame(ajuste)
    
    if (nrow(mf) != nrow(base) ||
        !igual(
          as.numeric(stats::model.response(mf)),
          base[[resposta]]
        ) ||
        !igual(
          as.numeric(stats::model.offset(mf)),
          base$log_populacao
        )) {
      stop("Resposta ou offset diferente da preparação.")
    }
    
    for (campo in c("municipio", "regiao", "ano_fator")) {
      if (!campo %in% names(mf) ||
          !identical(
            as.character(mf[[campo]]),
            as.character(base[[campo]])
          )) {
        stop("Desalinhamento do modelo em: ", campo)
      }
    }
    
    for (campo in c(
      "renda_log2_c", "pop_s1", "pop_s2", "pop_s3"
    )) {
      if (!campo %in% names(mf) ||
          !igual(mf[[campo]], base[[campo]])) {
        stop("Covariável diferente da preparação: ", campo)
      }
    }
    
    X_ajuste <- as.matrix(
      stats::model.matrix(ajuste, component = "cond")
    )
    
    contrastes_fatores <- attr(X_ajuste, "contrasts")
    
    construir_X <- function(dados) {
      stats::model.matrix(
        formula_fixa,
        data = dados,
        contrasts.arg = contrastes_fatores
      )
    }
    
    X_reconstruida <- construir_X(base)
    
    if (!identical(
      colnames(X_ajuste), colnames(X_reconstruida)
    ) ||
    !igual(unname(X_ajuste), unname(X_reconstruida)) ||
    qr(X_reconstruida)$rank != ncol(X_reconstruida)) {
      stop("Matriz fixa não reconstruída corretamente.")
    }
    
    beta <- glmmTMB::fixef(ajuste)$cond
    V <- as.matrix(stats::vcov(ajuste)$cond)
    
    if (!identical(names(beta), colnames(X_ajuste)) ||
        !setequal(rownames(V), names(beta)) ||
        !setequal(colnames(V), names(beta)) ||
        any(!is.finite(beta)) ||
        any(!is.finite(V))) {
      stop("Coeficientes ou covariância incompatíveis.")
    }
    
    V <- V[names(beta), names(beta), drop = FALSE]
    
    if (!igual(V, t(V)) || any(diag(V) <= 0)) {
      stop("Matriz de covariância inválida.")
    }
    
    linhas_resultado <- list()
    linhas_L <- list()
    contador <- 0L
    
    for (r in regioes) {
      for (ano_alvo in 2022:2025) {
        
        p <- percentis[percentis$regiao == r, , drop = FALSE]
        
        idx <- which(
          as.character(base$regiao) == r &
            anos == as.character(ano_alvo)
        )
        
        if (!length(idx)) {
          stop("Combinação sem observações: ", r, "/", ano_alvo)
        }
        
        # Mantém as demais covariáveis iguais nas duas linhas.
        novo <- base[rep(idx[1], 2L), , drop = FALSE]
        
        novo$renda_continua_2022 <- c(p$renda_p25, p$renda_p75)
        novo$renda_log2_c <- log2(
          novo$renda_continua_2022 / p$renda_mediana
        )
        
        X_novo <- construir_X(novo)
        
        if (!identical(colnames(X_novo), names(beta))) {
          stop("Colunas incompatíveis na matriz do contraste.")
        }
        
        L <- X_novo[2, ] - X_novo[1, ]
        
        termos_renda <- grepl(
          "renda_log2_c", names(beta), fixed = TRUE
        )
        
        if (any(abs(L[!termos_renda]) > 1e-10)) {
          stop("Termos sem renda não se cancelaram.")
        }
        
        # Confere o mesmo contraste usando outra linha da célula.
        outro <- base[rep(tail(idx, 1L), 2L), , drop = FALSE]
        outro$renda_continua_2022 <- novo$renda_continua_2022
        outro$renda_log2_c <- novo$renda_log2_c
        
        X_outro <- construir_X(outro)
        L_outro <- X_outro[2, ] - X_outro[1, ]
        
        if (!igual(L, L_outro)) {
          stop("Contraste depende de covariáveis não canceladas.")
        }
        
        log_RT <- as.numeric(sum(L * beta))
        variancia <- as.numeric(crossprod(L, V %*% L))
        
        if (!is.finite(log_RT) ||
            !is.finite(variancia) ||
            variancia <= 0) {
          stop("Estimativa ou variância inválida.")
        }
        
        erro_padrao <- sqrt(variancia)
        z <- stats::qnorm(0.975)
        
        valores <- exp(c(
          log_RT,
          log_RT - z * erro_padrao,
          log_RT + z * erro_padrao
        ))
        
        if (any(!is.finite(valores)) || any(valores <= 0)) {
          stop("Razão de taxas ou intervalo inválido.")
        }
        
        contador <- contador + 1L
        
        linhas_resultado[[contador]] <- tibble::tibble(
          modelo = nome_modelo,
          definicao = definicao,
          regiao = r,
          ano = ano_alvo,
          comparacao = "P75/P25 regional",
          municipios_referencia = p$municipios_referencia,
          renda_p25 = p$renda_p25,
          renda_p75 = p$renda_p75,
          razao_rendas = p$razao_rendas_p75_p25,
          incremento_log2 = p$incremento_log2,
          log_razao_taxas = log_RT,
          erro_padrao_log_RT = erro_padrao,
          razao_taxas = valores[1],
          IC95_inferior = valores[2],
          IC95_superior = valores[3]
        )
        
        chave <- paste(r, ano_alvo, sep = " | ")
        linhas_L[[chave]] <- L
      }
    }
    
    estimativas_lista[[nome_modelo]] <-
      dplyr::bind_rows(linhas_resultado)
    
    matrizes_contrastes[[nome_modelo]] <-
      do.call(rbind, linhas_L)
    
    # Correção: nenhuma referência a objeto chamado "modelo".
    conferencias_lista[[nome_modelo]] <- tibble::tibble(
      modelo = nome_modelo,
      observacoes = nrow(mf),
      convergencia = convergencia_ajuste,
      hessiana_positiva = hessiana_ajuste,
      matriz_reconstruida_conferida = TRUE,
      contrastes_calculados = contador
    )
    
    rm(ajuste)
    invisible(gc())
  }
  
  estimativas <- dplyr::bind_rows(estimativas_lista)
  conferencias <- dplyr::bind_rows(conferencias_lista)
  
  if (nrow(estimativas) != 40L ||
      anyDuplicated(
        estimativas[, c("definicao", "regiao", "ano")]
      )) {
    stop("Número ou identificação dos contrastes incorreto.")
  }
  
  message("3/4 — Comparando numeradores e conferindo preservação...")
  
  atual <- estimativas |>
    dplyr::filter(definicao == "atual") |>
    dplyr::select(
      regiao, ano, renda_p25, renda_p75,
      RT_atual = razao_taxas,
      inferior_atual = IC95_inferior,
      superior_atual = IC95_superior
    )
  
  restrito <- estimativas |>
    dplyr::filter(definicao == "restrito") |>
    dplyr::select(
      regiao, ano,
      RT_restrita = razao_taxas,
      inferior_restrita = IC95_inferior,
      superior_restrita = IC95_superior
    )
  
  comparacao <- dplyr::left_join(
    atual, restrito, by = c("regiao", "ano")
  ) |>
    dplyr::mutate(
      mudanca_percentual_RT = 100 * (RT_restrita / RT_atual - 1)
    )
  
  if (nrow(comparacao) != 20L || anyNA(comparacao)) {
    stop("Comparação entre numeradores incompleta.")
  }
  
  if (!identical(hashes_antes, tools::md5sum(entradas))) {
    stop("Algum arquivo de entrada foi alterado.")
  }
  
  notas <- c(
    "Análise exploratória; nenhum modelo declarado final.",
    "Nenhum modelo ajustado ou atualizado nesta etapa.",
    "Contraste: P75 versus P25 da renda municipal por região.",
    "Percentis municipais de 2022 fixos nos quatro anos.",
    "Percentis sem ponderação populacional; quantile(type = 7).",
    "Percentis interpolados podem não coincidir com um município específico.",
    "São percentis da renda média municipal, não da renda individual.",
    "Cada região tem valores e amplitudes de renda próprios.",
    "RT entre regiões não representa necessariamente o mesmo incremento de renda.",
    "Contraste condicional do RC1, mantendo demais covariáveis iguais.",
    "Cálculo: exp(L beta); variância de L beta = L V L'.",
    "Offset e intercepto municipal se cancelam neste contraste.",
    "Não é uma razão de taxas brutas ou padronizadas marginalmente.",
    "IC95% pontuais de Wald, sem correção por multiplicidade.",
    "ICs dependem da especificação e covariância dos modelos.",
    "ICs não corrigem má especificação ou dependência residual não modelada.",
    "Percentis de referência tratados como fixos.",
    "Suporte marginal da renda não garante suporte conjunto das covariáveis.",
    "RC1 pressupõe associação log-linear na renda log2 em cada região-ano.",
    "Comparação entre numeradores descritiva, sem teste de diferença.",
    "Os dois numeradores usam registros relacionados; não são independentes.",
    "Nenhuma interpretação causal ou individual é autorizada.",
    "Permanecem limitações de cobertura e compatibilização territorial."
  )
  
  resultado <- list(
    percentis_regionais = percentis,
    estimativas = estimativas,
    comparacao_numeradores = comparacao,
    conferencias = conferencias,
    matrizes_contrastes = matrizes_contrastes,
    notas = notas,
    hashes_entrada = hashes_antes,
    versoes = vapply(
      pacotes,
      function(p) as.character(utils::packageVersion(p)),
      character(1)
    ),
    sessao = utils::sessionInfo()
  )
  
  message("4/4 — Salvando, relendo e exibindo os resultados...")
  
  pasta_saida <- file.path(
    projeto, "resultados", "modelos", "etapa81"
  )
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  
  arquivo_saida <- file.path(
    pasta_saida, "br_81_contrastes_renda_regiao_ano.rds"
  )
  
  saveRDS(resultado, arquivo_saida)
  
  if (!identical(resultado, readRDS(arquivo_saida))) {
    stop("Falha na releitura do RDS.")
  }
  
  tabelas <- list(
    percentis_regionais = percentis,
    estimativas = estimativas,
    comparacao_numeradores = comparacao,
    conferencias = conferencias
  )
  
  for (nome_tabela in names(tabelas)) {
    
    caminho <- file.path(
      pasta_saida, paste0("br_81_", nome_tabela, ".csv")
    )
    
    utils::write.csv2(
      tabelas[[nome_tabela]], caminho,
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
    
    if (nrow(relida) != nrow(tabelas[[nome_tabela]]) ||
        !identical(names(relida), names(tabelas[[nome_tabela]]))) {
      stop("Falha na estrutura do CSV: ", caminho)
    }
  }
  
  writeLines(
    notas,
    file.path(pasta_saida, "br_81_notas.txt"),
    useBytes = TRUE
  )
  
  if (!identical(hashes_antes, tools::md5sum(entradas))) {
    stop("Arquivo de entrada alterado durante a execução.")
  }
  
  cat("\nRENDAS COMPARADAS — REFERÊNCIA MUNICIPAL DE 2022\n")
  mostrar(percentis)
  
  cat("\nCONFERÊNCIAS DA EXTRAÇÃO\n")
  mostrar(conferencias)
  
  cat("\nRAZÕES DE TAXAS — P75 VERSUS P25 REGIONAL\n")
  mostrar(
    estimativas |>
      dplyr::select(
        definicao, regiao, ano,
        razao_taxas, IC95_inferior, IC95_superior
      )
  )
  
  cat("\nCOMPARAÇÃO DESCRITIVA ENTRE NUMERADORES\n")
  mostrar(comparacao)
  
  message(
    "\nEtapa 81 concluída.",
    "\n40 contrastes calculados e salvos.",
    "\nRDS relido e estrutura dos CSVs conferida.",
    "\nBase e modelos anteriores preservados.",
    "\nEstimativas e intervalos permanecem provisórios."
  )
  
  invisible(resultado)
}

contrastes81 <- executar_etapa81()