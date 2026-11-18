# ============================================================
# 78 — Conferir trajetórias dos municípios destacados
# Brasil, 2022–2025
#
# Seleção descritiva:
# cinco maiores contribuições ao erro absoluto em cada um
# dos dez grupos modelo-região-ano com maior erro agregado.
#
# Inclui os quatro anos dos municípios selecionados.
# Não exclui municípios e não ajusta modelos.
#
# Limite:
# reconcilia etapas 74 e 77, mas não audita CSVs originais.
# ============================================================

executar_etapa78 <- function(
    pasta_projeto = path.expand("~/desigualdades_dengue")
) {
  
  pasta_modelos <- file.path(
    pasta_projeto, "resultados", "modelos"
  )
  
  arquivo74 <- file.path(
    pasta_modelos, "etapa74",
    "br_74_preparacao_renda_continua.rds"
  )
  
  arquivo77 <- file.path(
    pasta_modelos, "etapa77",
    "br_77_calibracao_medias_concentracao_RC1.rds"
  )
  
  pasta78 <- file.path(pasta_modelos, "etapa78")
  
  entradas <- c(arquivo74, arquivo77)
  
  if (!all(file.exists(entradas))) {
    stop(
      "Arquivos ausentes:\n",
      paste(entradas[!file.exists(entradas)], collapse = "\n")
    )
  }
  
  hashes <- tools::md5sum(entradas)
  
  conferir <- function(x, y, descricao) {
    if (!isTRUE(all.equal(
      x, y,
      tolerance = 0,
      check.attributes = FALSE
    ))) {
      stop("Divergência: ", descricao)
    }
  }
  
  chave <- function(codigo, ano) {
    paste(as.character(codigo), as.character(ano), sep = "|")
  }
  
  chave_grupo <- function(d) {
    paste(d$modelo, d$regiao, d$ano, sep = "|")
  }
  
  message("1/4 — Lendo e conferindo as bases...")
  
  preparacao <- readRDS(arquivo74)
  resultado77 <- readRDS(arquivo77)
  
  base <- preparacao$base
  previsoes <- resultado77$previsoes_municipais
  calibracao <- resultado77$calibracao
  contribuicoes <- resultado77$top_municipios
  
  objetos <- list(
    base = base,
    previsoes = previsoes,
    calibracao = calibracao,
    contribuicoes = contribuicoes
  )
  
  if (!all(vapply(objetos, is.data.frame, logical(1)))) {
    stop("Uma das tabelas esperadas não foi encontrada.")
  }
  
  exigir <- function(d, colunas, nome) {
    faltantes <- setdiff(colunas, names(d))
    if (length(faltantes)) {
      stop(
        nome, ": colunas ausentes: ",
        paste(faltantes, collapse = ", ")
      )
    }
  }
  
  exigir(
    base,
    c(
      "municipio", "ano_fator", "regiao", "populacao",
      "casos_atual", "casos_restrito"
    ),
    "Base 74"
  )
  
  exigir(
    previsoes,
    c(
      "modelo", "codigo_ibge", "regiao", "ano",
      "populacao", "observado", "previsto"
    ),
    "Previsões 77"
  )
  
  exigir(
    calibracao,
    c("modelo", "regiao", "ano", "erro_direto"),
    "Calibração 77"
  )
  
  exigir(
    contribuicoes,
    c(
      "modelo", "regiao", "ano", "codigo_ibge",
      "posicao_erro_absoluto"
    ),
    "Contribuições 77"
  )
  
  referencia <- data.frame(
    codigo_ibge = as.character(base$municipio),
    ano = suppressWarnings(
      as.integer(as.character(base$ano_fator))
    ),
    regiao = as.character(base$regiao),
    populacao = as.numeric(base$populacao),
    casos_atual = as.numeric(base$casos_atual),
    casos_restrito = as.numeric(base$casos_restrito),
    stringsAsFactors = FALSE
  )
  
  if (
    anyNA(referencia) ||
    anyDuplicated(chave(referencia$codigo_ibge, referencia$ano))
  ) {
    stop("A referência tem ausências ou chaves duplicadas.")
  }
  
  if (
    !setequal(unique(referencia$ano), 2022:2025) ||
    any(table(referencia$codigo_ibge, referencia$ano) != 1L)
  ) {
    stop("Painel municipal incompleto ou anos inesperados.")
  }
  
  if (
    any(referencia$populacao <= 0) ||
    any(!is.finite(referencia$populacao))
  ) {
    stop("População inválida.")
  }
  
  for (coluna in c("casos_atual", "casos_restrito")) {
    x <- referencia[[coluna]]
    if (
      any(!is.finite(x)) ||
      any(x < 0) ||
      any(x != floor(x))
    ) {
      stop("Contagens inválidas: ", coluna)
    }
  }
  
  if (any(referencia$casos_restrito > referencia$casos_atual)) {
    stop("Contagem restrita maior que a contagem atual.")
  }
  
  modelos <- c("atual_RC1", "restrito_RC1")
  respostas <- c("casos_atual", "casos_restrito")
  
  if (!setequal(unique(previsoes$modelo), modelos)) {
    stop("Modelos diferentes dos esperados na etapa 77.")
  }
  
  conferencia <- list()
  
  for (j in seq_along(modelos)) {
    
    d <- previsoes[
      previsoes$modelo == modelos[j],
      ,
      drop = FALSE
    ]
    
    k <- chave(d$codigo_ibge, d$ano)
    kr <- chave(referencia$codigo_ibge, referencia$ano)
    
    if (
      anyDuplicated(k) ||
      nrow(d) != nrow(referencia) ||
      !setequal(k, kr)
    ) {
      stop(modelos[j], ": painel incompatível com a etapa 74.")
    }
    
    d <- d[match(kr, k), , drop = FALSE]
    
    conferir(
      as.numeric(d$observado),
      referencia[[respostas[j]]],
      paste(modelos[j], "contagens")
    )
    
    conferir(
      as.numeric(d$populacao),
      referencia$populacao,
      paste(modelos[j], "população")
    )
    
    conferir(
      as.character(d$regiao),
      referencia$regiao,
      paste(modelos[j], "região")
    )
    
    if (any(!is.finite(d$previsto)) || any(d$previsto < 0)) {
      stop(modelos[j], ": previsões inválidas.")
    }
    
    referencia[[paste0("previsto_", respostas[j])]] <-
      as.numeric(d$previsto)
    
    conferencia[[j]] <- data.frame(
      modelo = modelos[j],
      linhas_conferidas = nrow(d),
      contagens_identicas = TRUE,
      populacoes_identicas = TRUE,
      regioes_identicas = TRUE
    )
  }
  
  conferencia <- do.call(rbind, conferencia)
  
  message("2/4 — Selecionando os municípios e seus quatro anos...")
  
  grupos <- calibracao[
    order(
      -abs(calibracao$erro_direto),
      calibracao$modelo,
      calibracao$regiao,
      calibracao$ano
    ),
    ,
    drop = FALSE
  ]
  
  grupos <- utils::head(grupos, 10L)
  
  motivos <- contribuicoes[
    chave_grupo(contribuicoes) %in% chave_grupo(grupos) &
      contribuicoes$posicao_erro_absoluto <= 5L,
    ,
    drop = FALSE
  ]
  
  codigos <- sort(unique(as.character(motivos$codigo_ibge)))
  
  if (!length(codigos)) {
    stop("Nenhum município selecionado.")
  }
  
  trajetorias <- referencia[
    referencia$codigo_ibge %in% codigos,
    ,
    drop = FALSE
  ]
  
  trajetorias <- trajetorias[
    order(trajetorias$codigo_ibge, trajetorias$ano),
    ,
    drop = FALSE
  ]
  
  if (nrow(trajetorias) != 4L * length(codigos)) {
    stop("A seleção não contém quatro anos por município.")
  }
  
  trajetorias$taxa_atual_100mil <-
    1e5 * trajetorias$casos_atual / trajetorias$populacao
  
  trajetorias$taxa_restrita_100mil <-
    1e5 * trajetorias$casos_restrito / trajetorias$populacao
  
  trajetorias$percentual_restrito_no_atual <- ifelse(
    trajetorias$casos_atual > 0,
    100 * trajetorias$casos_restrito / trajetorias$casos_atual,
    NA_real_
  )
  
  trajetorias$erro_atual <-
    trajetorias$previsto_casos_atual - trajetorias$casos_atual
  
  trajetorias$erro_restrito <-
    trajetorias$previsto_casos_restrito -
    trajetorias$casos_restrito
  
  # Ressalvas já documentadas no projeto.
  # O rótulo não declara que exista erro naquela linha.
  trajetorias$ressalva <- "Sem sinalização específica nesta etapa"
  
  es <- substr(trajetorias$codigo_ibge, 1, 2) == "32"
  df <- substr(trajetorias$codigo_ibge, 1, 2) == "53"
  mt <- trajetorias$codigo_ibge %in% c(
    "5101837", "5106240", "5107925"
  )
  
  trajetorias$ressalva[es] <-
    "ES: cobertura da fonte nacional requer consideração"
  
  trajetorias$ressalva[df] <-
    "DF: compatibilização dos códigos de residência requer consideração"
  
  trajetorias$ressalva[mt] <-
    "MT: compatibilização territorial requer consideração"
  
  trajetorias$origem_csv_reconferida_nesta_etapa <- FALSE
  trajetorias$cobertura_temporal_csv_verificada_nesta_etapa <- FALSE
  
  message("3/4 — Calculando mudanças anuais e registrando pendências...")
  
  mudancas <- list()
  
  for (codigo in codigos) {
    
    d <- trajetorias[
      trajetorias$codigo_ibge == codigo,
      ,
      drop = FALSE
    ]
    
    anterior <- d[1:3, , drop = FALSE]
    seguinte <- d[2:4, , drop = FALSE]
    
    mudancas[[codigo]] <- data.frame(
      codigo_ibge = codigo,
      regiao = anterior$regiao,
      ano_inicial = anterior$ano,
      ano_final = seguinte$ano,
      atual_inicial = anterior$casos_atual,
      atual_final = seguinte$casos_atual,
      diferenca_atual = seguinte$casos_atual -
        anterior$casos_atual,
      variacao_atual_pct = ifelse(
        anterior$casos_atual > 0,
        100 * (
          seguinte$casos_atual / anterior$casos_atual - 1
        ),
        NA_real_
      ),
      restrito_inicial = anterior$casos_restrito,
      restrito_final = seguinte$casos_restrito,
      variacao_restrita_pct = ifelse(
        anterior$casos_restrito > 0,
        100 * (
          seguinte$casos_restrito /
            anterior$casos_restrito - 1
        ),
        NA_real_
      ),
      variacao_populacao_pct = 100 * (
        seguinte$populacao / anterior$populacao - 1
      ),
      stringsAsFactors = FALSE
    )
  }
  
  mudancas <- do.call(rbind, mudancas)
  rownames(mudancas) <- NULL
  
  pendencias <- data.frame(
    verificacao = c(
      "Reconciliação das etapas 74 e 77",
      "Recontagem nos CSVs de origem",
      "Cobertura temporal dos arquivos de 2022–2025",
      "Data de extração e atualização das fontes",
      "Ressalvas de ES, DF e mudanças territoriais"
    ),
    situacao = c(
      "Concluída",
      "Pendente",
      "Pendente nesta etapa",
      "Pendente nesta etapa",
      "Sinalizadas; não resolvidas nesta etapa"
    ),
    stringsAsFactors = FALSE
  )
  
  notas <- c(
    "Seleção dirigida pelos erros; não é amostra representativa.",
    "Nenhum município foi excluído da base analítica.",
    "Contagens reconciliadas entre dois arquivos derivados.",
    "Reconciliação interna não substitui auditoria da fonte original.",
    "Ausência de registros não comprova ausência de transmissão.",
    "Variação percentual não calculada quando o valor inicial é zero.",
    "Nomes municipais não atribuídos sem dicionário conferido.",
    "Nenhum modelo ajustado ou declarado final."
  )
  
  if (!identical(hashes, tools::md5sum(entradas))) {
    stop("Um arquivo de entrada mudou durante a execução.")
  }
  
  resultado <- list(
    conferencia = conferencia,
    grupos_selecionados = grupos,
    motivos_selecao = motivos,
    trajetorias = trajetorias,
    mudancas_anuais = mudancas,
    pendencias = pendencias,
    notas = notas,
    hashes_entrada = hashes,
    sessao = utils::sessionInfo()
  )
  
  message("4/4 — Salvando, relendo e exibindo os resultados...")
  
  dir.create(pasta78, recursive = TRUE, showWarnings = FALSE)
  
  arquivo_saida <- file.path(
    pasta78, "br_78_trajetorias_municipais_RC1.rds"
  )
  
  saveRDS(resultado, arquivo_saida)
  
  if (!identical(resultado, readRDS(arquivo_saida))) {
    stop("Falha na conferência do RDS.")
  }
  
  tabelas <- list(
    conferencia = conferencia,
    motivos_selecao = motivos,
    trajetorias = trajetorias,
    mudancas_anuais = mudancas,
    pendencias = pendencias
  )
  
  for (nome in names(tabelas)) {
    
    arquivo_csv <- file.path(
      pasta78, paste0("br_78_", nome, ".csv")
    )
    
    utils::write.csv(
      tabelas[[nome]],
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
      !identical(dim(relido), dim(tabelas[[nome]])) ||
      !identical(names(relido), names(tabelas[[nome]]))
    ) {
      stop("Falha estrutural no CSV: ", nome)
    }
  }
  
  cat("\nRECONCILIAÇÃO ENTRE ETAPAS 74 E 77\n")
  print(conferencia, row.names = FALSE)
  
  cat("\nMUNICÍPIOS SELECIONADOS:", length(codigos), "\n")
  
  cat("\nTRAJETÓRIAS DOS QUATRO ANOS\n")
  print(
    trajetorias[, c(
      "codigo_ibge", "regiao", "ano", "populacao",
      "casos_atual", "casos_restrito",
      "previsto_casos_atual", "previsto_casos_restrito"
    )],
    row.names = FALSE
  )
  
  cat("\nDEZ MAIORES MUDANÇAS ABSOLUTAS DE REGISTROS ATUAIS\n")
  print(
    utils::head(
      mudancas[
        order(-abs(mudancas$diferenca_atual)),
        ,
        drop = FALSE
      ],
      10L
    ),
    row.names = FALSE
  )
  
  cat("\nRESSALVAS IDENTIFICADAS NA SELEÇÃO\n")
  print(
    unique(trajetorias[
      trajetorias$ressalva !=
        "Sem sinalização específica nesta etapa",
      c("codigo_ibge", "ressalva"),
      drop = FALSE
    ]),
    row.names = FALSE
  )
  
  cat("\nSITUAÇÃO DAS VERIFICAÇÕES\n")
  print(pendencias, row.names = FALSE)
  
  message(
    "\nEtapa 78 concluída.",
    "\nTrajetórias organizadas e contagens internas reconciliadas.",
    "\nAuditoria dos CSVs originais permanece pendente.",
    "\nEntradas preservadas; nenhum modelo reajustado."
  )
  
  invisible(resultado)
}

trajetorias78 <- executar_etapa78()