# ============================================================
# 74 — Preparar análise com renda contínua
# Brasil, 2022–2025
#
# Especificação exploratória planejada:
# - Renda de 2022 em escala log2, centrada na mediana regional.
# - Associação da renda distinta por região e ano.
# - Ajuste populacional com a spline preservada da etapa 68.
# - Intercepto aleatório municipal.
# - Offset: log da população anual.
# - Família planejada: binomial negativa NB2, ligação log.
# - Dispersão planejada: ano + região.
# - Duas definições do numerador.
#
# Não ajusta modelos.
# Não altera contagens, quintis ou arquivos anteriores.
# ============================================================

executar_etapa74 <- function(
    projeto = path.expand("~/desigualdades_dengue")) {
  
  pacotes <- c("dplyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes)) {
    stop("Instale: ", paste(faltantes, collapse = ", "))
  }
  
  arquivo_base <- file.path(
    projeto, "resultados", "modelos", "etapa64",
    "br_64_base_modelos.rds"
  )
  
  arquivo_renda <- file.path(
    projeto, "resultados", "modelos", "etapa73",
    "br_73_distribuicao_renda_regiao_porte.rds"
  )
  
  arquivo_spline <- file.path(
    projeto, "resultados", "modelos", "etapa68",
    "br_68_especificacao_spline.rds"
  )
  
  entradas <- c(arquivo_base, arquivo_renda, arquivo_spline)
  
  if (!all(file.exists(entradas))) {
    stop(
      "Arquivo não encontrado:\n",
      paste(entradas[!file.exists(entradas)], collapse = "\n")
    )
  }
  
  hashes_antes <- tools::md5sum(entradas)
  
  message("1/4 — Conferindo a base e vinculando a renda contínua...")
  
  original <- readRDS(arquivo_base)
  resultado73 <- readRDS(arquivo_renda)
  especificacao_spline <- readRDS(arquivo_spline)
  
  campos <- c(
    "municipio", "ano", "regiao", "renda",
    "ano_fator", "populacao", "log_populacao",
    "casos_atual", "casos_restrito"
  )
  
  if (!is.data.frame(original) ||
      !all(campos %in% names(original))) {
    stop("A base da etapa 64 não tem a estrutura esperada.")
  }
  
  if (!is.list(resultado73) ||
      !"referencia_2022" %in% names(resultado73)) {
    stop("Referência municipal não encontrada no resultado da etapa 73.")
  }
  
  referencia <- resultado73$referencia_2022
  
  campos_ref <- c(
    "municipio", "regiao", "quintil_nacional",
    "populacao", "renda_pc_media_2022"
  )
  
  if (!all(campos_ref %in% names(referencia))) {
    stop("Campos necessários ausentes na referência da etapa 73.")
  }
  
  codigos <- as.character(original$municipio)
  anos <- suppressWarnings(as.integer(as.character(original$ano)))
  
  if (nrow(original) != 22280L ||
      anyNA(original[, campos]) ||
      anyNA(anos) ||
      !setequal(unique(anos), 2022:2025) ||
      anyDuplicated(data.frame(municipio = codigos, ano = anos))) {
    stop("Problema na estrutura do painel original.")
  }
  
  if (length(unique(codigos)) != 5570L ||
      any(table(codigos) != 4L)) {
    stop("O painel não contém 5.570 municípios com quatro observações.")
  }
  
  for (campo in c(
    "populacao", "log_populacao", "casos_atual", "casos_restrito"
  )) {
    if (!is.numeric(original[[campo]]) ||
        any(!is.finite(original[[campo]]))) {
      stop("Campo numérico inválido: ", campo)
    }
  }
  
  if (any(original$populacao <= 0) ||
      any(original$casos_atual < 0) ||
      any(original$casos_restrito < 0) ||
      any(original$casos_restrito > original$casos_atual) ||
      !isTRUE(all.equal(
        original$log_populacao,
        log(original$populacao),
        check.attributes = FALSE
      ))) {
    stop("Inconsistência nas contagens, população ou offset.")
  }
  
  for (campo in c("municipio", "renda", "regiao", "ano_fator")) {
    if (!is.factor(original[[campo]])) {
      stop("Campo deveria estar como fator: ", campo)
    }
  }
  
  if (!identical(as.character(original$ano_fator), as.character(anos))) {
    stop("Ano e ano_fator não correspondem.")
  }
  
  referencia$municipio <- as.character(referencia$municipio)
  
  if (nrow(referencia) != 5570L ||
      anyDuplicated(referencia$municipio) ||
      !setequal(referencia$municipio, codigos)) {
    stop("Referência de renda incompatível com o painel.")
  }
  
  indice <- match(codigos, referencia$municipio)
  
  if (anyNA(indice)) {
    stop("Município sem correspondência na referência.")
  }
  
  if (!identical(
    as.character(original$regiao),
    as.character(referencia$regiao[indice])
  ) ||
  !identical(
    as.character(original$renda),
    as.character(referencia$quintil_nacional[indice])
  )) {
    stop("Região ou quintil diverge entre as etapas 64 e 73.")
  }
  
  linhas2022 <- anos == 2022L
  
  if (!isTRUE(all.equal(
    original$populacao[linhas2022],
    referencia$populacao[indice[linhas2022]],
    check.attributes = FALSE
  ))) {
    stop("População de 2022 diverge entre as bases.")
  }
  
  renda <- referencia$renda_pc_media_2022
  
  if (!is.numeric(renda) ||
      anyNA(renda) ||
      any(!is.finite(renda)) ||
      any(renda <= 0)) {
    stop("Renda contínua inválida.")
  }
  
  # Cada município contribui uma vez para a mediana regional.
  centros <- referencia |>
    dplyr::group_by(regiao) |>
    dplyr::summarise(
      municipios = dplyr::n(),
      renda_mediana_2022 = stats::median(renda_pc_media_2022),
      .groups = "drop"
    )
  
  novas_colunas <- c(
    "renda_continua_2022", "renda_log2_c",
    "pop_s1", "pop_s2", "pop_s3"
  )
  
  if (any(novas_colunas %in% names(original))) {
    stop("A base original já contém colunas previstas para esta etapa.")
  }
  
  base <- original
  
  base$renda_continua_2022 <- renda[indice]
  
  centro_por_linha <- centros$renda_mediana_2022[
    match(as.character(base$regiao), as.character(centros$regiao))
  ]
  
  if (anyNA(centro_por_linha)) {
    stop("Falha na identificação da mediana regional.")
  }
  
  base$renda_log2_c <- log2(
    base$renda_continua_2022 / centro_por_linha
  )
  
  message("2/4 — Reconstruindo a spline populacional preservada...")
  
  campos_spline <- c("nos", "limites", "intercept")
  
  if (!all(campos_spline %in% names(especificacao_spline))) {
    stop("Metadados da spline incompletos. Não serão recriados por suposição.")
  }
  
  spline <- splines::ns(
    base$log_populacao,
    knots = especificacao_spline$nos,
    Boundary.knots = especificacao_spline$limites,
    intercept = especificacao_spline$intercept
  )
  
  if (ncol(spline) != 3L || any(!is.finite(spline))) {
    stop("Spline reconstruída diferente da estrutura esperada.")
  }
  
  base$pop_s1 <- as.numeric(spline[, 1])
  base$pop_s2 <- as.numeric(spline[, 2])
  base$pop_s3 <- as.numeric(spline[, 3])
  
  message("3/4 — Registrando a especificação e conferindo as matrizes...")
  
  # Inclinações da renda específicas para região e ano.
  # Ajuste populacional por ano, compartilhado entre regiões.
  texto_media <- paste(
    "renda_log2_c * regiao * ano_fator +",
    "(pop_s1 + pop_s2 + pop_s3) * ano_fator"
  )
  
  formula_fixa <- stats::as.formula(
    paste("~", texto_media),
    env = baseenv()
  )
  
  formulas_modelos <- list(
    atual = paste(
      "casos_atual ~", texto_media,
      "+ offset(log_populacao) + (1 | municipio)"
    ),
    restrito = paste(
      "casos_restrito ~", texto_media,
      "+ offset(log_populacao) + (1 | municipio)"
    )
  )
  
  formula_dispersao <- ~ ano_fator + regiao
  
  X <- stats::model.matrix(formula_fixa, data = base)
  Z <- stats::model.matrix(formula_dispersao, data = base)
  
  conferencia_matrizes <- tibble::tibble(
    componente = c("Média — efeitos fixos", "Dispersão"),
    linhas = c(nrow(X), nrow(Z)),
    colunas = c(ncol(X), ncol(Z)),
    posto = c(qr(X)$rank, qr(Z)$rank)
  ) |>
    dplyr::mutate(posto_completo = posto == colunas)
  
  if (any(!is.finite(X)) ||
      any(!is.finite(Z)) ||
      any(!conferencia_matrizes$posto_completo)) {
    stop("Matriz inválida ou com dependência linear exata.")
  }
  
  # Preserva valores, classes e ordem de todas as colunas anteriores.
  for (campo in names(original)) {
    if (!identical(original[[campo]], base[[campo]])) {
      stop("Coluna original modificada: ", campo)
    }
  }
  
  cobertura <- tibble::tibble(
    ano = anos,
    municipio = codigos,
    populacao = base$populacao,
    atual = base$casos_atual,
    restrito = base$casos_restrito
  ) |>
    dplyr::group_by(ano) |>
    dplyr::summarise(
      municipios = dplyr::n_distinct(municipio),
      populacao = sum(populacao),
      registros_atual = sum(atual),
      registros_restrito = sum(restrito),
      .groups = "drop"
    )
  
  notas <- c(
    "Especificação exploratória; nenhum modelo ajustado nesta etapa.",
    "Renda de 2022 fixa nos quatro anos.",
    "Transformação: log2(renda / mediana regional de 2022).",
    "A centralização é uma reparametrização; não cria sobreposição.",
    "Associação log-linear na renda transformada, por região e ano.",
    "A forma funcional da renda precisará ser avaliada.",
    "Uma unidade em log2 corresponde a duplicação da renda.",
    "Isso não autoriza interpretar duplicações fora do suporte observado.",
    "Não foi definido um contraste nacional único de renda.",
    "Spline populacional preservada da etapa 68.",
    "A curva populacional varia por ano e é compartilhada entre regiões.",
    "Essa estrutura de ajuste populacional também é uma hipótese.",
    "Família planejada: NB2, ligação log; REML = FALSE.",
    "Dispersão planejada: ano_fator + regiao; ziformula = ~0.",
    "Intercepto aleatório municipal e offset log da população anual.",
    "Posto completo não comprova comparabilidade nem adequação estatística.",
    "As duas definições do numerador serão analisadas separadamente.",
    "Nenhuma informação de dengue foi usada para definir a transformação.",
    "Permanecem as limitações de cobertura, território e dependência residual.",
    "A análise não identifica efeito causal nem associação individual."
  )
  
  resultado <- list(
    base = base,
    centros_regionais = centros,
    formulas_modelos = formulas_modelos,
    formula_fixa_texto = paste("~", texto_media),
    formula_dispersao_texto = "~ ano_fator + regiao",
    familia = "nbinom2",
    ligacao = "log",
    ziformula = "~0",
    REML = FALSE,
    spline = especificacao_spline,
    conferencia_matrizes = conferencia_matrizes,
    cobertura = cobertura,
    notas = notas,
    hashes_entrada = hashes_antes
  )
  
  if (!identical(hashes_antes, tools::md5sum(entradas))) {
    stop("Algum arquivo de entrada foi alterado.")
  }
  
  message("4/4 — Salvando e conferindo a preparação...")
  
  pasta_saida <- file.path(
    projeto, "resultados", "modelos", "etapa74"
  )
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  
  arquivo_saida <- file.path(
    pasta_saida, "br_74_preparacao_renda_continua.rds"
  )
  
  saveRDS(resultado, arquivo_saida)
  
  if (!identical(resultado, readRDS(arquivo_saida))) {
    stop("Falha na conferência do RDS salvo.")
  }
  
  writeLines(
    c(
      "ESPECIFICAÇÃO PLANEJADA",
      "",
      "Numerador atual:",
      formulas_modelos$atual,
      "",
      "Numerador restrito:",
      formulas_modelos$restrito,
      "",
      "Dispersão: ~ ano_fator + regiao",
      "",
      notas
    ),
    file.path(pasta_saida, "br_74_especificacao.txt"),
    useBytes = TRUE
  )
  
  capture.output(
    sessionInfo(),
    file = file.path(pasta_saida, "br_74_sessionInfo.txt")
  )
  
  cat("\nMEDIANAS REGIONAIS USADAS NA CENTRALIZAÇÃO\n")
  print(centros, n = Inf, width = Inf)
  
  cat("\nCONFERÊNCIA DAS MATRIZES\n")
  print(conferencia_matrizes, n = Inf, width = Inf)
  
  cat("\nCOBERTURA E CONTAGENS PRESERVADAS\n")
  print(cobertura, n = Inf, width = Inf)
  
  cat("\nFÓRMULA PLANEJADA — NUMERADOR ATUAL\n")
  cat(formulas_modelos$atual, "\n")
  
  message(
    "\nEtapa 74 concluída.",
    "\nBase com renda contínua e especificação salvas e relidas.",
    "\nColunas originais e arquivos de entrada preservados.",
    "\nNenhum modelo ajustado; nenhuma nova estimativa calculada."
  )
  
  invisible(resultado)
}

preparacao74 <- executar_etapa74()