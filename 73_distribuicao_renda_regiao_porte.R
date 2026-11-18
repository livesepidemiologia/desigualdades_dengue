# ============================================================
# 73 — Distribuição da renda por região e porte populacional
# Referência: 2022
#
# Objetivo:
# Descrever a variação da renda dentro de contextos geográficos
# e populacionais, antes de definir novas comparações ajustadas.
#
# Não utiliza o desfecho para selecionar municípios.
# Não ajusta modelos, não exclui registros da base original.
# Não redefine os quintis nacionais.
# ============================================================

executar_etapa73 <- function(
    projeto = path.expand("~/desigualdades_dengue")) {
  
  pacotes <- c("dplyr", "tidyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0L) {
    stop("Instale: ", paste(faltantes, collapse = ", "))
  }
  
  arquivo_modelos <- file.path(
    projeto, "resultados", "modelos", "etapa64",
    "br_64_base_modelos.rds"
  )
  
  arquivo_indicadores <- file.path(
    projeto, "dados_tratados", "integracao_nacional",
    "br_55_base_nacional_indicadores_2022_2025.rds"
  )
  
  entradas <- c(arquivo_modelos, arquivo_indicadores)
  
  if (!all(file.exists(entradas))) {
    stop(
      "Arquivo não encontrado: ",
      paste(entradas[!file.exists(entradas)], collapse = "\n")
    )
  }
  
  hashes_antes <- tools::md5sum(entradas)
  
  message("1/4 — Lendo as bases e conferindo a renda de referência...")
  
  modelos <- readRDS(arquivo_modelos)
  indicadores <- readRDS(arquivo_indicadores)
  
  campos_modelos <- c(
    "municipio", "ano", "regiao", "renda", "populacao"
  )
  
  campos_indicadores <- c(
    "codigo_ibge", "ano", "renda_pc_media_2022"
  )
  
  if (!all(campos_modelos %in% names(modelos))) {
    stop(
      "Campos ausentes na base dos modelos: ",
      paste(setdiff(campos_modelos, names(modelos)), collapse = ", ")
    )
  }
  
  if (!all(campos_indicadores %in% names(indicadores))) {
    stop(
      "Campos ausentes na base de indicadores: ",
      paste(
        setdiff(campos_indicadores, names(indicadores)),
        collapse = ", "
      )
    )
  }
  
  # Apenas variáveis contextuais são utilizadas nesta etapa.
  referencia <- tibble::as_tibble(modelos[, campos_modelos]) |>
    dplyr::mutate(
      municipio = as.character(municipio),
      ano = suppressWarnings(as.integer(as.character(ano))),
      regiao = as.character(regiao),
      quintil_nacional = as.character(renda)
    ) |>
    dplyr::filter(ano == 2022L) |>
    dplyr::select(
      municipio, regiao, quintil_nacional, populacao
    )
  
  renda_referencia <- tibble::as_tibble(
    indicadores[, campos_indicadores]
  ) |>
    dplyr::mutate(
      codigo_ibge = as.character(codigo_ibge),
      ano = suppressWarnings(as.integer(as.character(ano)))
    ) |>
    dplyr::filter(ano == 2022L) |>
    dplyr::select(
      codigo_ibge,
      renda_pc_media_2022
    )
  
  if (nrow(referencia) != 5570L ||
      anyDuplicated(referencia$municipio) ||
      anyNA(referencia)) {
    stop("Referência de 2022 diferente do esperado.")
  }
  
  if (anyDuplicated(renda_referencia$codigo_ibge)) {
    stop("Código municipal duplicado na referência de renda.")
  }
  
  if (!is.numeric(referencia$populacao) ||
      any(!is.finite(referencia$populacao)) ||
      any(referencia$populacao <= 0)) {
    stop("População inválida.")
  }
  
  base <- referencia |>
    dplyr::left_join(
      renda_referencia,
      by = c("municipio" = "codigo_ibge")
    )
  
  if (nrow(base) != 5570L ||
      anyNA(base$renda_pc_media_2022) ||
      !is.numeric(base$renda_pc_media_2022) ||
      any(!is.finite(base$renda_pc_media_2022)) ||
      any(base$renda_pc_media_2022 <= 0)) {
    stop("Falha na vinculação ou nos valores de renda.")
  }
  
  regioes <- c(
    "Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste"
  )
  
  quintis <- paste0("Q", 1:5)
  
  if (!setequal(unique(base$regiao), regioes) ||
      !setequal(unique(base$quintil_nacional), quintis)) {
    stop("Regiões ou quintis diferentes do esperado.")
  }
  
  rotulos_porte <- c(
    "Até 20 mil",
    "Mais de 20 até 50 mil",
    "Mais de 50 até 100 mil",
    "Mais de 100 até 500 mil",
    "Mais de 500 mil"
  )
  
  base <- base |>
    dplyr::mutate(
      porte = as.character(
        cut(
          populacao,
          breaks = c(0, 20000, 50000, 100000, 500000, Inf),
          labels = rotulos_porte,
          right = TRUE,
          include.lowest = TRUE
        )
      )
    )
  
  if (anyNA(base$porte)) {
    stop("Há município sem classificação de porte.")
  }
  
  # Confere a coerência entre renda contínua e quintis salvos.
  conferencia_quintis <- base |>
    dplyr::group_by(quintil_nacional) |>
    dplyr::summarise(
      municipios = dplyr::n(),
      renda_minima = min(renda_pc_media_2022),
      renda_maxima = max(renda_pc_media_2022),
      .groups = "drop"
    ) |>
    dplyr::arrange(quintil_nacional)
  
  if (any(conferencia_quintis$municipios != 1114L) ||
      any(
        conferencia_quintis$renda_minima[-1] <
        head(conferencia_quintis$renda_maxima, -1) - 1e-8
      )) {
    stop("Renda contínua e quintis anteriores precisam ser reconciliados.")
  }
  
  message("2/4 — Descrevendo a renda por região e porte...")
  
  # Percentis não ponderados: cada município tem o mesmo peso.
  resumo_renda <- function(dados, grupos) {
    
    dados |>
      dplyr::group_by(dplyr::across(dplyr::all_of(grupos))) |>
      dplyr::summarise(
        municipios = dplyr::n(),
        populacao_total = sum(populacao),
        renda_minima = min(renda_pc_media_2022),
        renda_p10 = unname(stats::quantile(renda_pc_media_2022, 0.10)),
        renda_p25 = unname(stats::quantile(renda_pc_media_2022, 0.25)),
        renda_mediana = stats::median(renda_pc_media_2022),
        renda_p75 = unname(stats::quantile(renda_pc_media_2022, 0.75)),
        renda_p90 = unname(stats::quantile(renda_pc_media_2022, 0.90)),
        renda_maxima = max(renda_pc_media_2022),
        valores_distintos = dplyr::n_distinct(renda_pc_media_2022),
        .groups = "drop"
      ) |>
      dplyr::mutate(
        amplitude_interquartil = renda_p75 - renda_p25
      )
  }
  
  por_regiao <- resumo_renda(base, "regiao")
  por_porte <- resumo_renda(base, "porte")
  
  por_regiao_porte <- tidyr::expand_grid(
    regiao = regioes,
    porte = rotulos_porte
  ) |>
    dplyr::left_join(
      resumo_renda(base, c("regiao", "porte")),
      by = c("regiao", "porte")
    ) |>
    dplyr::mutate(
      municipios = tidyr::replace_na(municipios, 0L),
      populacao_total = tidyr::replace_na(populacao_total, 0),
      valores_distintos = tidyr::replace_na(valores_distintos, 0L)
    )
  
  message("3/4 — Conferindo composição dos quintis e conservação...")
  
  composicao <- tidyr::expand_grid(
    regiao = regioes,
    porte = rotulos_porte,
    quintil_nacional = quintis
  ) |>
    dplyr::left_join(
      base |>
        dplyr::group_by(regiao, porte, quintil_nacional) |>
        dplyr::summarise(
          municipios = dplyr::n(),
          populacao_total = sum(populacao),
          .groups = "drop"
        ),
      by = c("regiao", "porte", "quintil_nacional")
    ) |>
    dplyr::mutate(
      municipios = tidyr::replace_na(municipios, 0L),
      populacao_total = tidyr::replace_na(populacao_total, 0)
    )
  
  municipios_por_quintil <- composicao |>
    dplyr::select(regiao, porte, quintil_nacional, municipios) |>
    tidyr::pivot_wider(
      names_from = quintil_nacional,
      values_from = municipios
    )
  
  conferencia <- tibble::tibble(
    municipios_entrada = nrow(base),
    municipios_distribuicao = sum(por_regiao_porte$municipios),
    municipios_composicao = sum(composicao$municipios),
    populacao_entrada = sum(base$populacao),
    populacao_distribuicao = sum(por_regiao_porte$populacao_total),
    populacao_composicao = sum(composicao$populacao_total)
  )
  
  if (conferencia$municipios_entrada !=
      conferencia$municipios_distribuicao ||
      conferencia$municipios_entrada !=
      conferencia$municipios_composicao ||
      conferencia$populacao_entrada !=
      conferencia$populacao_distribuicao ||
      conferencia$populacao_entrada !=
      conferencia$populacao_composicao) {
    stop("Falha na conservação dos totais.")
  }
  
  if (!identical(hashes_antes, tools::md5sum(entradas))) {
    stop("Algum arquivo de entrada foi alterado.")
  }
  
  notas <- c(
    "Renda: campo renda_pc_media_2022 da base da etapa 55.",
    "População: referência de 2022 utilizada na base dos modelos.",
    "Percentis calculados entre municípios, sem ponderação populacional.",
    "Não são percentis da distribuição individual de renda dos residentes.",
    "Porte populacional classificado exclusivamente em 2022.",
    "Quintis nacionais anteriores preservados.",
    "Grupos vazios têm zero municípios e estatísticas de renda ausentes.",
    "Grupos pequenos podem ter percentis pouco informativos.",
    "Dispersão da renda não demonstra ausência de confundimento.",
    "Categorias amplas de porte podem conter diferenças populacionais importantes.",
    "Esta etapa não define automaticamente um contraste ajustado.",
    "Nenhum desfecho foi usado na seleção ou descrição dos grupos.",
    "Nenhum modelo ajustado e nenhuma base original modificada."
  )
  
  resultado <- list(
    referencia_2022 = base,
    por_regiao = por_regiao,
    por_porte = por_porte,
    por_regiao_porte = por_regiao_porte,
    composicao = composicao,
    municipios_por_quintil = municipios_por_quintil,
    conferencia_quintis = conferencia_quintis,
    conferencia = conferencia,
    notas = notas,
    hashes_entrada = hashes_antes
  )
  
  message("4/4 — Salvando, relendo e exibindo os resultados...")
  
  pasta_saida <- file.path(
    projeto, "resultados", "modelos", "etapa73"
  )
  
  pasta_tabelas <- file.path(
    projeto, "resultados", "tabelas"
  )
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_tabelas, recursive = TRUE, showWarnings = FALSE)
  
  arquivo_saida <- file.path(
    pasta_saida, "br_73_distribuicao_renda_regiao_porte.rds"
  )
  
  saveRDS(resultado, arquivo_saida)
  
  if (!identical(resultado, readRDS(arquivo_saida))) {
    stop("Falha na conferência do RDS.")
  }
  
  tabelas <- list(
    por_regiao = por_regiao,
    por_porte = por_porte,
    por_regiao_porte = por_regiao_porte,
    composicao = composicao,
    municipios_por_quintil = municipios_por_quintil,
    conferencia_quintis = conferencia_quintis,
    conferencia = conferencia
  )
  
  for (nome in names(tabelas)) {
    
    caminho <- file.path(
      pasta_tabelas, paste0("br_73_", nome, ".csv")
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
    file.path(pasta_saida, "br_73_notas.txt"),
    useBytes = TRUE
  )
  
  capture.output(
    sessionInfo(),
    file = file.path(pasta_saida, "br_73_sessionInfo.txt")
  )
  
  cat("\nRENDA POR REGIÃO — REFERÊNCIA 2022\n")
  print(por_regiao, n = Inf, width = Inf)
  
  cat("\nRENDA POR REGIÃO E PORTE — REFERÊNCIA 2022\n")
  
  por_regiao_porte |>
    dplyr::select(
      regiao, porte, municipios,
      renda_p10, renda_p25, renda_mediana,
      renda_p75, renda_p90, amplitude_interquartil
    ) |>
    print(n = Inf, width = Inf)
  
  cat("\nQUINTIS NACIONAIS DENTRO DE CADA REGIÃO E PORTE\n")
  print(municipios_por_quintil, n = Inf, width = Inf)
  
  cat("\nCONFERÊNCIA DOS QUINTIS PRESERVADOS\n")
  print(conferencia_quintis, n = Inf, width = Inf)
  
  cat("\nCONSERVAÇÃO DOS TOTAIS\n")
  print(conferencia, n = Inf, width = Inf)
  
  message(
    "\nEtapa 73 concluída.",
    "\nDistribuições e composição salvas.",
    "\nRDS relido; estrutura dos CSVs conferida.",
    "\nArquivos de entrada preservados.",
    "\nNenhum modelo ajustado."
  )
  
  invisible(resultado)
}

distribuicao73 <- executar_etapa73()