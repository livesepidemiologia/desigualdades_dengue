# ============================================================
# 79c — Corrigir o resumo mensal da etapa 79
#
# Reutiliza mensal_completo do RDS salvo.
# Não relê os CSVs e não modifica a base analítica.
# Preserva o resultado anterior e salva uma versão corrigida.
# ============================================================

executar_etapa79c <- function(
    pasta_projeto = path.expand("~/desigualdades_dengue")
) {
  
  for (p in c("dplyr", "tibble")) {
    if (!requireNamespace(p, quietly = TRUE)) {
      stop("Pacote necessário: ", p)
    }
  }
  
  pasta <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa79"
  )
  
  entrada <- file.path(
    pasta, "br_79_origem_cobertura_mensal.rds"
  )
  
  if (!file.exists(entrada)) {
    stop("RDS da etapa 79 não encontrado: ", entrada)
  }
  
  hash_antes <- tools::md5sum(entrada)
  resultado <- readRDS(entrada)
  
  mensal <- resultado$mensal_completo
  anterior <- resultado$comparacao_etapa78
  
  if (!is.data.frame(mensal) || !is.data.frame(anterior)) {
    stop("Tabelas esperadas não encontradas no RDS.")
  }
  
  stopifnot(
    all(c(
      "codigo_ibge", "ano", "mes", "registros_csv_brutos"
    ) %in% names(mensal)),
    all(c(
      "codigo_ibge", "ano", "registros_csv_brutos",
      "casos_atual_78", "casos_restrito_78"
    ) %in% names(anterior))
  )
  
  message("1/3 — Conferindo a tabela mensal salva...")
  
  if (
    anyNA(mensal[, c(
      "codigo_ibge", "ano", "mes", "registros_csv_brutos"
    )]) ||
    anyDuplicated(mensal[, c("codigo_ibge", "ano", "mes")]) ||
    any(!mensal$mes %in% 1:12) ||
    any(!mensal$ano %in% 2022:2025) ||
    any(!is.finite(mensal$registros_csv_brutos)) ||
    any(mensal$registros_csv_brutos < 0) ||
    any(mensal$registros_csv_brutos !=
        floor(mensal$registros_csv_brutos))
  ) {
    stop("A tabela mensal tem ausências, duplicidades ou valores inválidos.")
  }
  
  cobertura <- mensal |>
    dplyr::group_by(codigo_ibge, ano) |>
    dplyr::summarise(
      linhas = dplyr::n(),
      meses_distintos = dplyr::n_distinct(mes),
      .groups = "drop"
    )
  
  if (
    any(cobertura$linhas != 12L) ||
    any(cobertura$meses_distintos != 12L)
  ) {
    stop("Há município-ano sem os 12 meses na grade salva.")
  }
  
  message("2/3 — Recalculando os resumos sem sobrescrever o vetor mensal...")
  
  # Nome exclusivo para a variável mensal.
  # O total anual recebe outro nome durante a agregação.
  corrigido <- mensal |>
    dplyr::rename(
      registros_no_mes = registros_csv_brutos
    ) |>
    dplyr::group_by(codigo_ibge, ano) |>
    dplyr::summarise(
      total_anual_csv = sum(registros_no_mes),
      meses_com_registros = sum(registros_no_mes > 0),
      registros_jan_jun = sum(registros_no_mes[mes <= 6]),
      registros_jul_dez = sum(registros_no_mes[mes >= 7]),
      registros_out_dez = sum(registros_no_mes[mes >= 10]),
      meses_sem_registros = paste(
        sprintf("%02d", sort(mes[registros_no_mes == 0])),
        collapse = ", "
      ),
      .groups = "drop"
    )
  
  referencia <- anterior |>
    dplyr::select(
      codigo_ibge, ano,
      total_anual_anterior = registros_csv_brutos,
      casos_atual_78, casos_restrito_78
    )
  
  if (anyDuplicated(referencia[, c("codigo_ibge", "ano")])) {
    stop("Chaves duplicadas na comparação anterior.")
  }
  
  corrigido <- dplyr::left_join(
    corrigido,
    referencia,
    by = c("codigo_ibge", "ano"),
    relationship = "one-to-one"
  )
  
  if (
    nrow(corrigido) != nrow(referencia) ||
    anyNA(corrigido$total_anual_anterior) ||
    anyNA(corrigido$casos_atual_78) ||
    anyNA(corrigido$casos_restrito_78)
  ) {
    stop("Referências anuais incompletas.")
  }
  
  corrigido <- corrigido |>
    dplyr::mutate(
      diferenca_total_anterior =
        total_anual_csv - total_anual_anterior,
      diferenca_soma_semestres =
        registros_jan_jun + registros_jul_dez - total_anual_csv,
      diferenca_bruto_menos_atual =
        total_anual_csv - casos_atual_78
    ) |>
    dplyr::arrange(codigo_ibge, ano)
  
  if (
    any(corrigido$diferenca_total_anterior != 0) ||
    any(corrigido$diferenca_soma_semestres != 0)
  ) {
    stop("Falha na conservação dos totais anuais ou semestrais.")
  }
  
  conferencia <- corrigido |>
    dplyr::group_by(ano) |>
    dplyr::summarise(
      municipios = dplyr::n(),
      total_csv = sum(total_anual_csv),
      total_anterior = sum(total_anual_anterior),
      diferenca_totais = sum(diferenca_total_anterior),
      maior_diferenca_semestres = max(
        abs(diferenca_soma_semestres)
      ),
      .groups = "drop"
    )
  
  if (!identical(hash_antes, tools::md5sum(entrada))) {
    stop("O arquivo de entrada mudou durante a execução.")
  }
  
  message("3/3 — Salvando separadamente e exibindo os resultados...")
  
  saida <- list(
    resumo_municipal_corrigido = corrigido,
    conferencia = conferencia,
    hash_entrada = hash_antes,
    notas = c(
      "Resumo recalculado a partir da tabela mensal salva.",
      "Corrigido o uso do mesmo nome para vetor mensal e total anual.",
      "Totais anuais anteriores preservados.",
      "Nenhum CSV original relido.",
      "Nenhuma base analítica modificada.",
      "Meses sem registros não comprovam ausência de transmissão.",
      "Presença de registros em todos os meses não certifica completude."
    )
  )
  
  arquivo_rds <- file.path(
    pasta, "br_79c_resumo_mensal_corrigido.rds"
  )
  
  arquivo_csv <- file.path(
    pasta, "br_79c_resumo_mensal_corrigido.csv"
  )
  
  saveRDS(saida, arquivo_rds)
  
  if (!identical(saida, readRDS(arquivo_rds))) {
    stop("Falha na releitura do RDS corrigido.")
  }
  
  utils::write.csv(
    corrigido,
    arquivo_csv,
    row.names = FALSE,
    fileEncoding = "UTF-8",
    na = ""
  )
  
  csv_relido <- utils::read.csv(
    arquivo_csv,
    check.names = FALSE,
    fileEncoding = "UTF-8"
  )
  
  stopifnot(
    identical(dim(csv_relido), dim(corrigido)),
    identical(names(csv_relido), names(corrigido))
  )
  
  cat("\nCONSERVAÇÃO DOS TOTAIS ANUAIS\n")
  print(tibble::as_tibble(conferencia), n = Inf, width = Inf)
  
  cat("\nDISTRIBUIÇÃO TEMPORAL CORRIGIDA — 2025\n")
  
  mostrar <- corrigido |>
    dplyr::filter(ano == 2025) |>
    dplyr::select(
      codigo_ibge,
      total_anual_csv,
      meses_com_registros,
      registros_jan_jun,
      registros_jul_dez,
      registros_out_dez,
      meses_sem_registros
    )
  
  print(tibble::as_tibble(mostrar), n = Inf, width = Inf)
  
  message(
    "\nEtapa 79c concluída.",
    "\nResumo mensal corrigido e salvo separadamente.",
    "\nTotais anuais conservados; arquivo anterior preservado."
  )
  
  invisible(saida)
}

resumo79c <- executar_etapa79c()