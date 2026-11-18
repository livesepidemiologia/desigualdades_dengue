# ============================================================
# 80 — Reconferir os numeradores utilizados pelos modelos
#
# Recalcula a partir da agregação detalhada da etapa 40.
# Compara todos os municípios-ano da base da etapa 74.
#
# Não sobrescreve bases anteriores e não ajusta modelos.
# Não constitui nova auditoria individual dos CSVs.
# ============================================================

executar_etapa80 <- function(
    pasta_projeto = path.expand("~/desigualdades_dengue")
) {
  
  for (p in c("dplyr", "tibble")) {
    if (!requireNamespace(p, quietly = TRUE)) {
      stop("Pacote necessário: ", p)
    }
  }
  
  pasta_integracao <- file.path(
    pasta_projeto, "dados_tratados", "integracao_nacional"
  )
  
  arquivo40 <- file.path(
    pasta_integracao,
    "br_40_sinan_contagens_origem_notificacao.rds"
  )
  
  arquivo55 <- file.path(
    pasta_integracao,
    "br_55_base_nacional_indicadores_2022_2025.rds"
  )
  
  arquivo74 <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa74",
    "br_74_preparacao_renda_continua.rds"
  )
  
  entradas <- c(arquivo40, arquivo55, arquivo74)
  
  if (!all(file.exists(entradas))) {
    stop(
      "Arquivos ausentes:\n",
      paste(entradas[!file.exists(entradas)], collapse = "\n")
    )
  }
  
  hashes <- tools::md5sum(entradas)
  
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x %in% c("", "NA", "NULL")] <- NA_character_
    x
  }
  
  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  message("1/4 — Lendo a agregação original e a base dos modelos...")
  
  origem <- readRDS(arquivo40)
  base55 <- readRDS(arquivo55)
  preparacao <- readRDS(arquivo74)
  base <- preparacao$base
  
  stopifnot(
    is.data.frame(origem),
    is.data.frame(base55),
    is.data.frame(base),
    all(c(
      "ano", "ID_MN_RESI", "ID_AGRAVO",
      "CLASSI_FIN", "registros"
    ) %in% names(origem)),
    "codigo_ibge" %in% names(base55),
    all(c(
      "municipio", "ano_fator",
      "casos_atual", "casos_restrito"
    ) %in% names(base))
  )
  
  if (
    anyNA(origem$registros) ||
    any(!is.finite(origem$registros)) ||
    any(origem$registros < 0) ||
    any(origem$registros != floor(origem$registros))
  ) {
    stop("Pesos de contagem inválidos na agregação original.")
  }
  
  mapa <- unique(as.character(base55$codigo_ibge))
  seis <- substr(mapa, 1, 6)
  
  if (anyNA(mapa) || anyDuplicated(seis)) {
    stop("Mapa municipal ausente ou ambíguo.")
  }
  
  localidades_df <- c(
    "539902", "539903", "539904", "539905", "539906",
    "539907", "539908", "539909", "539910", "539912",
    "539914", "539915", "539916", "539918", "539919",
    "539920", "539921", "539924", "539926", "539927"
  )
  
  message("2/4 — Recalculando as regras sem sobrescrever os pesos...")
  
  dados <- tibble::as_tibble(origem) |>
    dplyr::transmute(
      ano = as.integer(as.character(ano)),
      codigo_original = limpar(ID_MN_RESI),
      agravo = limpar(ID_AGRAVO),
      classificacao = limpar(CLASSI_FIN),
      peso_original = as.double(registros)
    )
  
  if (anyNA(dados$ano)) {
    stop("Ano ausente ou inválido na agregação original.")
  }
  
  dados <- dados |>
    dplyr::filter(ano %in% 2022:2025) |>
    dplyr::mutate(
      agravo_compativel =
        is.na(agravo) | agravo == "A90",
      incluir_atual =
        agravo_compativel &
        !(classificacao %in% c("5", "13")),
      incluir_restrito =
        agravo_compativel &
        classificacao %in% c("10", "11", "12"),
      peso_atual = dplyr::if_else(
        incluir_atual, peso_original, 0
      ),
      peso_restrito = dplyr::if_else(
        incluir_restrito, peso_original, 0
      )
    )
  
  codigo_mapeado <- mapa[match(dados$codigo_original, seis)]
  
  i <- is.na(codigo_mapeado) & dados$codigo_original %in% mapa
  codigo_mapeado[i] <- dados$codigo_original[i]
  
  i <- is.na(codigo_mapeado) &
    dados$codigo_original %in% localidades_df
  codigo_mapeado[i] <- "5300108"
  
  dados$codigo_ibge <- codigo_mapeado
  
  por_classificacao <- dados |>
    dplyr::group_by(ano, agravo, classificacao) |>
    dplyr::summarise(
      total_bruto = sum(peso_original),
      atual_recalculado = sum(peso_atual),
      restrito_recalculado = sum(peso_restrito),
      .groups = "drop"
    )
  
  sem_correspondencia <- dados |>
    dplyr::filter(is.na(codigo_ibge)) |>
    dplyr::group_by(ano, codigo_original) |>
    dplyr::summarise(
      total_bruto = sum(peso_original),
      atual_recalculado = sum(peso_atual),
      restrito_recalculado = sum(peso_restrito),
      .groups = "drop"
    )
  
  municipal <- dados |>
    dplyr::filter(!is.na(codigo_ibge)) |>
    dplyr::group_by(codigo_ibge, ano) |>
    dplyr::summarise(
      bruto_recalculado = sum(peso_original),
      atual_recalculado = sum(peso_atual),
      restrito_recalculado = sum(peso_restrito),
      .groups = "drop"
    )
  
  stopifnot(
    sum(municipal$bruto_recalculado) +
      sum(sem_correspondencia$total_bruto) ==
      sum(dados$peso_original),
    
    sum(municipal$atual_recalculado) +
      sum(sem_correspondencia$atual_recalculado) ==
      sum(dados$peso_atual),
    
    sum(municipal$restrito_recalculado) +
      sum(sem_correspondencia$restrito_recalculado) ==
      sum(dados$peso_restrito)
  )
  
  message("3/4 — Comparando todos os municípios-ano dos modelos...")
  
  referencia <- tibble::as_tibble(base) |>
    dplyr::transmute(
      codigo_ibge = as.character(municipio),
      ano = as.integer(as.character(ano_fator)),
      atual_modelos = as.double(casos_atual),
      restrito_modelos = as.double(casos_restrito)
    )
  
  if (
    anyNA(referencia) ||
    anyDuplicated(referencia[c("codigo_ibge", "ano")]) ||
    !setequal(unique(referencia$ano), 2022:2025)
  ) {
    stop("Referência dos modelos inválida.")
  }
  
  comparacao <- dplyr::left_join(
    referencia,
    municipal,
    by = c("codigo_ibge", "ano"),
    relationship = "one-to-one"
  ) |>
    dplyr::mutate(
      sem_linha_na_agregacao = is.na(bruto_recalculado),
      
      # Zero representa nenhuma linha localizada na agregação.
      # Usado somente nesta comparação; não altera a base.
      bruto_recalculado = dplyr::coalesce(bruto_recalculado, 0),
      atual_recalculado = dplyr::coalesce(atual_recalculado, 0),
      restrito_recalculado = dplyr::coalesce(
        restrito_recalculado, 0
      ),
      
      diferenca_atual = atual_recalculado - atual_modelos,
      diferenca_restrito =
        restrito_recalculado - restrito_modelos
    )
  
  fora_base <- dplyr::anti_join(
    municipal,
    referencia,
    by = c("codigo_ibge", "ano")
  )
  
  resumo <- comparacao |>
    dplyr::group_by(ano) |>
    dplyr::summarise(
      municipios = dplyr::n(),
      atual_na_base = sum(atual_modelos),
      atual_recontado = sum(atual_recalculado),
      restrito_na_base = sum(restrito_modelos),
      restrito_recontado = sum(restrito_recalculado),
      municipios_divergentes_atual = sum(diferenca_atual != 0),
      municipios_divergentes_restrito =
        sum(diferenca_restrito != 0),
      soma_abs_diferencas_atual = sum(abs(diferenca_atual)),
      soma_abs_diferencas_restrito =
        sum(abs(diferenca_restrito)),
      .groups = "drop"
    )
  
  divergencias <- comparacao |>
    dplyr::filter(
      diferenca_atual != 0 | diferenca_restrito != 0
    ) |>
    dplyr::arrange(
      dplyr::desc(
        abs(diferenca_atual) + abs(diferenca_restrito)
      )
    )
  
  if (!identical(hashes, tools::md5sum(entradas))) {
    stop("Um arquivo de entrada mudou durante a execução.")
  }
  
  resultado <- list(
    resumo = resumo,
    divergencias = divergencias,
    comparacao_completa = comparacao,
    por_classificacao = por_classificacao,
    sem_correspondencia = sem_correspondencia,
    municipios_fora_base = fora_base,
    hashes_entrada = hashes,
    notas = c(
      "Regras recalculadas a partir das categorias originais.",
      "Pesos originais preservados durante as agregações.",
      "Comparação com toda a base dos modelos da etapa 74.",
      "Nenhuma base anterior foi sobrescrita.",
      "Não houve nova leitura dos CSVs ou auditoria de duplicidades.",
      "Concordância não certifica completude da vigilância.",
      "Nenhum modelo ajustado."
    )
  )
  
  message("4/4 — Salvando e exibindo o diagnóstico...")
  
  pasta_saida <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa80"
  )
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  
  arquivo_saida <- file.path(
    pasta_saida, "br_80_reconferencia_numeradores.rds"
  )
  
  saveRDS(resultado, arquivo_saida)
  
  stopifnot(identical(resultado, readRDS(arquivo_saida)))
  
  cat("\nRECONCILIAÇÃO DOS NUMERADORES — BASE DOS MODELOS\n")
  mostrar(resumo)
  
  cat("\nMAIORES DIVERGÊNCIAS MUNICIPAIS\n")
  mostrar(utils::head(divergencias, 30L))
  
  cat("\nCONTAGENS POR AGRAVO E CLASSIFICAÇÃO\n")
  mostrar(por_classificacao)
  
  cat("\nMUNICÍPIOS MAPEADOS FORA DA BASE DOS MODELOS\n")
  mostrar(fora_base)
  
  if (nrow(divergencias) == 0L) {
    message(
      "\nEtapa 80 concluída.",
      "\nOs dois numeradores coincidem em todos os municípios-ano.",
      "\nO problema identificado no script original não aparece",
      " nas contagens da base dos modelos conferida."
    )
  } else {
    message(
      "\nEtapa 80 concluída COM DIVERGÊNCIAS.",
      "\nNão interpretar novos resultados ajustados até investigar.",
      "\nNenhuma correção automática foi aplicada."
    )
  }
  
  invisible(resultado)
}

numeradores80 <- executar_etapa80()