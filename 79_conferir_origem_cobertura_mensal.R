# ============================================================
# 79 — Origem e distribuição mensal dos registros
# Brasil, 2022–2025
#
# Replica a leitura e o mapeamento territorial da etapa 58.
# Campos: ID_MN_RESI e DT_NOTIFIC.
#
# NÃO aplica filtros de classificação final.
# NÃO confirma o numerador restrito.
# NÃO modifica a base analítica nem ajusta modelos.
# ============================================================

executar_etapa79 <- function(
    pasta_projeto = path.expand("~/desigualdades_dengue")
) {
  
  pacotes <- c("readr", "dplyr", "tibble")
  
  for (p in pacotes) {
    if (!requireNamespace(p, quietly = TRUE)) {
      stop("Pacote necessário: ", p)
    }
  }
  
  pasta_integracao <- file.path(
    pasta_projeto, "dados_tratados", "integracao_nacional"
  )
  
  arquivo58 <- file.path(
    pasta_integracao, "br_58_conferencia_csv_originais.rds"
  )
  
  arquivo55 <- file.path(
    pasta_integracao,
    "br_55_base_nacional_indicadores_2022_2025.rds"
  )
  
  arquivo78 <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa78",
    "br_78_trajetorias_municipais_RC1.rds"
  )
  
  pasta_saida <- file.path(
    pasta_projeto, "resultados", "modelos", "etapa79"
  )
  
  referencias <- c(arquivo58, arquivo55, arquivo78)
  
  if (!all(file.exists(referencias))) {
    stop(
      "Referências ausentes:\n",
      paste(
        referencias[!file.exists(referencias)],
        collapse = "\n"
      )
    )
  }
  
  hashes_referencias <- tools::md5sum(referencias)
  
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x == ""] <- NA_character_
    x
  }
  
  converter_datas <- function(x) {
    
    x <- limpar(x)
    saida <- as.Date(rep(NA_character_, length(x)))
    
    formatos <- c(
      "^[0-9]{4}-[0-9]{2}-[0-9]{2}$" = "%Y-%m-%d",
      "^[0-9]{2}/[0-9]{2}/[0-9]{4}$" = "%d/%m/%Y",
      "^[0-9]{4}/[0-9]{2}/[0-9]{2}$" = "%Y/%m/%d"
    )
    
    for (padrao in names(formatos)) {
      i <- which(!is.na(x) & grepl(padrao, x))
      
      if (length(i)) {
        saida[i] <- suppressWarnings(
          readr::parse_date(x[i], format = formatos[[padrao]])
        )
      }
    }
    
    invalidas <- !is.na(x) & is.na(saida)
    
    if (any(invalidas)) {
      stop(
        "DT_NOTIFIC inválida. Exemplos: ",
        paste(head(unique(x[invalidas]), 5), collapse = ", "),
        ". Nenhuma data foi corrigida automaticamente."
      )
    }
    
    saida
  }
  
  localizar <- function(ano) {
    
    diretorio <- file.path(
      pasta_projeto, "dados_brutos", "dengue", ano
    )
    
    candidatos <- list.files(
      diretorio, recursive = TRUE, full.names = TRUE
    )
    
    nome <- paste0("DENGBR", substr(ano, 3, 4), ".CSV")
    
    encontrados <- candidatos[
      toupper(basename(candidatos)) == nome
    ]
    
    if (length(encontrados) != 1L) {
      stop(
        "Esperado exatamente um ", nome,
        " em ", diretorio,
        ". Encontrados: ", length(encontrados)
      )
    }
    
    encontrados
  }
  
  detectar_separador <- function(arquivo) {
    
    validos <- character()
    
    for (sep in c(",", ";", "\t")) {
      
      cabecalho <- tryCatch(
        suppressWarnings(
          readr::read_delim(
            arquivo,
            delim = sep,
            n_max = 0,
            col_types = readr::cols(
              .default = readr::col_character()
            ),
            locale = readr::locale(encoding = "Latin1"),
            show_col_types = FALSE,
            progress = FALSE
          )
        ),
        error = function(e) NULL
      )
      
      if (
        !is.null(cabecalho) &&
        all(c("ID_MN_RESI", "DT_NOTIFIC") %in% names(cabecalho))
      ) {
        validos <- c(validos, sep)
      }
    }
    
    if (length(validos) != 1L) {
      stop("Separador não identificado univocamente: ", arquivo)
    }
    
    validos
  }
  
  message("1/5 — Lendo referências e localizando os CSVs...")
  
  anterior58 <- readRDS(arquivo58)
  base55 <- readRDS(arquivo55)
  resultado78 <- readRDS(arquivo78)
  
  trajetorias <- resultado78$trajetorias
  anterior <- anterior58$agregacao_csv
  
  if (
    !is.data.frame(trajetorias) ||
    !is.data.frame(anterior) ||
    !is.data.frame(base55)
  ) {
    stop("Estrutura inesperada nas referências.")
  }
  
  stopifnot(
    all(c(
      "codigo_ibge", "ano", "casos_atual", "casos_restrito"
    ) %in% names(trajetorias)),
    all(c(
      "ano_arquivo", "ano", "codigo_original", "registros_csv"
    ) %in% names(anterior)),
    "codigo_ibge" %in% names(base55)
  )
  
  selecionados <- sort(unique(
    as.character(trajetorias$codigo_ibge)
  ))
  
  mapa <- unique(as.character(base55$codigo_ibge))
  codigo_seis <- substr(mapa, 1, 6)
  
  if (
    anyNA(mapa) ||
    anyDuplicated(codigo_seis) ||
    !all(selecionados %in% mapa)
  ) {
    stop("Mapa municipal inválido ou seleção fora do mapa.")
  }
  
  # Lista exatamente igual à utilizada na etapa 58.
  localidades_df <- c(
    "539902", "539903", "539904", "539905", "539906",
    "539907", "539908", "539909", "539910", "539912",
    "539914", "539915", "539916", "539918", "539919",
    "539920", "539921", "539924", "539926", "539927"
  )
  
  mapear <- function(codigo) {
    
    saida <- mapa[match(codigo, codigo_seis)]
    
    i <- is.na(saida) & codigo %in% mapa
    saida[i] <- codigo[i]
    
    i <- is.na(saida) & codigo %in% localidades_df
    saida[i] <- "5300108"
    
    saida
  }
  
  anos <- 2022:2025
  arquivos <- vapply(anos, localizar, character(1))
  
  informacoes_antes <- file.info(arquivos)[, c("size", "mtime")]
  
  agregados <- list()
  mensais <- list()
  resumos <- list()
  
  message("2/5 — Relendo os CSVs; aguarde a conclusão dos quatro...")
  
  for (j in seq_along(arquivos)) {
    
    arquivo <- arquivos[j]
    ano_arquivo <- anos[j]
    
    message("   Arquivo ", j, "/4: ", basename(arquivo))
    
    separador <- detectar_separador(arquivo)
    
    blocos_anuais <- list()
    blocos_mensais <- list()
    
    total <- 0
    datas_ausentes <- 0
    selecionados_sem_data <- 0
    data_minima <- as.Date(NA_character_)
    data_maxima <- as.Date(NA_character_)
    
    callback <- readr::SideEffectChunkCallback$new(
      function(x, pos) {
        
        if (nrow(readr::problems(x)) > 0L) {
          stop(
            "Problema de leitura em ", basename(arquivo),
            ", posição ", pos
          )
        }
        
        data <- converter_datas(x$DT_NOTIFIC)
        codigo_original <- limpar(x$ID_MN_RESI)
        codigo_ibge <- mapear(codigo_original)
        
        ano <- as.integer(format(data, "%Y"))
        mes <- as.integer(format(data, "%m"))
        
        total <<- total + nrow(x)
        datas_ausentes <<- datas_ausentes + sum(is.na(data))
        
        selecionados_sem_data <<-
          selecionados_sem_data +
          sum(codigo_ibge %in% selecionados & is.na(data))
        
        validas <- data[!is.na(data)]
        
        if (length(validas)) {
          
          minimo_bloco <- min(validas)
          maximo_bloco <- max(validas)
          
          if (is.na(data_minima) || minimo_bloco < data_minima) {
            data_minima <<- minimo_bloco
          }
          
          if (is.na(data_maxima) || maximo_bloco > data_maxima) {
            data_maxima <<- maximo_bloco
          }
        }
        
        anual <- tibble::tibble(
          ano = ano,
          codigo_original = codigo_original
        ) |>
          dplyr::count(
            ano, codigo_original,
            name = "registros_bloco"
          )
        
        blocos_anuais[[length(blocos_anuais) + 1L]] <<- anual
        
        # Apenas agregações mensais dos municípios selecionados.
        mensal <- tibble::tibble(
          codigo_ibge = codigo_ibge,
          ano = ano,
          mes = mes
        ) |>
          dplyr::filter(
            codigo_ibge %in% selecionados,
            ano %in% anos
          ) |>
          dplyr::count(
            codigo_ibge, ano, mes,
            name = "registros_bloco"
          )
        
        blocos_mensais[[length(blocos_mensais) + 1L]] <<- mensal
        
        if (length(blocos_anuais) %% 10L == 0L) {
          message(
            "      Linhas lidas: ",
            format(total, big.mark = ".", scientific = FALSE)
          )
        }
        
        invisible(NULL)
      }
    )
    
    readr::read_delim_chunked(
      arquivo,
      delim = separador,
      callback = callback,
      chunk_size = 100000,
      col_types = readr::cols_only(
        ID_MN_RESI = readr::col_character(),
        DT_NOTIFIC = readr::col_character()
      ),
      locale = readr::locale(encoding = "Latin1"),
      na = c("", "NA"),
      trim_ws = TRUE,
      progress = FALSE
    )
    
    agregado <- dplyr::bind_rows(blocos_anuais) |>
      dplyr::group_by(ano, codigo_original) |>
      dplyr::summarise(
        registros_csv = sum(as.double(registros_bloco)),
        .groups = "drop"
      ) |>
      dplyr::mutate(ano_arquivo = ano_arquivo)
    
    if (sum(agregado$registros_csv) != total) {
      stop("Falha na conservação da leitura: ", basename(arquivo))
    }
    
    mensal <- dplyr::bind_rows(blocos_mensais) |>
      dplyr::group_by(codigo_ibge, ano, mes) |>
      dplyr::summarise(
        registros_csv_brutos = sum(as.double(registros_bloco)),
        .groups = "drop"
      ) |>
      dplyr::mutate(ano_arquivo = ano_arquivo)
    
    agregados[[j]] <- agregado
    mensais[[j]] <- mensal
    
    resumos[[j]] <- data.frame(
      ano_arquivo = ano_arquivo,
      arquivo = arquivo,
      registros_lidos = total,
      datas_ausentes = datas_ausentes,
      selecionados_sem_data = selecionados_sem_data,
      primeira_data_notificacao = as.character(data_minima),
      ultima_data_notificacao = as.character(data_maxima),
      tamanho_bytes = informacoes_antes$size[j],
      modificacao_local = as.character(informacoes_antes$mtime[j]),
      data_oficial_extracao = NA_character_,
      stringsAsFactors = FALSE
    )
    
    rm(blocos_anuais, blocos_mensais)
    invisible(gc())
  }
  
  message("3/5 — Reconciliando a leitura com a etapa 58...")
  
  nova <- dplyr::bind_rows(agregados)
  mensal_por_arquivo <- dplyr::bind_rows(mensais)
  resumo_arquivos <- dplyr::bind_rows(resumos)
  
  referencia58 <- tibble::as_tibble(anterior) |>
    dplyr::transmute(
      ano_arquivo = as.integer(ano_arquivo),
      ano = as.integer(ano),
      codigo_original = limpar(codigo_original),
      registros_58 = as.double(registros_csv)
    ) |>
    dplyr::group_by(ano_arquivo, ano, codigo_original) |>
    dplyr::summarise(
      registros_58 = sum(registros_58),
      .groups = "drop"
    )
  
  comparacao58 <- dplyr::full_join(
    referencia58,
    nova,
    by = c("ano_arquivo", "ano", "codigo_original"),
    relationship = "one-to-one",
    na_matches = "na"
  ) |>
    dplyr::mutate(
      registros_58 = dplyr::coalesce(registros_58, 0),
      registros_csv = dplyr::coalesce(registros_csv, 0),
      diferenca = registros_csv - registros_58
    )
  
  divergencias58 <- comparacao58 |>
    dplyr::filter(diferenca != 0)
  
  conferencia58 <- comparacao58 |>
    dplyr::group_by(ano_arquivo) |>
    dplyr::summarise(
      total_58 = sum(registros_58),
      total_79 = sum(registros_csv),
      combinacoes_divergentes = sum(diferenca != 0),
      soma_diferencas_absolutas = sum(abs(diferenca)),
      .groups = "drop"
    )
  
  message("4/5 — Organizando os meses e comparações municipais...")
  
  mensal_observado <- mensal_por_arquivo |>
    dplyr::group_by(codigo_ibge, ano, mes) |>
    dplyr::summarise(
      registros_csv_brutos = sum(registros_csv_brutos),
      .groups = "drop"
    )
  
  grade <- expand.grid(
    codigo_ibge = selecionados,
    ano = anos,
    mes = 1:12,
    stringsAsFactors = FALSE
  )
  
  mensal_completo <- dplyr::left_join(
    tibble::as_tibble(grade),
    mensal_observado,
    by = c("codigo_ibge", "ano", "mes"),
    relationship = "one-to-one"
  ) |>
    dplyr::mutate(
      # Zero significa nenhuma linha localizada nesses CSVs.
      # Não modifica casos na base analítica.
      registros_csv_brutos = dplyr::coalesce(
        registros_csv_brutos, 0
      )
    ) |>
    dplyr::arrange(codigo_ibge, ano, mes)
  
  resumo_municipal <- mensal_completo |>
    dplyr::group_by(codigo_ibge, ano) |>
    dplyr::summarise(
      registros_csv_brutos = sum(registros_csv_brutos),
      meses_com_registros = sum(registros_csv_brutos > 0),
      registros_jan_jun = sum(registros_csv_brutos[mes <= 6]),
      registros_jul_dez = sum(registros_csv_brutos[mes >= 7]),
      registros_out_dez = sum(registros_csv_brutos[mes >= 10]),
      meses_sem_registros = paste(
        sprintf("%02d", mes[registros_csv_brutos == 0]),
        collapse = ", "
      ),
      .groups = "drop"
    )
  
  esperado78 <- tibble::as_tibble(trajetorias) |>
    dplyr::transmute(
      codigo_ibge = as.character(codigo_ibge),
      ano = as.integer(ano),
      casos_atual_78 = as.double(casos_atual),
      casos_restrito_78 = as.double(casos_restrito)
    )
  
  if (anyDuplicated(esperado78[c("codigo_ibge", "ano")])) {
    stop("Chaves duplicadas na referência da etapa 78.")
  }
  
  comparacao78 <- dplyr::left_join(
    resumo_municipal,
    esperado78,
    by = c("codigo_ibge", "ano"),
    relationship = "one-to-one"
  ) |>
    dplyr::mutate(
      diferenca_bruto_menos_atual =
        registros_csv_brutos - casos_atual_78,
      situacao_comparacao = dplyr::if_else(
        diferenca_bruto_menos_atual == 0,
        "Igualdade numérica; critérios de classificação não auditados",
        "Diferença: revisar critérios e transformação"
      )
    )
  
  if (anyNA(comparacao78$casos_atual_78)) {
    stop("Município-ano sem referência na etapa 78.")
  }
  
  if (
    sum(resumo_municipal$registros_csv_brutos) !=
    sum(mensal_por_arquivo$registros_csv_brutos)
  ) {
    stop("Falha na reconciliação mensal.")
  }
  
  informacoes_depois <- file.info(arquivos)[, c("size", "mtime")]
  
  if (
    !identical(informacoes_antes, informacoes_depois) ||
    !identical(hashes_referencias, tools::md5sum(referencias))
  ) {
    stop("Uma entrada mudou durante a execução.")
  }
  
  notas <- c(
    "Leitura dos mesmos dois campos usados na etapa 58.",
    "Compatibilização parcial do DF reproduzida sem ampliação.",
    "Agregação dos quatro arquivos por ano civil da notificação.",
    "Nenhum filtro de classificação final aplicado.",
    "Numerador restrito não recontado nesta etapa.",
    "Igualdade numérica não comprova equivalência dos critérios.",
    "Meses sem linhas localizadas não comprovam ausência de doença.",
    "Registros em dezembro não comprovam cobertura completa.",
    "Datas de modificação local não são datas oficiais de extração.",
    "Registros sem data não podem ser atribuídos a um mês.",
    "A etapa não verifica duplicidade individual entre arquivos.",
    "Nenhum registro individual é salvo nos resultados.",
    "Nenhuma base analítica foi modificada."
  )
  
  resultado <- list(
    resumo_arquivos = resumo_arquivos,
    conferencia_etapa58 = conferencia58,
    divergencias_etapa58 = divergencias58,
    mensal_por_arquivo = mensal_por_arquivo,
    mensal_completo = mensal_completo,
    comparacao_etapa78 = comparacao78,
    notas = notas,
    hashes_referencias = hashes_referencias,
    data_execucao = as.character(Sys.time()),
    sessao = utils::sessionInfo()
  )
  
  message("5/5 — Salvando e relendo o relatório...")
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  
  arquivo_saida <- file.path(
    pasta_saida, "br_79_origem_cobertura_mensal.rds"
  )
  
  saveRDS(resultado, arquivo_saida)
  
  if (!identical(resultado, readRDS(arquivo_saida))) {
    stop("Falha na releitura do RDS.")
  }
  
  tabelas <- list(
    resumo_arquivos = resumo_arquivos,
    conferencia_etapa58 = conferencia58,
    divergencias_etapa58 = divergencias58,
    mensal_por_arquivo = mensal_por_arquivo,
    mensal_completo = mensal_completo,
    comparacao_etapa78 = comparacao78
  )
  
  for (nome in names(tabelas)) {
    
    destino <- file.path(
      pasta_saida, paste0("br_79_", nome, ".csv")
    )
    
    utils::write.csv(
      tabelas[[nome]],
      destino,
      row.names = FALSE,
      fileEncoding = "UTF-8",
      na = ""
    )
    
    relido <- utils::read.csv(
      destino,
      check.names = FALSE,
      fileEncoding = "UTF-8"
    )
    
    stopifnot(
      identical(dim(relido), dim(tabelas[[nome]])),
      identical(names(relido), names(tabelas[[nome]]))
    )
  }
  
  cat("\nARQUIVOS E LIMITES DAS DATAS DE NOTIFICAÇÃO\n")
  print(resumo_arquivos, n = Inf, width = Inf)
  
  cat("\nRECONCILIAÇÃO COM A ETAPA 58\n")
  print(conferencia58, n = Inf, width = Inf)
  
  cat("\nMAIORES DIVERGÊNCIAS COM A ETAPA 58\n")
  print(
    divergencias58 |>
      dplyr::arrange(dplyr::desc(abs(diferenca))) |>
      utils::head(20),
    width = Inf
  )
  
  cat("\nREGISTROS BRUTOS VERSUS NUMERADOR ATUAL DA ETAPA 78\n")
  print(
    comparacao78 |>
      dplyr::select(
        codigo_ibge, ano,
        registros_csv_brutos, casos_atual_78,
        diferenca_bruto_menos_atual
      ),
    n = Inf, width = Inf
  )
  
  cat("\nDISTRIBUIÇÃO TEMPORAL DOS MUNICÍPIOS — 2025\n")
  print(
    comparacao78 |>
      dplyr::filter(ano == 2025) |>
      dplyr::select(
        codigo_ibge, registros_csv_brutos,
        meses_com_registros,
        registros_jan_jun, registros_jul_dez,
        registros_out_dez, meses_sem_registros
      ),
    n = Inf, width = Inf
  )
  
  if (nrow(divergencias58) > 0L) {
    message(
      "\nATENÇÃO: a nova leitura diverge da etapa 58.",
      "\nO relatório foi salvo; revise antes de interpretar."
    )
  }
  
  message(
    "\nEtapa 79 concluída.",
    "\nLeitura original e distribuição mensal documentadas.",
    "\nClassificação final e completude da vigilância",
    " não certificadas por esta etapa.",
    "\nNenhuma base analítica alterada."
  )
  
  invisible(resultado)
}

origem79 <- executar_etapa79()