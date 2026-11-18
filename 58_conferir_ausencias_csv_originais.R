# ============================================================
# 58 — Conferir ausências diretamente nos CSV originais
# Leitura em blocos: residência e data de notificação.
# Não altera a base principal nem imputa zeros.
# ============================================================

executar_etapa58 <- function() {
  
  library(readr)
  library(dplyr)
  library(tibble)
  
  pasta <- "dados_tratados/integracao_nacional"
  
  arquivo40 <- file.path(
    pasta,
    "br_40_sinan_contagens_origem_notificacao.rds"
  )
  
  arquivo57 <- file.path(
    pasta,
    "br_57_auditoria_ausencias_municipais.rds"
  )
  
  arquivo55 <- file.path(
    pasta,
    "br_55_base_nacional_indicadores_2022_2025.rds"
  )
  
  if (!all(file.exists(c(arquivo40, arquivo57, arquivo55)))) {
    stop("Falta um dos arquivos das etapas 40, 55 ou 57.")
  }
  
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x == ""] <- NA_character_
    x
  }
  
  # Aceita explicitamente os formatos abaixo.
  # Datas não reconhecidas interrompem a conferência.
  converter_datas <- function(x) {
    
    x <- limpar(x)
    saida <- as.Date(rep(NA_character_, length(x)))
    
    formatos <- c(
      "^[0-9]{4}-[0-9]{2}-[0-9]{2}$" = "%Y-%m-%d",
      "^[0-9]{2}/[0-9]{2}/[0-9]{4}$" = "%d/%m/%Y",
      "^[0-9]{4}/[0-9]{2}/[0-9]{2}$" = "%Y/%m/%d"
    )
    
    for (padrao in names(formatos)) {
      idx <- which(!is.na(x) & grepl(padrao, x))
      
      if (length(idx) > 0L) {
        saida[idx] <- suppressWarnings(
          parse_date(x[idx], format = formatos[[padrao]])
        )
      }
    }
    
    invalidas <- !is.na(x) & is.na(saida)
    
    if (any(invalidas)) {
      stop(
        "Formato ou data inválida em DT_NOTIFIC. Exemplos: ",
        paste(head(unique(x[invalidas]), 5), collapse = ", "),
        ". Nenhuma base foi alterada."
      )
    }
    
    saida
  }
  
  localizar <- function(ano) {
    
    diretorio <- file.path("dados_brutos/dengue", ano)
    
    candidatos <- list.files(
      diretorio,
      recursive = TRUE,
      full.names = TRUE
    )
    
    nome <- paste0("DENGBR", substr(ano, 3, 4), ".CSV")
    
    encontrados <- candidatos[
      toupper(basename(candidatos)) == nome
    ]
    
    if (length(encontrados) != 1L) {
      stop(
        "Esperado exatamente um ", nome,
        " dentro de ", diretorio,
        "; encontrados: ", length(encontrados)
      )
    }
    
    encontrados
  }
  
  detectar_separador <- function(arquivo) {
    
    validos <- character()
    
    for (sep in c(",", ";", "\t")) {
      
      cabecalho <- tryCatch(
        suppressWarnings(
          read_delim(
            arquivo,
            delim = sep,
            n_max = 0,
            col_types = cols(.default = col_character()),
            locale = locale(encoding = "Latin1"),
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
      stop("Não foi possível identificar o separador de: ", arquivo)
    }
    
    validos
  }
  
  message("1/5 — Localizando os arquivos e lendo as referências...")
  
  anos <- 2022:2025
  arquivos <- vapply(anos, localizar, character(1))
  
  antiga <- readRDS(arquivo40) |>
    as_tibble()
  
  auditoria57 <- readRDS(arquivo57)
  
  base <- readRDS(arquivo55) |>
    as_tibble()
  
  stopifnot(
    all(c(
      "ano_arquivo", "ano", "ID_MN_RESI", "registros"
    ) %in% names(antiga)),
    !anyNA(antiga$registros),
    all(antiga$registros >= 0)
  )
  
  referencia <- antiga |>
    transmute(
      ano_arquivo = as.integer(ano_arquivo),
      ano = as.integer(ano),
      codigo_original = limpar(ID_MN_RESI),
      quantidade = as.double(registros)
    ) |>
    group_by(ano_arquivo, ano, codigo_original) |>
    summarise(
      registros_etapa40 = sum(quantidade),
      .groups = "drop"
    )
  
  stopifnot(setequal(unique(referencia$ano_arquivo), anos))
  
  message("2/5 — Relendo os CSV originais em blocos...")
  
  agregados <- list()
  resumos <- list()
  
  for (i in seq_along(arquivos)) {
    
    arquivo <- arquivos[[i]]
    ano_arquivo_atual <- anos[[i]]
    separador <- detectar_separador(arquivo)
    
    message(
      "Arquivo ", i, "/4: ", basename(arquivo),
      " — aguarde a leitura completa."
    )
    
    blocos <- list()
    total_lido <- 0
    datas_ausentes <- 0
    
    callback <- SideEffectChunkCallback$new(function(x, pos) {
      
      if (nrow(problems(x)) > 0L) {
        stop(
          "Problema de leitura no arquivo ",
          basename(arquivo),
          ", bloco iniciado na posição ", pos,
          ". Conferência interrompida."
        )
      }
      
      datas <- converter_datas(x$DT_NOTIFIC)
      
      total_lido <<- total_lido + nrow(x)
      datas_ausentes <<- datas_ausentes + sum(is.na(datas))
      
      bloco <- tibble(
        ano = as.integer(format(datas, "%Y")),
        codigo_original = limpar(x$ID_MN_RESI)
      ) |>
        count(
          ano, codigo_original,
          name = "registros_bloco"
        )
      
      blocos[[length(blocos) + 1L]] <<- bloco
      
      if (length(blocos) %% 10L == 0L) {
        message(
          "  Lidos: ",
          format(
            total_lido,
            big.mark = ".",
            decimal.mark = ",",
            scientific = FALSE
          )
        )
      }
      
      invisible(NULL)
    })
    
    read_delim_chunked(
      arquivo,
      delim = separador,
      callback = callback,
      chunk_size = 100000,
      col_types = cols_only(
        ID_MN_RESI = col_character(),
        DT_NOTIFIC = col_character()
      ),
      locale = locale(encoding = "Latin1"),
      na = c("", "NA"),
      trim_ws = TRUE,
      progress = FALSE
    )
    
    agregado <- bind_rows(blocos) |>
      group_by(ano, codigo_original) |>
      summarise(
        registros_csv = sum(as.double(registros_bloco)),
        .groups = "drop"
      ) |>
      mutate(ano_arquivo = ano_arquivo_atual, .before = 1)
    
    stopifnot(sum(agregado$registros_csv) == total_lido)
    
    agregados[[i]] <- agregado
    
    resumos[[i]] <- tibble(
      ano_arquivo = ano_arquivo_atual,
      arquivo = basename(arquivo),
      registros_lidos = total_lido,
      datas_ausentes = datas_ausentes,
      registros_fora_2022_2025 = sum(
        agregado$registros_csv[
          !is.na(agregado$ano) &
            !(agregado$ano %in% 2022:2025)
        ]
      )
    )
    
    rm(blocos)
    invisible(gc())
  }
  
  nova <- bind_rows(agregados)
  resumo_arquivos <- bind_rows(resumos)
  
  message("3/5 — Comparando os CSV com a etapa 40...")
  
  # Os zeros abaixo servem somente à comparação das agregações.
  # Não são atribuídos às contagens da base municipal.
  comparacao <- full_join(
    referencia,
    nova,
    by = c("ano_arquivo", "ano", "codigo_original"),
    relationship = "one-to-one",
    na_matches = "na"
  ) |>
    mutate(
      registros_etapa40 = coalesce(registros_etapa40, 0),
      registros_csv = coalesce(registros_csv, 0),
      diferenca = registros_csv - registros_etapa40
    )
  
  divergencias <- comparacao |>
    filter(diferenca != 0) |>
    arrange(desc(abs(diferenca)))
  
  conferencia <- comparacao |>
    group_by(ano_arquivo) |>
    summarise(
      total_etapa40 = sum(registros_etapa40),
      total_csv = sum(registros_csv),
      combinacoes_divergentes = sum(diferenca != 0),
      soma_diferencas_absolutas = sum(abs(diferenca)),
      .groups = "drop"
    )
  
  message("4/5 — Procurando os municípios-ano ausentes...")
  
  mapa <- base |>
    distinct(codigo_ibge) |>
    mutate(codigo_seis = substr(codigo_ibge, 1, 6))
  
  stopifnot(
    !anyNA(mapa$codigo_ibge),
    anyDuplicated(mapa$codigo_seis) == 0L
  )
  
  localidades_df <- c(
    "539902", "539903", "539904", "539905", "539906",
    "539907", "539908", "539909", "539910", "539912",
    "539914", "539915", "539916", "539918", "539919",
    "539920", "539921", "539924", "539926", "539927"
  )
  
  mapeada <- nova |>
    filter(ano %in% 2022:2025) |>
    left_join(
      mapa |> rename(codigo_direto = codigo_ibge),
      by = c("codigo_original" = "codigo_seis"),
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    mutate(
      codigo_ibge = case_when(
        !is.na(codigo_direto) ~ codigo_direto,
        codigo_original %in% mapa$codigo_ibge ~ codigo_original,
        codigo_original %in% localidades_df ~ "5300108",
        TRUE ~ NA_character_
      )
    )
  
  pendencias_codigo <- mapeada |>
    filter(is.na(codigo_ibge)) |>
    group_by(ano, codigo_original) |>
    summarise(
      registros_csv = sum(registros_csv),
      .groups = "drop"
    )
  
  municipal <- mapeada |>
    filter(!is.na(codigo_ibge)) |>
    group_by(codigo_ibge, ano) |>
    summarise(
      registros_csv_localizados = sum(registros_csv),
      .groups = "drop"
    )
  
  ausencias_verificadas <- as_tibble(auditoria57$ausencias) |>
    left_join(
      municipal,
      by = c("codigo_ibge", "ano"),
      relationship = "one-to-one"
    ) |>
    mutate(
      resultado_verificacao = if_else(
        is.na(registros_csv_localizados),
        "Sem registros localizados nos CSV",
        "Registros encontrados nos CSV: revisar"
      )
    )
  
  resumo_ausencias <- ausencias_verificadas |>
    count(ano, resultado_verificacao, name = "municipios")
  
  registros_recuperados <- ausencias_verificadas |>
    filter(!is.na(registros_csv_localizados))
  
  message("5/5 — Salvando e relendo o relatório de conferência...")
  
  resultado <- list(
    resumo_arquivos = as.data.frame(resumo_arquivos),
    conferencia = as.data.frame(conferencia),
    divergencias = as.data.frame(divergencias),
    resumo_ausencias = as.data.frame(resumo_ausencias),
    ausencias_verificadas = as.data.frame(ausencias_verificadas),
    registros_recuperados = as.data.frame(registros_recuperados),
    pendencias_codigo = as.data.frame(pendencias_codigo),
    agregacao_csv = as.data.frame(nova),
    arquivos = arquivos,
    data_conferencia = as.character(Sys.time()),
    notas = c(
      "CSV originais relidos em blocos.",
      "Campos: ID_MN_RESI e DT_NOTIFIC.",
      "Comparação por arquivo, ano da notificação e código original.",
      "Registros fora de 2022–2025 preservados na comparação.",
      "Compatibilização parcial do DF mantida.",
      "Ausência de registros não comprova ausência real de doença.",
      "Esta conferência não certifica cobertura completa da vigilância.",
      "Nenhuma contagem da base principal foi modificada.",
      "Nenhum registro individual foi salvo por esta etapa."
    )
  )
  
  saida <- file.path(
    pasta,
    "br_58_conferencia_csv_originais.rds"
  )
  
  saveRDS(resultado, saida, version = 2, compress = FALSE)
  stopifnot(identical(resultado, readRDS(saida)))
  
  cat("\nLEITURA DOS ARQUIVOS ORIGINAIS\n")
  print(resumo_arquivos, n = Inf, width = Inf)
  
  cat("\nCOMPARAÇÃO COM A ETAPA 40\n")
  print(conferencia, n = Inf, width = Inf)
  
  cat("\nMAIORES DIVERGÊNCIAS\n")
  print(head(divergencias, 20), width = Inf)
  
  cat("\nVERIFICAÇÃO DOS MUNICÍPIOS-ANO AUSENTES\n")
  print(resumo_ausencias, n = Inf, width = Inf)
  
  cat("\nREGISTROS ENCONTRADOS PARA AUSÊNCIAS ANTERIORES\n")
  print(registros_recuperados, n = 20, width = Inf)
  
  cat("\nCÓDIGOS PENDENTES — RESUMO ANUAL\n")
  print(
    pendencias_codigo |>
      group_by(ano) |>
      summarise(
        registros_sem_correspondencia = sum(registros_csv),
        .groups = "drop"
      ),
    n = Inf, width = Inf
  )
  
  if (
    nrow(divergencias) == 0L &&
    nrow(registros_recuperados) == 0L &&
    all(resumo_arquivos$datas_ausentes == 0)
  ) {
    message(
      "\nEtapa 58 concluída.",
      "\nCSV e agregação anterior reconciliados.",
      "\nAusências anteriores confirmadas nos arquivos consultados."
    )
  } else {
    message(
      "\nEtapa 58 concluída com pendências.",
      "\nRevise divergências, datas ou registros recuperados ",
      "antes de definir o tratamento das ausências."
    )
  }
  
  message("\nBase principal preservada; nenhum zero imputado.")
  
  invisible(resultado)
}

conferencia58 <- executar_etapa58()