# ============================================================
# 42 — Correspondências candidatas entre DBF e e-SUS VS
#
# Não exclui registros e não integra as bases.
# Não exibe nem salva números de notificação.
# Período da comparação: notificação em 2022–2024.
# ============================================================

library(dplyr)
library(readr)
library(tibble)

executar_etapa42 <- function() {
  
  pasta_dbf <- "W:/Arquivos Unificados"
  pasta_es <- "dados_brutos/dengue_es"
  pasta_relatorios <- "resultados/tabelas"
  
  arquivos_dbf <- file.path(
    pasta_dbf,
    paste0("DENGN", 22:25, "SI.DBF")
  )
  
  arquivos_es <- file.path(
    pasta_es,
    c(
      "dengue_2020_2022.csv",
      "DENGUE_2023.csv",
      "DENGUE_2024.csv"
    )
  )
  
  faltantes <- c(arquivos_dbf, arquivos_es)
  faltantes <- faltantes[!file.exists(faltantes)]
  
  if (length(faltantes) > 0L) {
    stop(
      "Arquivos não encontrados:\n",
      paste(faltantes, collapse = "\n"),
      "\nConfira pasta_dbf e pasta_es no início do script."
    )
  }
  
  dir.create(
    pasta_relatorios,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x %in% c("", "NA", "NULL")] <- NA_character_
    x
  }
  
  # Apenas números inteiros escritos como texto.
  # Não remove zeros iniciais do número de notificação.
  numero_notificacao <- function(x) {
    x <- limpar(x)
    valido <- !is.na(x) & grepl("^[0-9]+$", x)
    x[!valido] <- NA_character_
    x
  }
  
  municipio6 <- function(x) {
    x <- limpar(x)
    valido <- !is.na(x) & grepl("^[0-9]{6,7}$", x)
    x[!valido] <- NA_character_
    substr(x, 1, 6)
  }
  
  cnes7 <- function(x) {
    x <- limpar(x)
    valido <- !is.na(x) & grepl("^[0-9]{1,7}$", x)
    x[!valido] <- NA_character_
    
    resultado <- rep(NA_character_, length(x))
    resultado[valido] <- sprintf(
      "%07d",
      as.integer(x[valido])
    )
    
    resultado[resultado %in% "0000000"] <- NA_character_
    resultado
  }
  
  converter_datas <- function(x) {
    
    x <- limpar(x)
    valores <- unique(x)
    datas <- as.Date(rep(NA_character_, length(valores)))
    
    formatos <- c(
      "%Y-%m-%d",
      "%d/%m/%Y",
      "%Y/%m/%d",
      "%d-%m-%Y",
      "%Y%m%d"
    )
    
    for (formato in formatos) {
      
      pendentes <- which(is.na(datas) & !is.na(valores))
      
      if (length(pendentes) == 0L) break
      
      candidatas <- suppressWarnings(
        as.Date(valores[pendentes], format = formato)
      )
      
      validas <- !is.na(candidatas) &
        format(candidatas, formato) == valores[pendentes]
      
      validas[is.na(validas)] <- FALSE
      
      datas[pendentes[validas]] <- candidatas[validas]
    }
    
    datas[match(x, valores)]
  }
  
  padronizar <- function(x, fonte) {
    
    x |>
      mutate(
        fonte = fonte,
        numero = numero_notificacao(numero_original),
        data = converter_datas(data_original),
        unidade = cnes7(unidade_original),
        municipio_notificacao = municipio6(municipio_not_original),
        municipio_residencia = municipio6(municipio_res_original),
        ano = as.integer(format(data, "%Y")),
        envolve_es =
          substr(municipio_notificacao, 1, 2) %in% "32" |
          substr(municipio_residencia, 1, 2) %in% "32",
        no_periodo = ano %in% 2022:2024
      )
  }
  
  # ----------------------------------------------------------
  # Leitor de campos selecionados de DBF dBASE III (0x03).
  # Lê registros em blocos e verifica sua estrutura.
  # ----------------------------------------------------------
  
  ler_dbf_es <- function(arquivo) {
    
    conexao <- file(arquivo, open = "rb")
    on.exit(close(conexao), add = TRUE)
    
    cab <- readBin(conexao, "raw", n = 32L)
    
    if (length(cab) != 32L || as.integer(cab[1]) != 3L) {
      stop("Formato DBF diferente do esperado: ", basename(arquivo))
    }
    
    inteiro_le <- function(bytes) {
      sum(as.integer(bytes) * 256^(seq_along(bytes) - 1))
    }
    
    total <- inteiro_le(cab[5:8])
    tamanho_cab <- inteiro_le(cab[9:10])
    tamanho_reg <- inteiro_le(cab[11:12])
    
    quantidade_campos <- (tamanho_cab - 33) / 32
    
    if (
      quantidade_campos < 1 ||
      quantidade_campos != floor(quantidade_campos)
    ) {
      stop("Estrutura de cabeçalho inesperada.")
    }
    
    descritores <- readBin(
      conexao,
      "raw",
      n = quantidade_campos * 32
    )
    
    if (length(descritores) != quantidade_campos * 32) {
      stop("Cabeçalho DBF incompleto.")
    }
    
    descritores <- matrix(descritores, nrow = 32)
    
    nomes <- vapply(
      seq_len(ncol(descritores)),
      function(j) {
        bytes <- descritores[1:11, j]
        fim <- which(bytes == as.raw(0))
        if (length(fim) > 0L) {
          bytes <- bytes[seq_len(fim[[1]] - 1L)]
        }
        toupper(rawToChar(bytes))
      },
      character(1)
    )
    
    larguras <- as.integer(descritores[17, ])
    tipos <- vapply(
      seq_len(ncol(descritores)),
      function(j) rawToChar(descritores[12, j]),
      character(1)
    )
    
    if (
      anyDuplicated(nomes) ||
      sum(larguras) + 1 != tamanho_reg
    ) {
      stop("Larguras ou nomes incompatíveis no DBF.")
    }
    
    campos <- c(
      "NU_NOTIFIC", "DT_NOTIFIC", "ID_UNIDADE",
      "ID_MUNICIP", "ID_MN_RESI"
    )
    
    posicoes <- match(campos, nomes)
    
    if (anyNA(posicoes)) {
      stop(
        "Campos ausentes no DBF: ",
        paste(campos[is.na(posicoes)], collapse = ", ")
      )
    }
    
    if (!all(tipos[posicoes] %in% c("C", "N", "D"))) {
      stop("Tipo de campo DBF não suportado nesta leitura.")
    }
    
    inicios <- 2L + c(0L, head(cumsum(larguras), -1L))
    
    terminador <- readBin(conexao, "raw", n = 1L)
    
    if (!identical(terminador, as.raw(13))) {
      stop("Terminador do cabeçalho DBF inesperado.")
    }
    
    seek(conexao, where = tamanho_cab, origin = "start")
    
    partes <- list()
    lidos <- 0
    excluidos <- 0
    contador <- 0L
    
    while (lidos < total) {
      
      n_bloco <- min(25000, total - lidos)
      
      bytes <- readBin(
        conexao,
        "raw",
        n = n_bloco * tamanho_reg
      )
      
      if (length(bytes) != n_bloco * tamanho_reg) {
        stop("Bloco DBF incompleto: ", basename(arquivo))
      }
      
      matriz <- matrix(bytes, nrow = tamanho_reg)
      
      marcadores <- as.integer(matriz[1, ])
      
      if (!all(marcadores %in% c(32L, 42L))) {
        stop("Marcador de registro DBF inesperado.")
      }
      
      ativos <- marcadores == 32L
      excluidos <- excluidos + sum(!ativos)
      
      extrair <- function(campo, colunas) {
        
        j <- match(campo, nomes)
        largura <- larguras[[j]]
        
        if (length(colunas) == 0L) return(character())
        
        linhas <- seq.int(
          inicios[[j]],
          length.out = largura
        )
        
        vetor <- as.vector(
          matriz[linhas, colunas, drop = FALSE]
        )
        
        # Os campos selecionados devem conter ASCII.
        if (any(as.integer(vetor) > 127L)) {
          stop("Conteúdo não ASCII em campo selecionado: ", campo)
        }
        
        vetor[vetor == as.raw(0)] <- as.raw(32)
        texto <- rawToChar(vetor)
        
        inicio_texto <- seq.int(
          1L,
          by = largura,
          length.out = length(colunas)
        )
        
        trimws(
          substring(
            texto,
            inicio_texto,
            inicio_texto + largura - 1L
          )
        )
      }
      
      indices <- which(ativos)
      
      residencia <- extrair("ID_MN_RESI", indices)
      notificacao <- extrair("ID_MUNICIP", indices)
      
      manter <- substr(residencia, 1, 2) %in% "32" |
        substr(notificacao, 1, 2) %in% "32"
      
      selecionados <- indices[manter]
      
      if (length(selecionados) > 0L) {
        
        contador <- contador + 1L
        
        partes[[contador]] <- tibble(
          numero_original = extrair("NU_NOTIFIC", selecionados),
          data_original = extrair("DT_NOTIFIC", selecionados),
          unidade_original = extrair("ID_UNIDADE", selecionados),
          municipio_not_original = notificacao[manter],
          municipio_res_original = residencia[manter]
        )
      }
      
      lidos <- lidos + n_bloco
      
      if (lidos %% 500000 == 0 || lidos == total) {
        message(
          "   Lidos: ", lidos, " / ", total
        )
      }
    }
    
    modelo <- tibble(
      numero_original = character(),
      data_original = character(),
      unidade_original = character(),
      municipio_not_original = character(),
      municipio_res_original = character()
    )
    
    list(
      dados = bind_rows(c(list(modelo), partes)),
      resumo = tibble(
        arquivo = basename(arquivo),
        registros_declarados = total,
        registros_lidos = lidos,
        marcados_excluidos = excluidos,
        registros_ativos = lidos - excluidos
      )
    )
  }
  
  message("1/4 — Lendo campos selecionados dos DBF...")
  
  nacionais <- list()
  leituras <- list()
  
  for (i in seq_along(arquivos_dbf)) {
    
    message("Arquivo: ", basename(arquivos_dbf[[i]]))
    
    resultado <- ler_dbf_es(arquivos_dbf[[i]])
    nacionais[[i]] <- resultado$dados
    leituras[[i]] <- resultado$resumo
    
    rm(resultado)
    invisible(gc())
  }
  
  nacional <- padronizar(
    bind_rows(nacionais),
    "DBF nacional"
  )
  
  rm(nacionais)
  invisible(gc())
  
  message("2/4 — Lendo campos selecionados do e-SUS VS...")
  
  estaduais <- list()
  
  campos_es <- c(
    "NUM_NOTIFICACAO", "DATA_NOTIFICACAO", "CNES",
    "CODIGO_IBGE_UNIDADE", "IBGE_CODE_PACIENTE"
  )
  
  for (i in seq_along(arquivos_es)) {
    
    dados <- read_csv(
      arquivos_es[[i]],
      col_select = all_of(campos_es),
      col_types = cols(.default = col_character()),
      locale = locale(encoding = "Windows-1252"),
      show_col_types = FALSE,
      progress = FALSE,
      lazy = FALSE,
      num_threads = 1
    )
    
    if (nrow(problems(dados)) > 0L) {
      stop("Problemas na leitura de: ", basename(arquivos_es[[i]]))
    }
    
    estaduais[[i]] <- dados |>
      transmute(
        numero_original = NUM_NOTIFICACAO,
        data_original = DATA_NOTIFICACAO,
        unidade_original = CNES,
        municipio_not_original = CODIGO_IBGE_UNIDADE,
        municipio_res_original = IBGE_CODE_PACIENTE
      )
  }
  
  estadual <- padronizar(
    bind_rows(estaduais),
    "e-SUS VS"
  )
  
  rm(estaduais, dados)
  invisible(gc())
  
  # As cópias dos CSV estaduais permanecem nesta conferência.
  # Chaves repetidas serão explicitamente consideradas ambíguas.
  todos <- bind_rows(nacional, estadual) |>
    filter(envolve_es)
  
  qualidade <- todos |>
    group_by(fonte) |>
    summarise(
      registros_envolvendo_es = n(),
      sem_data_convertida = sum(is.na(data)),
      fora_periodo_com_data = sum(!is.na(data) & !no_periodo),
      no_periodo = sum(no_periodo),
      .groups = "drop"
    )
  
  base <- todos |>
    filter(no_periodo) |>
    mutate(
      chave_completa =
        !is.na(numero) &
        !is.na(data) &
        !is.na(unidade) &
        !is.na(municipio_notificacao)
    )
  
  preenchimento <- base |>
    group_by(fonte, ano) |>
    summarise(
      registros = n(),
      numero_invalido_ou_ausente = sum(is.na(numero)),
      unidade_invalida_ou_ausente = sum(is.na(unidade)),
      municipio_not_invalido_ou_ausente =
        sum(is.na(municipio_notificacao)),
      chaves_completas = sum(chave_completa),
      .groups = "drop"
    )
  
  message("3/4 — Comparando chaves completas...")
  
  chaves <- c(
    "numero", "data", "unidade", "municipio_notificacao"
  )
  
  grupos <- base |>
    filter(chave_completa) |>
    group_by(fonte, across(all_of(chaves))) |>
    summarise(
      quantidade = n(),
      residencia = first(municipio_residencia),
      .groups = "drop"
    )
  
  esquerda <- grupos |>
    filter(fonte == "DBF nacional") |>
    select(-fonte) |>
    rename(
      n_nacional = quantidade,
      residencia_nacional = residencia
    )
  
  direita <- grupos |>
    filter(fonte == "e-SUS VS") |>
    select(-fonte) |>
    rename(
      n_estadual = quantidade,
      residencia_estadual = residencia
    )
  
  comparacao <- full_join(
    esquerda,
    direita,
    by = chaves,
    relationship = "one-to-one",
    na_matches = "never"
  ) |>
    mutate(
      ano = as.integer(format(data, "%Y")),
      
      situacao = case_when(
        is.na(n_nacional) ~ "Chave somente no e-SUS VS",
        is.na(n_estadual) ~ "Chave somente no DBF nacional",
        n_nacional > 1L | n_estadual > 1L ~
          "Chave presente nas duas fontes, mas repetida",
        is.na(residencia_nacional) |
          is.na(residencia_estadual) ~
          "Par unico; residencia incompleta",
        residencia_nacional != residencia_estadual ~
          "Par unico; residencia discordante",
        TRUE ~ "Par unico; residencia concordante"
      )
    )
  
  resumo_pares <- comparacao |>
    group_by(ano, situacao) |>
    summarise(
      chaves = n(),
      registros_nacionais = sum(n_nacional, na.rm = TRUE),
      registros_estaduais = sum(n_estadual, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Conferir que nenhum registro com chave completa se perdeu.
  stopifnot(
    sum(comparacao$n_nacional, na.rm = TRUE) ==
      sum(base$fonte == "DBF nacional" & base$chave_completa),
    
    sum(comparacao$n_estadual, na.rm = TRUE) ==
      sum(base$fonte == "e-SUS VS" & base$chave_completa)
  )
  
  message("4/4 — Salvando apenas os relatórios agregados...")
  
  relatorios <- list(
    br_42_leitura_dbf = bind_rows(leituras),
    br_42_qualidade_datas = qualidade,
    br_42_preenchimento_chaves = preenchimento,
    br_42_correspondencias_candidatas = resumo_pares
  )
  
  for (nome in names(relatorios)) {
    write_excel_csv2(
      relatorios[[nome]],
      file.path(pasta_relatorios, paste0(nome, ".csv"))
    )
  }
  
  writeLines(
    c(
      "ETAPA 42 — CORRESPONDENCIAS CANDIDATAS",
      paste("Processamento:", Sys.Date()),
      "Recorte: registros envolvendo ES, notificados em 2022–2024.",
      "Lidos os quatro DBF nacionais e os três CSV estaduais.",
      "Chave: número, data, CNES e município de notificação.",
      "Número de notificação: zeros iniciais preservados.",
      "CNES numérico: padronizado em sete dígitos.",
      "Município: seis primeiros dígitos, sem validar a existência.",
      "Chaves incompletas não são cruzadas.",
      "Chaves repetidas são sinalizadas como ambíguas.",
      "CSV estaduais brutos utilizados: cópias não removidas.",
      "Correspondência candidata não confirma identidade individual.",
      "Ausência de correspondência não comprova caso adicional.",
      "Nenhuma exclusão, soma ou substituição de casos.",
      "Somente relatórios agregados foram salvos."
    ),
    file.path(pasta_relatorios, "br_42_notas.txt")
  )
  
  cat("\nQUALIDADE DAS DATAS\n")
  print(as_tibble(qualidade), n = Inf, width = Inf)
  
  cat("\nPREENCHIMENTO DAS CHAVES\n")
  print(as_tibble(preenchimento), n = Inf, width = Inf)
  
  cat("\nCORRESPONDÊNCIAS CANDIDATAS\n")
  print(as_tibble(resumo_pares), n = Inf, width = Inf)
  
  message(
    "\nEtapa 42 concluída.",
    "\nRelatórios agregados salvos.",
    "\nNenhum registro foi excluído ou integrado."
  )
}

executar_etapa42()