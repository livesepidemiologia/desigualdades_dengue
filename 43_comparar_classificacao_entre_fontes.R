# ============================================================
# 43 — Comparar classificação entre DBF nacional e e-SUS VS
#
# Recorte: registros envolvendo ES, notificação em 2022–2024.
# Chave: número + data + unidade + município de notificação.
#
# Correspondências são candidatas.
# Não deduplica, não soma e não substitui registros.
# Salva somente relatórios agregados.
# ============================================================

library(dplyr)
library(readr)
library(tibble)

executar_etapa43 <- function() {
  
  pasta_dbf <- "W:/Arquivos Unificados"
  pasta_es <- "dados_brutos/dengue_es"
  pasta_saida <- "resultados/tabelas"
  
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
      paste(faltantes, collapse = "\n")
    )
  }
  
  dir.create(
    pasta_saida,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x %in% c("", "NA", "NULL")] <- NA_character_
    x
  }
  
  municipio6 <- function(x) {
    x <- limpar(x)
    valido <- !is.na(x) & grepl("^[0-9]{6,7}$", x)
    x[!valido] <- NA_character_
    substr(x, 1, 6)
  }
  
  numero_notificacao <- function(x) {
    x <- limpar(x)
    valido <- !is.na(x) & grepl("^[0-9]+$", x)
    x[!valido] <- NA_character_
    x
  }
  
  cnes7 <- function(x) {
    x <- limpar(x)
    valido <- !is.na(x) & grepl("^[0-9]{1,7}$", x)
    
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
    
    for (formato in c(
      "%Y-%m-%d", "%d/%m/%Y", "%Y/%m/%d",
      "%d-%m-%Y", "%Y%m%d"
    )) {
      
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
  
  grupo_classificacao <- function(x) {
    case_when(
      is.na(x) ~ "Ausente",
      x == "5" ~ "5 — Descartado",
      x == "10" ~ "10 — Dengue",
      x == "11" ~ "11 — Dengue com sinais de alarme",
      x == "12" ~ "12 — Dengue grave",
      x == "13" ~ "13 — Chikungunya",
      TRUE ~ paste0("Outro código: ", x)
    )
  }
  
  # ----------------------------------------------------------
  # Leitura seletiva de DBF em blocos.
  # ----------------------------------------------------------
  
  ler_dbf <- function(arquivo) {
    
    conexao <- file(arquivo, "rb")
    on.exit(close(conexao), add = TRUE)
    
    cab <- readBin(conexao, "raw", n = 32L)
    
    if (length(cab) != 32L || as.integer(cab[1]) != 3L) {
      stop("Formato DBF inesperado: ", basename(arquivo))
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
      stop("Cabeçalho DBF incompatível.")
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
    
    campos <- c(
      "NU_NOTIFIC", "DT_NOTIFIC", "ID_UNIDADE",
      "ID_MUNICIP", "ID_MN_RESI", "CLASSI_FIN"
    )
    
    posicoes <- match(campos, nomes)
    
    if (
      anyDuplicated(nomes) ||
      anyNA(posicoes) ||
      sum(larguras) + 1 != tamanho_reg
    ) {
      stop("Campos ou estrutura incompatíveis: ", basename(arquivo))
    }
    
    if (!all(tipos[posicoes] %in% c("C", "N", "D"))) {
      stop("Tipo de campo não suportado.")
    }
    
    inicios <- 2L + c(0L, head(cumsum(larguras), -1L))
    
    if (!identical(
      readBin(conexao, "raw", n = 1L),
      as.raw(13)
    )) {
      stop("Terminador de cabeçalho inesperado.")
    }
    
    seek(conexao, where = tamanho_cab, origin = "start")
    
    partes <- list()
    lidos <- 0
    excluidos <- 0
    
    while (lidos < total) {
      
      n_bloco <- min(25000, total - lidos)
      
      bytes <- readBin(
        conexao,
        "raw",
        n = n_bloco * tamanho_reg
      )
      
      if (length(bytes) != n_bloco * tamanho_reg) {
        stop("Bloco DBF incompleto.")
      }
      
      matriz <- matrix(bytes, nrow = tamanho_reg)
      marcadores <- as.integer(matriz[1, ])
      
      if (!all(marcadores %in% c(32L, 42L))) {
        stop("Marcador de registro inesperado.")
      }
      
      excluidos <- excluidos + sum(marcadores == 42L)
      
      extrair <- function(campo, colunas) {
        
        if (length(colunas) == 0L) return(character())
        
        j <- match(campo, nomes)
        largura <- larguras[[j]]
        
        linhas <- seq.int(
          inicios[[j]],
          length.out = largura
        )
        
        vetor <- as.vector(
          matriz[linhas, colunas, drop = FALSE]
        )
        
        if (any(as.integer(vetor) > 127L)) {
          stop("Conteúdo não ASCII em: ", campo)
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
      
      ativos <- which(marcadores == 32L)
      residencia <- extrair("ID_MN_RESI", ativos)
      notificacao <- extrair("ID_MUNICIP", ativos)
      
      manter <- substr(residencia, 1, 2) %in% "32" |
        substr(notificacao, 1, 2) %in% "32"
      
      selecionados <- ativos[manter]
      
      if (length(selecionados) > 0L) {
        partes[[length(partes) + 1L]] <- tibble(
          numero_original = extrair("NU_NOTIFIC", selecionados),
          data_original = extrair("DT_NOTIFIC", selecionados),
          unidade_original = extrair("ID_UNIDADE", selecionados),
          municipio_not_original = notificacao[manter],
          municipio_res_original = residencia[manter],
          classificacao_original = extrair("CLASSI_FIN", selecionados)
        )
      }
      
      lidos <- lidos + n_bloco
      
      if (lidos %% 500000 == 0 || lidos == total) {
        message("   Lidos: ", lidos, " / ", total)
      }
    }
    
    modelo <- tibble(
      numero_original = character(),
      data_original = character(),
      unidade_original = character(),
      municipio_not_original = character(),
      municipio_res_original = character(),
      classificacao_original = character()
    )
    
    list(
      dados = bind_rows(c(list(modelo), partes)),
      leitura = tibble(
        arquivo = basename(arquivo),
        declarados = total,
        lidos = lidos,
        marcados_excluidos = excluidos
      )
    )
  }
  
  message("1/4 — Lendo campos selecionados dos DBF...")
  
  nacionais <- list()
  leituras <- list()
  
  for (i in seq_along(arquivos_dbf)) {
    message("Arquivo: ", basename(arquivos_dbf[[i]]))
    
    resultado <- ler_dbf(arquivos_dbf[[i]])
    nacionais[[i]] <- resultado$dados
    leituras[[i]] <- resultado$leitura
    
    rm(resultado)
    invisible(gc())
  }
  
  nacional <- bind_rows(nacionais) |>
    mutate(fonte = "DBF nacional")
  
  rm(nacionais)
  invisible(gc())
  
  message("2/4 — Lendo campos selecionados do e-SUS VS...")
  
  estaduais <- list()
  
  campos_es <- c(
    "NUM_NOTIFICACAO", "DATA_NOTIFICACAO", "CNES",
    "CODIGO_IBGE_UNIDADE", "IBGE_CODE_PACIENTE",
    "C_CLASSIFIC"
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
      stop("Problema de leitura: ", basename(arquivos_es[[i]]))
    }
    
    estaduais[[i]] <- dados |>
      transmute(
        numero_original = NUM_NOTIFICACAO,
        data_original = DATA_NOTIFICACAO,
        unidade_original = CNES,
        municipio_not_original = CODIGO_IBGE_UNIDADE,
        municipio_res_original = IBGE_CODE_PACIENTE,
        classificacao_original = C_CLASSIFIC
      )
  }
  
  estadual <- bind_rows(estaduais) |>
    mutate(fonte = "e-SUS VS")
  
  rm(estaduais, dados)
  invisible(gc())
  
  todos <- bind_rows(nacional, estadual) |>
    mutate(
      numero = numero_notificacao(numero_original),
      data = converter_datas(data_original),
      unidade = cnes7(unidade_original),
      municipio_notificacao = municipio6(municipio_not_original),
      municipio_residencia = municipio6(municipio_res_original),
      classificacao = limpar(classificacao_original),
      ano = as.integer(format(data, "%Y")),
      envolve_es =
        substr(municipio_notificacao, 1, 2) %in% "32" |
        substr(municipio_residencia, 1, 2) %in% "32"
    ) |>
    filter(envolve_es)
  
  qualidade_datas <- todos |>
    group_by(fonte) |>
    summarise(
      registros_envolvendo_es = n(),
      sem_data_convertida = sum(is.na(data)),
      no_periodo = sum(ano %in% 2022:2024),
      fora_periodo_com_data =
        sum(!is.na(data) & !(ano %in% 2022:2024)),
      .groups = "drop"
    )
  
  base <- todos |>
    filter(ano %in% 2022:2024) |>
    mutate(
      chave_completa =
        !is.na(numero) &
        !is.na(data) &
        !is.na(unidade) &
        !is.na(municipio_notificacao)
    )
  
  rm(todos, nacional, estadual)
  invisible(gc())
  
  chaves <- c(
    "numero", "data", "unidade", "municipio_notificacao"
  )
  
  message("3/4 — Comparando correspondências e classificações...")
  
  # Cada chave é resumida antes do cruzamento.
  # Chaves com mais de uma linha não são tratadas como pares únicos.
  grupos <- base |>
    filter(chave_completa) |>
    group_by(fonte, across(all_of(chaves))) |>
    summarise(
      quantidade = n(),
      residencia = first(municipio_residencia),
      classificacao = first(classificacao),
      .groups = "drop"
    )
  
  esquerda <- grupos |>
    filter(fonte == "DBF nacional") |>
    select(-fonte) |>
    rename(
      n_nacional = quantidade,
      residencia_nacional = residencia,
      classificacao_nacional = classificacao
    )
  
  direita <- grupos |>
    filter(fonte == "e-SUS VS") |>
    select(-fonte) |>
    rename(
      n_estadual = quantidade,
      residencia_estadual = residencia,
      classificacao_estadual = classificacao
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
  
  # A classificação só é comparada como par quando há
  # exatamente uma linha em cada fonte e residência concordante.
  pares <- comparacao |>
    filter(situacao == "Par unico; residencia concordante") |>
    mutate(
      grupo_nacional = grupo_classificacao(classificacao_nacional),
      grupo_estadual = grupo_classificacao(classificacao_estadual),
      concordancia = case_when(
        is.na(classificacao_nacional) &
          is.na(classificacao_estadual) ~
          "Ausente nas duas fontes",
        
        is.na(classificacao_nacional) |
          is.na(classificacao_estadual) ~
          "Ausente em uma fonte",
        
        classificacao_nacional == classificacao_estadual ~
          "Mesmo codigo",
        
        TRUE ~ "Codigos diferentes"
      )
    )
  
  matriz_pares <- pares |>
    count(
      ano,
      grupo_nacional,
      grupo_estadual,
      concordancia,
      name = "pares"
    )
  
  concordancia_pares <- pares |>
    count(ano, concordancia, name = "pares")
  
  # Atribuir situação de correspondência a TODAS as linhas.
  # Assim, as classificações das chaves repetidas não são
  # representadas apenas pela primeira ocorrência.
  mapa_situacoes <- comparacao |>
    select(all_of(chaves), situacao)
  
  registros_situacao <- base |>
    left_join(
      mapa_situacoes,
      by = chaves,
      relationship = "many-to-one",
      na_matches = "never"
    ) |>
    mutate(
      situacao = if_else(
        !chave_completa,
        "Chave incompleta",
        situacao
      ),
      grupo_classificacao = grupo_classificacao(classificacao)
    )
  
  stopifnot(
    nrow(registros_situacao) == nrow(base),
    !anyNA(registros_situacao$situacao)
  )
  
  classificacoes_por_situacao <- registros_situacao |>
    count(
      fonte,
      ano,
      situacao,
      grupo_classificacao,
      name = "registros"
    )
  
  sem_correspondencia <- classificacoes_por_situacao |>
    filter(
      situacao %in% c(
        "Chave somente no e-SUS VS",
        "Chave somente no DBF nacional",
        "Chave incompleta"
      )
    )
  
  resumo_chaves <- comparacao |>
    group_by(ano, situacao) |>
    summarise(
      chaves = n(),
      registros_nacionais = sum(n_nacional, na.rm = TRUE),
      registros_estaduais = sum(n_estadual, na.rm = TRUE),
      .groups = "drop"
    )
  
  # Conservação das contagens.
  stopifnot(
    sum(classificacoes_por_situacao$registros) == nrow(base),
    sum(matriz_pares$pares) == nrow(pares),
    
    sum(comparacao$n_nacional, na.rm = TRUE) ==
      sum(base$fonte == "DBF nacional" & base$chave_completa),
    
    sum(comparacao$n_estadual, na.rm = TRUE) ==
      sum(base$fonte == "e-SUS VS" & base$chave_completa)
  )
  
  # Verificar se o recorte reproduziu a etapa anterior.
  arquivo_anterior <- file.path(
    pasta_saida,
    "br_42_correspondencias_candidatas.csv"
  )
  
  if (file.exists(arquivo_anterior)) {
    
    anterior <- read_csv2(
      arquivo_anterior,
      col_types = cols(
        ano = col_integer(),
        situacao = col_character(),
        chaves = col_double(),
        registros_nacionais = col_double(),
        registros_estaduais = col_double()
      ),
      show_col_types = FALSE,
      progress = FALSE
    )
    
    verificar <- full_join(
      anterior,
      resumo_chaves,
      by = c("ano", "situacao"),
      suffix = c("_42", "_43"),
      relationship = "one-to-one"
    )
    
    conferir <- c(
      "chaves", "registros_nacionais", "registros_estaduais"
    )
    
    for (campo in conferir) {
      a <- verificar[[paste0(campo, "_42")]]
      b <- verificar[[paste0(campo, "_43")]]
      
      if (anyNA(a) || anyNA(b) || any(a != b)) {
        stop(
          "As contagens não reproduziram a etapa 42: ", campo,
          ". Confira se os arquivos de entrada foram alterados."
        )
      }
    }
  }
  
  message("4/4 — Salvando somente resultados agregados...")
  
  relatorios <- list(
    br_43_leitura_dbf = bind_rows(leituras),
    br_43_qualidade_datas = qualidade_datas,
    br_43_resumo_chaves = resumo_chaves,
    br_43_concordancia_classificacao = concordancia_pares,
    br_43_matriz_classificacao_pares = matriz_pares,
    br_43_classificacao_por_situacao = classificacoes_por_situacao,
    br_43_sem_correspondencia_classificacao = sem_correspondencia
  )
  
  for (nome in names(relatorios)) {
    write_excel_csv2(
      relatorios[[nome]],
      file.path(pasta_saida, paste0(nome, ".csv"))
    )
  }
  
  writeLines(
    c(
      "ETAPA 43 — CLASSIFICACAO ENTRE FONTES",
      paste("Processamento:", Sys.Date()),
      "Notificações de 2022–2024 envolvendo o ES.",
      "Chave: número, data, CNES e município de notificação.",
      "Zeros iniciais do número de notificação preservados.",
      "Pares únicos exigem uma linha em cada fonte.",
      "Comparação de classificação dos pares com residência concordante.",
      "Chaves repetidas não foram resolvidas automaticamente.",
      "Os CSV estaduais brutos incluem as cópias já identificadas.",
      "Não encontrar correspondência não comprova caso adicional.",
      "Diferença de classificação não identifica qual fonte está correta.",
      "Nenhum registro foi integrado, excluído ou substituído.",
      "Somente relatórios agregados foram salvos."
    ),
    file.path(pasta_saida, "br_43_notas.txt")
  )
  
  cat("\nCONCORDÂNCIA DA CLASSIFICAÇÃO NOS PARES ÚNICOS\n")
  print(
    as_tibble(concordancia_pares),
    n = Inf,
    width = Inf
  )
  
  cat("\nCLASSIFICAÇÃO NACIONAL × ESTADUAL NOS PARES ÚNICOS\n")
  print(
    as_tibble(matriz_pares),
    n = Inf,
    width = Inf
  )
  
  cat("\nCLASSIFICAÇÃO DOS REGISTROS SEM CORRESPONDÊNCIA OU SEM CHAVE\n")
  print(
    as_tibble(sem_correspondencia),
    n = Inf,
    width = Inf
  )
  
  message(
    "\nEtapa 43 concluída.",
    "\nContagens conservadas e relatórios agregados salvos.",
    "\nNenhum registro foi integrado ou excluído."
  )
}

executar_etapa43()