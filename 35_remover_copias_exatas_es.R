# ============================================================
# 35 — Retirar somente cópias exatas dos microdados do ES
# Arquivos originais preservados.
# ============================================================

library(tidyverse)

executar_remocao <- function() {
  
  pasta_saida <- "dados_tratados/dengue_es/sem_copias_exatas"
  pasta_relatorios <- "resultados/tabelas"
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_relatorios, recursive = TRUE, showWarnings = FALSE)
  
  arquivos <- c(
    "dengue_2020_2022.csv",
    "DENGUE_2023.csv",
    "DENGUE_2024.csv"
  )
  
  caminhos <- file.path("dados_brutos/dengue_es", arquivos)
  
  totais_esperados <- c(76161L, 191163L, 258251L)
  retiradas_esperadas <- c(1L, 2L, 1L)
  
  if (!all(file.exists(caminhos))) {
    stop(
      "Arquivos não encontrados:\n",
      paste(caminhos[!file.exists(caminhos)], collapse = "\n")
    )
  }
  
  campos_salvar <- c(
    "DATA_NOTIFICACAO",
    "DATA_DIAGNOSTICO",
    "UF_PACIENTE",
    "IBGE_CODE_PACIENTE",
    "MUNICIPIO_PACIENTE",
    "C_CLASSIFIC",
    "C_CRIT_CONF_DESC",
    "C_EVOLUC_CASO"
  )
  
  limpar_id <- function(x) {
    x <- str_trim(x)
    x[x %in% c("", "NA")] <- NA_character_
    x
  }
  
  resumos <- list()
  rastreios <- list()
  
  for (i in seq_along(caminhos)) {
    
    caminho <- caminhos[[i]]
    nome <- arquivos[[i]]
    
    message(i, "/3 — Processando ", nome)
    
    # 1. Conferir estrutura e identificar números repetidos ----
    
    cabecalho <- read_csv(
      caminho,
      n_max = 0,
      col_types = cols(.default = col_character()),
      locale = locale(encoding = "Windows-1252"),
      name_repair = "minimal",
      show_col_types = FALSE
    )
    
    nomes <- names(cabecalho)
    
    stopifnot(
      length(nomes) == 106L,
      !anyNA(nomes),
      all(str_trim(nomes) != ""),
      !anyDuplicated(nomes),
      all(c("NUM_NOTIFICACAO", campos_salvar) %in% nomes),
      !"indice_registro_origem" %in% nomes
    )
    
    ids <- read_csv(
      caminho,
      col_select = all_of("NUM_NOTIFICACAO"),
      col_types = cols(.default = col_character()),
      locale = locale(encoding = "Windows-1252"),
      na = character(),
      trim_ws = FALSE,
      show_col_types = FALSE,
      progress = FALSE
    )
    
    stopifnot(
      nrow(problems(ids)) == 0L,
      nrow(ids) == totais_esperados[[i]]
    )
    
    numeros_repetidos <- tibble(
      numero = limpar_id(ids$NUM_NOTIFICACAO)
    ) |>
      filter(!is.na(numero)) |>
      count(numero) |>
      filter(n > 1L) |>
      pull(numero)
    
    rm(ids)
    
    # 2. Ler em blocos ---------------------------------------
    
    estado <- new.env(parent = emptyenv())
    estado$total <- 0L
    estado$selecionados <- list()
    estado$repetidos <- list()
    
    callback <- SideEffectChunkCallback$new(
      function(bloco, pos) {
        
        if (nrow(problems(bloco)) > 0L) {
          stop("Problema de leitura em ", nome, ", posição ", pos)
        }
        
        stopifnot(identical(names(bloco), nomes))
        
        indices <- estado$total + seq_len(nrow(bloco))
        estado$total <- estado$total + nrow(bloco)
        
        selecionado <- bloco[, campos_salvar, drop = FALSE]
        selecionado$indice_registro_origem <- indices
        
        estado$selecionados[[
          length(estado$selecionados) + 1L
        ]] <- selecionado
        
        manter <- limpar_id(bloco$NUM_NOTIFICACAO) %in%
          numeros_repetidos
        
        if (any(manter)) {
          
          repetido <- bloco[manter, , drop = FALSE]
          
          # CORREÇÃO: usar somente os índices selecionados.
          indices_repetidos <- indices[manter]
          
          stopifnot(
            nrow(repetido) == length(indices_repetidos)
          )
          
          repetido$indice_registro_origem <- indices_repetidos
          
          estado$repetidos[[
            length(estado$repetidos) + 1L
          ]] <- repetido
        }
      }
    )
    
    read_csv_chunked(
      caminho,
      callback = callback,
      chunk_size = 25000,
      col_types = cols(.default = col_character()),
      locale = locale(encoding = "Windows-1252"),
      na = character(),
      trim_ws = FALSE,
      progress = FALSE
    )
    
    stopifnot(estado$total == totais_esperados[[i]])
    
    # 3. Comparar as 106 colunas ------------------------------
    
    repetidos <- bind_rows(estado$repetidos) |>
      arrange(indice_registro_origem)
    
    if (nrow(repetidos) == 0L) {
      stop("Grupos repetidos não recuperados em: ", nome)
    }
    
    conteudo <- repetidos[, nomes, drop = FALSE]
    
    copia_excedente <- duplicated(conteudo)
    posicoes_retirar <- which(copia_excedente)
    
    indices_retirar <- repetidos$indice_registro_origem[
      copia_excedente
    ]
    
    stopifnot(
      length(indices_retirar) == retiradas_esperadas[[i]]
    )
    
    # Rastrear cada cópia até a primeira ocorrência idêntica.
    rastreio <- map_dfr(posicoes_retirar, function(k) {
      
      iguais <- vapply(
        seq_len(k - 1L),
        function(j) {
          all(vapply(
            nomes,
            function(campo) {
              identical(
                conteudo[[campo]][j],
                conteudo[[campo]][k]
              )
            },
            logical(1)
          ))
        },
        logical(1)
      )
      
      stopifnot(any(iguais))
      
      primeira <- which(iguais)[[1]]
      
      tibble(
        arquivo = nome,
        indice_retirado =
          repetidos$indice_registro_origem[[k]],
        indice_mantido =
          repetidos$indice_registro_origem[[primeira]],
        motivo = "Conteúdo idêntico nas 106 colunas"
      )
    })
    
    # 4. Retirar somente as cópias confirmadas -----------------
    
    selecionados <- bind_rows(estado$selecionados)
    
    stopifnot(
      nrow(selecionados) == totais_esperados[[i]],
      !anyDuplicated(selecionados$indice_registro_origem),
      all(indices_retirar %in% selecionados$indice_registro_origem)
    )
    
    base_sem_copias <- selecionados |>
      filter(!indice_registro_origem %in% indices_retirar) |>
      mutate(
        across(
          all_of(campos_salvar),
          ~ na_if(na_if(str_trim(.x), ""), "NA")
        ),
        arquivo_origem = nome
      )
    
    n_antes <- nrow(selecionados)
    n_depois <- nrow(base_sem_copias)
    n_retiradas <- length(indices_retirar)
    
    stopifnot(
      n_antes - n_depois == n_retiradas,
      n_depois ==
        totais_esperados[[i]] - retiradas_esperadas[[i]],
      all(
        rastreio$indice_mantido %in%
          base_sem_copias$indice_registro_origem
      )
    )
    
    destino <- file.path(
      pasta_saida,
      paste0(
        tools::file_path_sans_ext(nome),
        "_sem_copias_exatas.rds"
      )
    )
    
    saveRDS(base_sem_copias, destino)
    
    resumos[[i]] <- tibble(
      arquivo = nome,
      registros_antes = n_antes,
      copias_retiradas = n_retiradas,
      registros_depois = n_depois
    )
    
    rastreios[[i]] <- rastreio
    
    message("   Base salva: ", basename(destino))
    
    rm(
      estado, callback, repetidos, conteudo,
      selecionados, base_sem_copias
    )
  }
  
  # 5. Salvar relatórios --------------------------------------
  
  resumo_final <- bind_rows(resumos)
  rastreio_final <- bind_rows(rastreios)
  
  stopifnot(
    sum(resumo_final$copias_retiradas) == 4L,
    nrow(rastreio_final) == 4L
  )
  
  write_excel_csv2(
    resumo_final,
    file.path(pasta_relatorios, "es_remocao_copias_resumo.csv")
  )
  
  write_excel_csv2(
    rastreio_final,
    file.path(pasta_relatorios, "es_remocao_copias_rastreio.csv")
  )
  
  writeLines(
    c(
      "ETAPA 35 — RETIRADA DE CÓPIAS EXATAS",
      paste("Processamento:", Sys.Date()),
      "Comparação nas 106 colunas originais.",
      "Mantida a primeira ocorrência de cada conteúdo idêntico.",
      "Retiradas quatro cópias: uma, duas e uma.",
      "Arquivos brutos preservados.",
      "Índices contam registros de dados, sem cabeçalho.",
      "Índices não são necessariamente linhas físicas do CSV.",
      "Campos selecionados salvos sem número de notificação.",
      "Sem filtros de residência, data ou classificação.",
      "Sem integração ao SINAN.",
      "Possíveis duplicidades entre fontes não foram tratadas."
    ),
    file.path(pasta_saida, "notas_remocao_copias.txt")
  )
  
  cat("\nCONFERÊNCIA ANTES E DEPOIS\n")
  print(resumo_final, n = Inf, width = Inf)
  
  message(
    "\nEtapa 35 concluída.",
    "\nQuatro cópias exatas retiradas das novas bases.",
    "\nArquivos originais preservados."
  )
}

executar_remocao()