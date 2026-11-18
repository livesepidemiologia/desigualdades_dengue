# ============================================================
# 34 — Comparar todas as colunas dos números repetidos
# Correção: calcular resultados antes de montar a tabela.
# Nenhum registro será excluído.
# ============================================================

library(tidyverse)

executar_conferencia <- function() {
  
  arquivos <- file.path(
    "dados_brutos/dengue_es",
    c(
      "dengue_2020_2022.csv",
      "DENGUE_2023.csv",
      "DENGUE_2024.csv"
    )
  )
  
  pasta_saida <- "resultados/tabelas"
  
  dir.create(
    pasta_saida,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  if (!all(file.exists(arquivos))) {
    stop(
      "Arquivos não encontrados:\n",
      paste(arquivos[!file.exists(arquivos)], collapse = "\n")
    )
  }
  
  limpar_id <- function(x) {
    x <- str_trim(x)
    x[x %in% c("", "NA")] <- NA_character_
    x
  }
  
  relatorios <- list()
  totais <- list()
  
  for (i in seq_along(arquivos)) {
    
    caminho <- arquivos[[i]]
    nome <- basename(caminho)
    
    message(i, "/3 — Conferindo ", nome)
    
    # 1. Conferir cabeçalho -----------------------------------
    
    cabecalho <- read_csv(
      caminho,
      n_max = 0,
      col_types = cols(.default = col_character()),
      locale = locale(encoding = "Windows-1252"),
      na = character(),
      trim_ws = FALSE,
      name_repair = "minimal",
      show_col_types = FALSE,
      progress = FALSE
    )
    
    nomes_campos <- names(cabecalho)
    
    stopifnot(
      !anyNA(nomes_campos),
      all(str_trim(nomes_campos) != ""),
      !anyDuplicated(nomes_campos),
      "NUM_NOTIFICACAO" %in% nomes_campos
    )
    
    # 2. Localizar identificadores repetidos ------------------
    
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
    
    stopifnot(nrow(problems(ids)) == 0L)
    
    total_esperado <- nrow(ids)
    
    contagens <- tibble(
      numero = limpar_id(ids$NUM_NOTIFICACAO)
    ) |>
      filter(!is.na(numero)) |>
      count(numero, name = "ocorrencias") |>
      filter(ocorrencias > 1L)
    
    numeros_repetidos <- contagens$numero
    
    rm(ids)
    
    # 3. Ler em blocos e guardar somente as linhas repetidas ---
    
    estado <- new.env(parent = emptyenv())
    estado$blocos <- list()
    estado$total <- 0L
    
    callback <- SideEffectChunkCallback$new(
      function(bloco, pos) {
        
        if (nrow(problems(bloco)) > 0L) {
          stop("Problema de leitura em ", nome, ", posição ", pos)
        }
        
        stopifnot(identical(names(bloco), nomes_campos))
        
        estado$total <- estado$total + nrow(bloco)
        
        manter <- limpar_id(bloco$NUM_NOTIFICACAO) %in%
          numeros_repetidos
        
        if (any(manter)) {
          estado$blocos[[length(estado$blocos) + 1L]] <-
            bloco[manter, , drop = FALSE]
        }
      }
    )
    
    message("   Lendo todas as colunas em blocos...")
    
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
    
    stopifnot(estado$total == total_esperado)
    
    relatorio <- tibble(
      arquivo = character(),
      grupo = integer(),
      linhas = integer(),
      colunas_comparadas = integer(),
      versoes_distintas = integer(),
      copias_exatas_excedentes = integer(),
      campos_com_diferenca = character(),
      resultado = character()
    )
    
    if (nrow(contagens) > 0L) {
      
      repetidos <- bind_rows(estado$blocos)
      
      stopifnot(
        nrow(repetidos) == sum(contagens$ocorrencias)
      )
      
      ids_grupos <- limpar_id(repetidos$NUM_NOTIFICACAO)
      
      relatorio <- map_dfr(
        seq_along(numeros_repetidos),
        function(j) {
          
          dados_grupo <- repetidos[
            ids_grupos == numeros_repetidos[[j]],
            ,
            drop = FALSE
          ]
          
          # Calcular tudo antes de criar as colunas da tabela.
          n_linhas <- nrow(dados_grupo)
          n_colunas <- ncol(dados_grupo)
          n_versoes <- nrow(distinct(dados_grupo))
          n_excedentes <- n_linhas - n_versoes
          
          diferentes <- names(dados_grupo)[
            vapply(
              dados_grupo,
              function(x) n_distinct(x, na.rm = FALSE) > 1L,
              logical(1)
            )
          ]
          
          texto_campos <- if (length(diferentes) == 0L) {
            "Nenhum"
          } else {
            paste(diferentes, collapse = "; ")
          }
          
          texto_resultado <- if (n_versoes == 1L) {
            "Conteúdo idêntico em todas as colunas"
          } else {
            "Existem diferenças entre as linhas"
          }
          
          tibble(
            arquivo = nome,
            grupo = j,
            linhas = n_linhas,
            colunas_comparadas = n_colunas,
            versoes_distintas = n_versoes,
            copias_exatas_excedentes = n_excedentes,
            campos_com_diferenca = texto_campos,
            resultado = texto_resultado
          )
        }
      )
      
      rm(repetidos, ids_grupos)
    }
    
    # Impedir que uma comparação vazia seja aceita novamente.
    stopifnot(
      nrow(relatorio) == nrow(contagens),
      sum(relatorio$linhas) == sum(contagens$ocorrencias),
      all(relatorio$versoes_distintas >= 1L),
      all(relatorio$copias_exatas_excedentes >= 0L)
    )
    
    relatorios[[i]] <- relatorio
    
    totais[[i]] <- tibble(
      arquivo = nome,
      registros_lidos = estado$total,
      colunas = length(nomes_campos),
      grupos_repetidos = nrow(contagens),
      grupos_comparados = nrow(relatorio),
      linhas_nesses_grupos = sum(relatorio$linhas),
      copias_exatas_excedentes =
        sum(relatorio$copias_exatas_excedentes)
    )
    
    message("   Comparação validada: ", nome)
    
    rm(estado, callback)
  }
  
  # 4. Salvar somente após todas as verificações ---------------
  
  resumo_final <- bind_rows(totais)
  comparacao_final <- bind_rows(relatorios)
  
  stopifnot(
    nrow(comparacao_final) ==
      sum(resumo_final$grupos_repetidos)
  )
  
  write_excel_csv2(
    resumo_final,
    file.path(
      pasta_saida,
      "es_repeticoes_comparacao_completa_resumo.csv"
    )
  )
  
  write_excel_csv2(
    comparacao_final,
    file.path(
      pasta_saida,
      "es_repeticoes_comparacao_completa.csv"
    )
  )
  
  writeLines(
    c(
      "ETAPA 34 — COMPARAÇÃO COMPLETA CORRIGIDA",
      paste("Processamento:", Sys.Date()),
      "Todas as colunas foram comparadas como texto.",
      "Espaços e símbolos preservados na comparação.",
      "Quantidade de grupos e linhas comparados validada.",
      "Relatórios anteriores desta etapa substituídos.",
      "Nenhum identificador individual exportado.",
      "Nenhum registro excluído.",
      "Base principal e arquivos originais preservados."
    ),
    file.path(pasta_saida, "es_etapa34_notas.txt")
  )
  
  cat("\nRESUMO DA CONFERÊNCIA COMPLETA\n")
  print(resumo_final, n = Inf, width = Inf)
  
  cat("\nCOMPARAÇÃO DOS GRUPOS REPETIDOS\n")
  print(comparacao_final, n = Inf, width = Inf)
  
  message(
    "\nEtapa 34 concluída e validada.",
    "\nNenhum registro excluído."
  )
}

executar_conferencia()