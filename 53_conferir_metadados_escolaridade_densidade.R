# ============================================================
# 53 — Conferir metadados oficiais do IBGE
# Escolaridade e densidade demográfica
# Não altera a base de análise e não exporta tabelas.
# ============================================================

executar_etapa53 <- function() {
  
  pacotes <- c("httr2", "jsonlite", "dplyr", "tibble")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0) {
    stop(
      "Instale primeiro: ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  pasta <- "dados_brutos/ibge_metadados_etapa53"
  
  dir.create(
    pasta,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  consultar <- function(url) {
    
    resposta <- httr2::request(url) |>
      httr2::req_timeout(90) |>
      httr2::req_retry(max_tries = 4) |>
      httr2::req_perform()
    
    texto <- httr2::resp_body_string(resposta)
    
    objeto <- jsonlite::fromJSON(
      texto,
      simplifyVector = FALSE
    )
    
    list(texto = texto, objeto = objeto)
  }
  
  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  resultados <- list()
  
  for (id in c("10061", "4714")) {
    
    message("Consultando os metadados da tabela ", id, "...")
    
    raiz <- paste0(
      "https://servicodados.ibge.gov.br/api/v3/agregados/",
      id
    )
    
    resposta_meta <- consultar(
      paste0(raiz, "/metadados")
    )
    
    meta <- resposta_meta$objeto
    
    if (
      is.null(meta$id) ||
      as.character(meta$id) != id ||
      is.null(meta$variaveis)
    ) {
      stop(
        "Resposta de metadados inesperada para a tabela ", id,
        ". Nenhuma base de análise foi alterada."
      )
    }
    
    resposta_periodos <- consultar(
      paste0(raiz, "/periodos")
    )
    
    periodos <- resposta_periodos$objeto
    
    ids_periodos <- vapply(
      periodos,
      function(x) as.character(x$id),
      character(1)
    )
    
    cat("\n==================================================\n")
    cat("TABELA:", id, "\n")
    cat("TÍTULO:", meta$nome, "\n")
    cat("PESQUISA:", meta$pesquisa, "\n")
    cat("2022 DISPONÍVEL:", "2022" %in% ids_periodos, "\n")
    
    cat("\nNÍVEIS TERRITORIAIS\n")
    print(meta$nivelTerritorial)
    
    cat("\nVARIÁVEIS E UNIDADES\n")
    
    variaveis <- dplyr::bind_rows(
      lapply(meta$variaveis, function(x) {
        
        tibble::tibble(
          id_variavel = as.character(x$id),
          nome = as.character(x$nome),
          unidade = if (is.null(x$unidade)) {
            NA_character_
          } else {
            as.character(x$unidade)
          }
        )
      })
    )
    
    mostrar(variaveis)
    
    cat("\nCLASSIFICAÇÕES E CATEGORIAS\n")
    
    if (length(meta$classificacoes) == 0) {
      
      cat("Tabela sem classificações adicionais.\n")
      
    } else {
      
      for (classificacao in meta$classificacoes) {
        
        cat(
          "\nClassificação:",
          classificacao$id, "—", classificacao$nome, "\n"
        )
        
        categorias <- dplyr::bind_rows(
          lapply(classificacao$categorias, function(x) {
            tibble::tibble(
              id_categoria = as.character(x$id),
              categoria = as.character(x$nome)
            )
          })
        )
        
        mostrar(categorias)
      }
    }
    
    if (!"2022" %in% ids_periodos) {
      stop(
        "A tabela ", id,
        " não retornou o período 2022. Rever a seleção."
      )
    }
    
    # Guarda a documentação recebida, sem exportar tabelas.
    writeLines(
      resposta_meta$texto,
      file.path(pasta, paste0("tabela_", id, "_metadados.json")),
      useBytes = TRUE
    )
    
    writeLines(
      resposta_periodos$texto,
      file.path(pasta, paste0("tabela_", id, "_periodos.json")),
      useBytes = TRUE
    )
    
    resultados[[id]] <- list(
      metadados = meta,
      periodos = periodos,
      consultado_em = as.character(Sys.time())
    )
  }
  
  message(
    "\nEtapa 53 concluída.",
    "\nDocumentação oficial consultada e armazenada.",
    "\nNenhum indicador foi calculado.",
    "\nBase nacional preservada."
  )
  
  invisible(resultados)
}

metadados53 <- executar_etapa53()