# ============================================================
# 22a — Reconstruir e validar o RDS de dengue de 2024
# Versão corrigida: tabela simples e comparação por coluna
# ============================================================

library(readr)

local({
  
  pasta_projeto <- path.expand("~/desigualdades_dengue")
  
  if (!dir.exists(pasta_projeto)) {
    stop("Pasta do projeto não encontrada.")
  }
  
  setwd(pasta_projeto)
  
  dir.create(
    "dados_tratados",
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  dir.create(
    "resultados/tabelas",
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  # 1. Localizar o CSV -----------------------------------------
  
  arquivos_csv <- list.files(
    "dados_brutos/dengue/2024",
    pattern = "\\.csv$",
    full.names = TRUE,
    recursive = TRUE,
    ignore.case = TRUE
  )
  
  if (length(arquivos_csv) != 1L) {
    print(arquivos_csv)
    stop("Era esperado um único CSV de 2024.")
  }
  
  arquivo_csv <- arquivos_csv[[1]]
  
  arquivo_rds <- paste0(
    "dados_tratados/",
    "dengue_2024_campos_selecionados.rds"
  )
  
  campos <- c(
    "ID_AGRAVO",
    "DT_NOTIFIC",
    "NU_ANO",
    "DT_SIN_PRI",
    "ID_MN_RESI",
    "SG_UF",
    "CLASSI_FIN",
    "CRITERIO",
    "EVOLUCAO"
  )
  
  message("1/5 — Conferindo o cabeçalho...")
  
  cabecalho <- read_delim(
    arquivo_csv,
    delim = NULL,
    n_max = 0,
    col_types = cols(.default = col_character()),
    name_repair = "minimal",
    show_col_types = FALSE,
    progress = FALSE
  )
  
  nomes_originais <- names(cabecalho)
  nomes_padronizados <- toupper(trimws(nomes_originais))
  
  if (anyDuplicated(nomes_padronizados)) {
    stop("Existem nomes de colunas duplicados.")
  }
  
  if (!all(campos %in% nomes_padronizados)) {
    stop(
      "Campos ausentes: ",
      paste(
        setdiff(campos, nomes_padronizados),
        collapse = ", "
      )
    )
  }
  
  selecionadas <- nomes_originais[
    match(campos, nomes_padronizados)
  ]
  
  # 2. Importar e conferir problemas ---------------------------
  
  message("2/5 — Lendo os nove campos do CSV de 2024...")
  
  importado <- read_delim(
    arquivo_csv,
    delim = NULL,
    col_select = tidyselect::all_of(selecionadas),
    col_types = cols(.default = col_character()),
    name_repair = "minimal",
    show_col_types = FALSE,
    progress = interactive(),
    lazy = FALSE
  )
  
  names(importado) <- toupper(trimws(names(importado)))
  
  problemas <- problems(importado)
  
  write_excel_csv2(
    problemas,
    paste0(
      "resultados/tabelas/",
      "dengue_2024_reparo_problemas_leitura.csv"
    )
  )
  
  if (nrow(problemas) > 0L) {
    print(problemas, n = 20, width = Inf)
    stop("Há problemas de leitura. O arquivo anterior foi mantido.")
  }
  
  total_esperado <- 6564924L
  
  if (nrow(importado) != total_esperado) {
    stop(
      "Total inesperado: ", nrow(importado),
      ". Esperado: ", total_esperado,
      ". O arquivo anterior foi mantido."
    )
  }
  
  # 3. Construir uma tabela sem atributos de importação --------
  
  message("3/5 — Preparando uma tabela simples e salvando...")
  
  colunas <- lapply(campos, function(campo) {
    valores <- importado[[campo]]
    
    if (!is.character(valores)) {
      stop("A coluna ", campo, " não foi importada como texto.")
    }
    
    # Remover somente atributos; manter valores e ausências.
    attributes(valores) <- NULL
    valores
  })
  
  names(colunas) <- campos
  
  dados <- as.data.frame(
    colunas,
    stringsAsFactors = FALSE,
    optional = TRUE
  )
  
  stopifnot(
    identical(names(dados), campos),
    nrow(dados) == total_esperado
  )
  
  rm(importado, colunas)
  invisible(gc())
  
  temporario <- tempfile(
    pattern = "dengue_2024_validado_",
    tmpdir = "dados_tratados",
    fileext = ".rds"
  )
  
  saveRDS(
    dados,
    temporario,
    compress = FALSE
  )
  
  # 4. Validar todos os valores de todas as colunas ------------
  
  message("4/5 — Reabrindo e comparando todas as colunas...")
  
  reaberto <- readRDS(temporario)
  
  if (
    !identical(dim(dados), dim(reaberto)) ||
    !identical(names(dados), names(reaberto))
  ) {
    stop(
      "Dimensões ou nomes diferentes após a gravação. ",
      "O arquivo anterior foi mantido."
    )
  }
  
  verificacao <- data.frame(
    campo = campos,
    valores_identicos = vapply(
      campos,
      function(campo) {
        identical(dados[[campo]], reaberto[[campo]])
      },
      logical(1)
    ),
    row.names = NULL
  )
  
  write_excel_csv2(
    verificacao,
    "resultados/tabelas/dengue_2024_validacao_rds.csv"
  )
  
  print(verificacao, row.names = FALSE)
  
  if (!all(verificacao$valores_identicos)) {
    stop(
      "Há diferenças nos valores de alguma coluna. ",
      "O arquivo anterior foi mantido. ",
      "Envie a tabela de validação."
    )
  }
  
  rm(dados, reaberto)
  invisible(gc())
  
  # 5. Preservar o anterior e instalar o validado ---------------
  
  message("5/5 — Substituindo o RDS após validação...")
  
  backup <- NULL
  
  if (file.exists(arquivo_rds)) {
    
    backup <- tempfile(
      pattern = "dengue_2024_anterior_",
      tmpdir = "dados_tratados",
      fileext = ".rds.bak"
    )
    
    if (!file.rename(arquivo_rds, backup)) {
      stop(
        "Não foi possível preservar o arquivo anterior. ",
        "Novo RDS validado em: ", temporario
      )
    }
  }
  
  if (!file.rename(temporario, arquivo_rds)) {
    
    if (!is.null(backup)) {
      restaurado <- file.rename(backup, arquivo_rds)
      
      if (!restaurado) {
        stop(
          "Falha ao instalar e restaurar os nomes. ",
          "Cópia anterior: ", backup,
          "; novo RDS validado: ", temporario
        )
      }
    }
    
    stop(
      "Não foi possível instalar o novo arquivo. ",
      "Novo RDS validado em: ", temporario
    )
  }
  
  cat(
    "\nRegistros:",
    format(
      total_esperado,
      big.mark = ".",
      decimal.mark = ",",
      scientific = FALSE
    ),
    "\n"
  )
  
  cat("Colunas integralmente conferidas:", length(campos), "\n")
  cat("Arquivo instalado:", arquivo_rds, "\n")
  
  if (!is.null(backup)) {
    cat("Arquivo anterior preservado:", backup, "\n")
  }
  
  message("REPARO CONCLUÍDO E VALIDADO.")
})

invisible(gc())