# ============================================================
# 35b — Recriar e validar os RDS do Espírito Santo
# CSV: separador vírgula e codificação Windows-1252
# Preserva os originais e faz backup dos RDS anteriores.
# ============================================================

library(readr)
library(dplyr)

recriar_rds_es <- function() {
  
  entrada <- "dados_brutos/dengue_es"
  saida <- "dados_tratados/dengue_es/sem_copias_exatas"
  relatorios <- "resultados/tabelas"
  
  arquivos <- c(
    "dengue_2020_2022.csv",
    "DENGUE_2023.csv",
    "DENGUE_2024.csv"
  )
  
  registros_esperados <- c(76161L, 191163L, 258251L)
  copias_esperadas <- c(1L, 2L, 1L)
  
  campos <- c(
    "DATA_NOTIFICACAO",
    "DATA_DIAGNOSTICO",
    "UF_PACIENTE",
    "IBGE_CODE_PACIENTE",
    "MUNICIPIO_PACIENTE",
    "C_CLASSIFIC",
    "C_CRIT_CONF_DESC",
    "C_EVOLUC_CASO"
  )
  
  caminhos <- file.path(entrada, arquivos)
  
  if (!all(file.exists(caminhos))) {
    stop(
      "CSV não encontrado:\n",
      paste(caminhos[!file.exists(caminhos)], collapse = "\n")
    )
  }
  
  dir.create(saida, recursive = TRUE, showWarnings = FALSE)
  dir.create(relatorios, recursive = TRUE, showWarnings = FALSE)
  
  pasta_backup <- tempfile(
    pattern = "backup_rds_",
    tmpdir = saida
  )
  
  dir.create(pasta_backup, recursive = TRUE)
  
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x %in% c("", "NA", "NULL")] <- NA_character_
    x
  }
  
  resultados <- vector("list", length(arquivos))
  
  for (i in seq_along(arquivos)) {
    
    message(
      "\n", i, "/3 — Lendo: ", arquivos[[i]],
      "\nSeparador explícito: vírgula."
    )
    
    # Sem detecção automática do separador.
    # Todas as colunas são texto.
    # Não normalizar valores antes da comparação das cópias.
    bruto <- read_csv(
      file = caminhos[[i]],
      locale = locale(encoding = "Windows-1252"),
      col_types = cols(.default = col_character()),
      na = character(),
      trim_ws = FALSE,
      name_repair = "minimal",
      show_col_types = FALSE,
      progress = TRUE,
      lazy = FALSE,
      num_threads = 1
    )
    
    problemas <- problems(bruto)
    
    if (nrow(problemas) > 0L) {
      print(head(problemas, 20))
      stop("Há problemas de leitura em: ", arquivos[[i]])
    }
    
    if (
      ncol(bruto) != 106L ||
      nrow(bruto) != registros_esperados[[i]] ||
      anyDuplicated(names(bruto)) > 0L ||
      !all(c("NUM_NOTIFICACAO", campos) %in% names(bruto))
    ) {
      stop(
        "Estrutura inesperada em: ", arquivos[[i]],
        "\nLinhas: ", nrow(bruto),
        "\nColunas: ", ncol(bruto)
      )
    }
    
    message("Comparando as 106 colunas dos números repetidos...")
    
    numero <- bruto$NUM_NOTIFICACAO
    
    indices_repetidos <- which(
      duplicated(numero) |
        duplicated(numero, fromLast = TRUE)
    )
    
    conteudo_repetido <- as.data.frame(
      bruto[indices_repetidos, , drop = FALSE]
    )
    
    indices_retirar <- indices_repetidos[
      duplicated(conteudo_repetido)
    ]
    
    quantidade_retirada <- length(indices_retirar)
    
    if (quantidade_retirada != copias_esperadas[[i]]) {
      stop(
        "Quantidade de cópias diferente da etapa 34 em: ",
        arquivos[[i]],
        "\nEncontradas: ", quantidade_retirada,
        "\nEsperadas: ", copias_esperadas[[i]]
      )
    }
    
    indices_manter <- setdiff(
      seq_len(nrow(bruto)),
      indices_retirar
    )
    
    # Criar um data.frame simples, sem atributos de leitura.
    base_saida <- as.data.frame(
      lapply(
        campos,
        function(campo) {
          limpar(bruto[[campo]][indices_manter])
        }
      ),
      stringsAsFactors = FALSE
    )
    
    names(base_saida) <- campos
    
    base_saida$indice_registro_origem <- indices_manter
    base_saida$arquivo_origem <- rep(
      arquivos[[i]],
      length(indices_manter)
    )
    
    stopifnot(
      nrow(base_saida) ==
        registros_esperados[[i]] - copias_esperadas[[i]],
      !anyDuplicated(base_saida$indice_registro_origem)
    )
    
    nome_rds <- paste0(
      tools::file_path_sans_ext(arquivos[[i]]),
      "_sem_copias_exatas.rds"
    )
    
    destino <- file.path(saida, nome_rds)
    
    temporario <- tempfile(
      pattern = "validar_",
      tmpdir = saida,
      fileext = ".rds"
    )
    
    message("Salvando e relendo o arquivo temporário...")
    
    saveRDS(
      base_saida,
      file = temporario,
      compress = FALSE,
      version = 2
    )
    
    teste <- readRDS(temporario)
    
    if (!identical(base_saida, teste)) {
      stop("Falha na comparação após salvar: ", nome_rds)
    }
    
    if (file.exists(destino)) {
      
      backup_ok <- file.copy(
        from = destino,
        to = file.path(pasta_backup, nome_rds),
        overwrite = FALSE
      )
      
      if (!backup_ok) {
        stop("Não foi possível preservar o RDS anterior: ", destino)
      }
    }
    
    gravacao_ok <- file.copy(
      from = temporario,
      to = destino,
      overwrite = TRUE
    )
    
    if (!gravacao_ok) {
      stop("Não foi possível gravar o RDS final: ", destino)
    }
    
    message("Validando o arquivo no caminho definitivo...")
    
    teste_final <- readRDS(destino)
    
    if (!identical(base_saida, teste_final)) {
      stop("Falha na validação final: ", destino)
    }
    
    unlink(temporario)
    
    resultados[[i]] <- data.frame(
      arquivo = arquivos[[i]],
      registros_antes = registros_esperados[[i]],
      copias_retiradas = quantidade_retirada,
      registros_depois = nrow(base_saida),
      leitura_rds_validada = TRUE
    )
    
    message("Arquivo validado: ", nome_rds)
    
    rm(
      bruto,
      problemas,
      numero,
      conteudo_repetido,
      base_saida,
      teste,
      teste_final
    )
    
    invisible(gc())
  }
  
  resumo <- bind_rows(resultados)
  
  write_excel_csv2(
    resumo,
    file.path(relatorios, "es_35b_recriacao_rds_validacao.csv")
  )
  
  cat("\nRESULTADO DA RECUPERAÇÃO\n")
  print(as_tibble(resumo), n = Inf, width = Inf)
  
  message(
    "\nRecuperação concluída.",
    "\nOs três arquivos foram salvos e relidos com sucesso.",
    "\nCSV originais preservados.",
    "\nPode executar a etapa 36."
  )
}

recriar_rds_es()