# ============================================================
# 92 — Conferência dos dados já baixados
# Responde, antes de expandir o estudo:
#   1. Há microdados do SINAN de 2014 a 2021?
#   2. Há população e Censo 2010 municipais?
#   3. A variável de critério de confirmação foi mantida?
# Só lê arquivos. Não altera nada.
# Rodar na raiz do projeto desigualdades_dengue.
# ============================================================

verificar_etapa92 <- function() {

  pastas <- c("dados_brutos", "dados_tratados")
  pastas <- pastas[dir.exists(pastas)]
  if (length(pastas) == 0) stop("Rode na pasta raiz do projeto.")

  # ----------------------------------------------------------
  message("1/3 — Arquivos encontrados (nome, tamanho em MB)...")
  # ----------------------------------------------------------
  arq <- list.files(pastas, recursive = TRUE, full.names = TRUE)
  info <- data.frame(
    arquivo = arq,
    mb = round(file.size(arq) / 1024^2, 1),
    stringsAsFactors = FALSE
  )

  procura <- function(rotulo, padrao) {
    achou <- info[grepl(padrao, info$arquivo, ignore.case = TRUE), ]
    message("\n== ", rotulo, ": ", nrow(achou), " arquivo(s)")
    if (nrow(achou) > 0) print(achou, row.names = FALSE)
  }

  # SINAN dengue por ano (DENGBR14, dengue_2014, etc.)
  for (ano in 2014:2025) {
    aa <- substr(ano, 3, 4)
    procura(paste("SINAN dengue", ano),
            paste0("(deng[a-z]*", aa, "|deng[a-z_]*", ano, "|sinan[a-z_]*", ano, ")"))
  }
  procura("População (RIPSA/IBGE/estimativas)", "pop|ripsa|estimativ")
  procura("Censo 2010", "2010|censo_?10|atlas|pnud")
  procura("SIH (internações)", "sih|aih|internac")
  procura("CNES", "cnes")

  # ----------------------------------------------------------
  message("\n2/3 — Colunas das bases tratadas (procura critério e ano)...")
  # ----------------------------------------------------------
  rds <- info$arquivo[grepl("\\.rds$", info$arquivo, ignore.case = TRUE) &
                        info$mb < 300]
  achados <- list()
  for (f in rds) {
    obj <- tryCatch(readRDS(f), error = function(e) NULL)
    if (is.null(obj)) next
    tabelas <- if (is.data.frame(obj)) list(base = obj) else
      Filter(is.data.frame, if (is.list(obj)) obj else list())
    for (nm in names(tabelas)) {
      cols <- names(tabelas[[nm]])
      alvo <- grep("crit|classi|conf|ano", cols, ignore.case = TRUE, value = TRUE)
      if (length(alvo) > 0) {
        anos <- if ("ano" %in% cols) paste(range(tabelas[[nm]]$ano, na.rm = TRUE), collapse = "-") else ""
        achados[[length(achados) + 1]] <- data.frame(
          arquivo = basename(f), tabela = nm,
          colunas = paste(alvo, collapse = ", "), anos = anos)
      }
    }
  }
  if (length(achados) > 0) {
    print(do.call(rbind, achados), row.names = FALSE)
  } else {
    message("Nenhuma coluna de critério/classificação encontrada nas bases .rds.")
  }

  # ----------------------------------------------------------
  message("\n3/3 — Resumo")
  # ----------------------------------------------------------
  message("Copie toda a saída do console e envie no chat.")
  invisible(info)
}

resultado92 <- verificar_etapa92()
