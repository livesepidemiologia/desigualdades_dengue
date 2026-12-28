# ============================================================
# 95 — Internações por dengue no SIH/SUS, 2014–2025
# Baixa o SIH-RD (AIH reduzida) por UF e competência, guarda só
# as internações por dengue e agrega por município de residência
# e ano de internação.
#
# CID-10 incluídos no diagnóstico principal: A90, A91 e A97 (todos).
#
# O download é longo (27 UFs × ~147 competências). O script retoma
# de onde parou: cada UF/mês processado fica salvo em
# dados_brutos/sih/ e não é baixado de novo.
# Pode rodar à noite. Se cair a internet, basta rodar de novo.
# ============================================================

# ---- Instalação (só na primeira vez) -----------------------
# install.packages(c("remotes", "dplyr", "read.dbc"))
# remotes::install_github("rfsaldanha/microdatasus")

executar_etapa95 <- function(ano_inicio = 2014, competencia_fim = c(2026, 3)) {

  for (p in c("dplyr", "microdatasus")) {
    if (!requireNamespace(p, quietly = TRUE)) {
      stop("Instale o pacote ", p, " (veja o início do script).")
    }
  }
  suppressPackageStartupMessages(library(dplyr))

  pasta_cache <- "dados_brutos/sih"
  pasta_saida <- "dados_tratados/integracao_nacional"
  dir.create(pasta_cache, showWarnings = FALSE, recursive = TRUE)

  ufs <- c("AC","AL","AP","AM","BA","CE","DF","ES","GO","MA","MT","MS","MG",
           "PA","PB","PR","PE","PI","RJ","RN","RS","RO","RR","SC","SP","SE","TO")

  # Competências de jan/ano_inicio até competencia_fim (internações do fim de
  # 2025 podem ser processadas nos primeiros meses de 2026)
  comps <- expand.grid(mes = 1:12, ano = ano_inicio:competencia_fim[1]) |>
    filter(ano < competencia_fim[1] | mes <= competencia_fim[2])

  total <- length(ufs) * nrow(comps); feitos <- 0; falhas <- character(0)
  inicio <- Sys.time()

  for (uf in ufs) {
    for (i in seq_len(nrow(comps))) {
      a <- comps$ano[i]; m <- comps$mes[i]
      feitos <- feitos + 1
      arq <- file.path(pasta_cache, sprintf("sih_dengue_%s_%d_%02d.rds", uf, a, m))
      if (file.exists(arq)) next

      message(sprintf("[%d/%d] %s %d-%02d", feitos, total, uf, a, m))
      x <- tryCatch(
        microdatasus::fetch_datasus(
          year_start = a, month_start = m, year_end = a, month_end = m,
          uf = uf, information_system = "SIH-RD",
          vars = c("MUNIC_RES", "DIAG_PRINC", "DT_INTER", "ANO_CMPT", "MES_CMPT")
        ),
        error = function(e) { message("   erro: ", conditionMessage(e)); NULL }
      )
      if (is.null(x)) {
        falhas <- c(falhas, sprintf("%s %d-%02d", uf, a, m))
        next
      }
      dengue <- x |>
        mutate(diag = toupper(substr(trimws(as.character(DIAG_PRINC)), 1, 3))) |>
        filter(diag %in% c("A90", "A91", "A97")) |>
        mutate(ano_inter = as.integer(substr(as.character(DT_INTER), 1, 4)),
               cod6 = substr(as.character(MUNIC_RES), 1, 6)) |>
        count(cod6, ano_inter, diag, name = "internacoes") |>
        mutate(uf_arquivo = uf, competencia = sprintf("%d-%02d", a, m))
      saveRDS(dengue, arq)
      rm(x); invisible(gc())
    }
  }

  message("\nTempo: ", round(difftime(Sys.time(), inicio, units = "mins")), " min")
  if (length(falhas) > 0) {
    message("Competências que falharam (rode o script de novo para tentar outra vez):")
    print(falhas)
  }

  # ---- Agregação ---------------------------------------------
  arqs <- list.files(pasta_cache, "^sih_dengue_.*\\.rds$", full.names = TRUE)
  lidos <- lapply(arqs, function(f) tryCatch(readRDS(f), error = function(e) NULL))
  ruins <- arqs[vapply(lidos, is.null, logical(1))]
  if (length(ruins) > 0) {
    message("\nArquivos corrompidos (download interrompido). Foram apagados;")
    message("rode o script de novo para baixá-los outra vez:")
    print(basename(ruins))
    file.remove(ruins)
    return(invisible(NULL))
  }
  sih <- bind_rows(lidos)
  message("\nArquivos de cache lidos: ", length(arqs), " de ", total)

  municipal <- sih |>
    filter(ano_inter %in% ano_inicio:2025) |>
    group_by(cod6, ano = ano_inter) |>
    summarise(internacoes = sum(internacoes), .groups = "drop")

  message("\nInternações por dengue por ano de internação:")
  print(municipal |> group_by(ano) |> summarise(internacoes = sum(internacoes)))

  message("\nInternações por código CID (todos os anos):")
  print(sih |> filter(ano_inter %in% ano_inicio:2025) |>
          group_by(diag) |> summarise(internacoes = sum(internacoes)))

  saveRDS(list(municipal = municipal, detalhe = sih,
               competencias_falhas = falhas,
               notas = c("SIH-RD, diagnóstico principal A90, A91 ou A97.",
                         "Município de residência; ano da data de internação.",
                         paste("Competências até", paste(competencia_fim, collapse = "-")))),
          file.path(pasta_saida, "br_95_sih_dengue.rds"))

  message("\nPronto. Copie a saída a partir de 'Tempo:' e envie no chat.")
  invisible(municipal)
}

resultado95 <- executar_etapa95()
