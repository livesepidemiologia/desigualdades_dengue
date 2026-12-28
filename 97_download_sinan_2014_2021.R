# ============================================================
# 97 — SINAN dengue 2014–2021: download e contagem municipal
# Mesma fonte dos arquivos de 2022–2025 (OpenDataSUS, DENGBRaa.csv.zip).
# Conta casos prováveis (exclui descartados, CLASSI_FIN 5) por
# município de residência e ano do arquivo, como na análise principal.
#
# Retoma de onde parou: anos já baixados ou já contados não são
# refeitos. Cada ano pode ter mais de 1 GB descompactado.
# ============================================================

# install.packages(c("data.table", "dplyr"))

executar_etapa97 <- function(anos = 2014:2021) {

  for (p in c("data.table", "dplyr")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages(library(dplyr))
  options(timeout = 7200)

  base_url <- "https://s3.sa-east-1.amazonaws.com/ckan.saude.gov.br/SINAN/Dengue/csv/"
  pasta_bruta <- "dados_brutos/dengue"
  pasta_cont <- "dados_tratados/serie_longa"
  dir.create(pasta_cont, showWarnings = FALSE, recursive = TRUE)

  colunas <- c("ID_MN_RESI", "NU_ANO", "CLASSI_FIN", "CRITERIO", "SG_UF")
  resumo <- list()

  for (ano in anos) {
    aa <- sprintf("%02d", ano %% 100)
    arq_cont <- file.path(pasta_cont, sprintf("sinan_contagem_%d.rds", ano))
    if (file.exists(arq_cont)) {
      message(ano, ": já contado, pulando.")
      resumo[[as.character(ano)]] <- readRDS(arq_cont)$resumo
      next
    }

    pasta_ano <- file.path(pasta_bruta, ano)
    dir.create(pasta_ano, showWarnings = FALSE, recursive = TRUE)
    zip <- file.path(pasta_bruta, sprintf("DENGBR%s.csv.zip", aa))
    url <- paste0(base_url, sprintf("DENGBR%s.csv.zip", aa))

    if (!file.exists(zip)) {
      message(ano, ": baixando ", url)
      ok <- tryCatch({ download.file(url, zip, mode = "wb", quiet = TRUE); TRUE },
                     error = function(e) { message("   falhou: ", conditionMessage(e)); FALSE })
      if (!ok) { unlink(zip); next }
      writeLines(c("Fonte: Ministério da Saúde — Sinan/Dengue.",
                   paste("URL:", url),
                   paste("Data e hora do download:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
                   paste("MD5 local:", unname(tools::md5sum(zip)))),
                 file.path(pasta_bruta, sprintf("DENGBR%s_fonte.txt", aa)))
    }

    csv <- list.files(pasta_ano, "\\.csv$", full.names = TRUE)
    if (length(csv) == 0) {
      message(ano, ": descompactando...")
      unzip(zip, exdir = pasta_ano)
      csv <- list.files(pasta_ano, "\\.csv$", full.names = TRUE, recursive = TRUE)
    }
    csv <- csv[1]

    message(ano, ": lendo colunas selecionadas...")
    cab <- names(data.table::fread(csv, nrows = 0))
    faltam <- setdiff(colunas, cab)
    if (length(faltam) > 0) {
      message("   Colunas ausentes em ", ano, ": ", paste(faltam, collapse = ", "))
    }
    x <- data.table::fread(csv, select = intersect(colunas, cab),
                           colClasses = "character", showProgress = FALSE)

    classif <- as.data.frame(table(CLASSI_FIN = x$CLASSI_FIN, useNA = "ifany"))

    cont <- x |>
      as_tibble() |>
      mutate(cf = suppressWarnings(as.integer(CLASSI_FIN)),
             cr = suppressWarnings(as.integer(CRITERIO)),
             cod6 = substr(trimws(ID_MN_RESI), 1, 6)) |>
      filter(!(cf %in% 5)) |>
      group_by(cod6) |>
      summarise(casos = n(),
                confirmados_10_12 = sum(cf %in% 10:12),
                inconclusivos = sum(cf %in% 8),
                conf_lab = sum(cf %in% 10:12 & cr %in% 1),
                conf_clin_epi = sum(cf %in% 10:12 & cr %in% 2),
                .groups = "drop") |>
      mutate(ano = ano)

    res <- tibble(ano = ano,
                  registros_arquivo = nrow(x),
                  descartados = sum(x$CLASSI_FIN %in% "5"),
                  casos_provaveis = sum(cont$casos),
                  notificacoes_ES = sum(x$SG_UF %in% "32" & !(x$CLASSI_FIN %in% "5")))

    saveRDS(list(contagem = cont, classificacao = classif, resumo = res), arq_cont)
    resumo[[as.character(ano)]] <- res
    rm(x); invisible(gc())
    message("   ok: ", format(res$casos_provaveis, big.mark = "."), " casos prováveis.")
  }

  message("\nResumo por ano (confira descartados e a cobertura do ES):")
  print(bind_rows(resumo), width = Inf)

  conts <- list.files(pasta_cont, "^sinan_contagem_\\d{4}\\.rds$", full.names = TRUE)
  serie <- bind_rows(lapply(conts, function(f) readRDS(f)$contagem))
  saveRDS(serie, file.path(pasta_cont, "br_97_sinan_municipal_2014_2021.rds"))

  message("\nPronto. Copie a saída a partir de 'Resumo por ano' e envie no chat.")
  message("Depois de conferir, os CSV descompactados podem ser apagados para liberar espaço.")
  invisible(serie)
}

resultado97 <- executar_etapa97()
