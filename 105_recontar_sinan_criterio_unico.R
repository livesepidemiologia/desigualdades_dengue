# ============================================================
# 105. Recontagem do SINAN com um único critério, 2014-2025
#
# A série tinha duas regras de ano: 2022-2025 usava o ano civil da
# notificação (DT_NOTIFIC) e 2014-2021 usava o ano do arquivo.
# Aqui os doze anos seguem a mesma regra da análise principal:
#   ano      = ano civil de DT_NOTIFIC;
#   agravo   = A90 ou não preenchido;
#   casos    = todas as notificações, exceto descartadas (CLASSI_FIN 5)
#              e código 13;
#   residência no município (ID_MN_RESI).
# Confirmados: CLASSI_FIN 10, 11 e 12, mais os códigos 1 a 4 da
# classificação antiga, que ainda aparecem no arquivo de 2016.
#
# Lê os CSV que já estão em dados_brutos/dengue. Não baixa nada e não
# altera nenhuma base anterior. Cada arquivo lido fica salvo; se parar,
# rode de novo. O arquivo de 2024 é o maior e demora mais.
# ============================================================

executar_etapa105 <- function(anos = 2014:2025) {

  for (p in c("data.table", "dplyr")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages(library(dplyr))
  largura <- options(width = 200)
  on.exit(options(largura), add = TRUE)
  mostrar <- function(x) print(as.data.frame(x), row.names = FALSE)

  pasta_bruta <- "dados_brutos/dengue"
  pasta_sl <- "dados_tratados/serie_longa"
  pasta_cache <- file.path(pasta_sl, "etapa105_cache")
  dir.create(pasta_cache, showWarnings = FALSE, recursive = TRUE)

  colunas <- c("ID_AGRAVO", "DT_NOTIFIC", "ID_MN_RESI", "CLASSI_FIN", "CRITERIO")
  limpar <- function(x) {
    x <- trimws(as.character(x))
    x[x %in% c("", "NA", "NULL")] <- NA_character_
    x
  }

  partes <- list()
  resumo <- list()
  for (ano in anos) {
    cache <- file.path(pasta_cache, sprintf("arquivo_%d.rds", ano))
    if (file.exists(cache)) {
      r <- readRDS(cache)
      message(ano, ": lido do disco")
    } else {
      pasta <- file.path(pasta_bruta, ano)
      csv <- list.files(pasta, "\\.csv$", full.names = TRUE,
                        recursive = TRUE, ignore.case = TRUE)
      if (length(csv) != 1) {
        stop("Esperado um CSV em ", pasta, "; encontrados: ", length(csv))
      }
      message(ano, ": lendo ", basename(csv), "...")
      cab <- names(data.table::fread(csv, nrows = 0))
      if (!all(colunas %in% cab)) {
        stop("Faltam colunas em ", basename(csv), ": ",
             paste(setdiff(colunas, cab), collapse = ", "))
      }
      x <- data.table::fread(csv, select = colunas, colClasses = "character",
                             showProgress = FALSE)
      n_lido <- nrow(x)

      # Datas distintas; aceita AAAA-MM-DD e DD/MM/AAAA
      dts <- unique(x$DT_NOTIFIC)
      d <- limpar(dts)
      dia <- as.Date(rep(NA_character_, length(d)))
      a <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", d)
      b <- grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}", d)
      dia[a] <- as.Date(substr(d[a], 1, 10), format = "%Y-%m-%d")
      dia[b] <- as.Date(substr(d[b], 1, 10), format = "%d/%m/%Y")
      ano_not <- as.integer(format(dia, "%Y"))[match(x$DT_NOTIFIC, dts)]

      tab <- tibble::tibble(
        ano = ano_not,
        cod6 = substr(limpar(x$ID_MN_RESI), 1, 6),
        agravo = limpar(x$ID_AGRAVO),
        cf = suppressWarnings(as.integer(limpar(x$CLASSI_FIN))),
        cr = suppressWarnings(as.integer(limpar(x$CRITERIO)))
      )
      rm(x); invisible(gc())

      resumo_arq <- tibble::tibble(
        arquivo = ano, registros = n_lido,
        sem_data = sum(is.na(tab$ano)),
        outro_ano = sum(tab$ano != ano, na.rm = TRUE),
        outro_agravo = sum(!is.na(tab$agravo) & tab$agravo != "A90"),
        descartados = sum(tab$cf %in% 5L), codigo_13 = sum(tab$cf %in% 13L),
        classif_antiga = sum(tab$cf %in% 1:4))

      cont <- tab |>
        filter(is.na(agravo) | agravo == "A90", !(cf %in% c(5L, 13L))) |>
        group_by(ano, cod6) |>
        summarise(casos = n(),
                  confirmados = sum(cf %in% c(1:4, 10:12)),
                  inconclusivos = sum(cf %in% 8L),
                  conf_lab = sum(cf %in% c(1:4, 10:12) & cr %in% 1L),
                  conf_clin_epi = sum(cf %in% c(1:4, 10:12) & cr %in% 2L),
                  .groups = "drop") |>
        mutate(arquivo = !!ano)
      r <- list(contagem = cont, resumo = resumo_arq)
      saveRDS(r, cache)
      rm(tab, cont); invisible(gc())
    }
    partes[[as.character(ano)]] <- r$contagem
    resumo[[as.character(ano)]] <- r$resumo
  }
  partes <- bind_rows(partes)
  resumo <- bind_rows(resumo)

  serie <- partes |>
    filter(ano %in% 2014:2025) |>
    group_by(ano, cod6) |>
    summarise(across(c(casos, confirmados, inconclusivos, conf_lab, conf_clin_epi), sum),
              .groups = "drop")

  message("\n===== CONFERÊNCIA =====")
  message("\n1) Arquivos lidos (sem_data e outro_agravo devem ser zero ou muito poucos)")
  mostrar(resumo)

  message("\n2) Casos prováveis por ano: regra anterior e regra única")
  por_arquivo <- partes |> group_by(ano = arquivo) |>
    summarise(ano_do_arquivo = sum(casos), .groups = "drop")
  nac <- serie |> group_by(ano) |>
    summarise(ano_da_notificacao = sum(casos), confirmados = sum(confirmados), .groups = "drop") |>
    left_join(por_arquivo, by = "ano") |>
    mutate(diferenca = ano_da_notificacao - ano_do_arquivo,
           dif_pct = round(100 * diferenca / ano_do_arquivo, 2))
  mostrar(nac)

  # 2022-2025 deve reproduzir a etapa 40, que já usava esta regra
  message("\n3) 2022-2025: esta contagem e a da etapa 40 (devem ser iguais)")
  ref <- c("2022" = 1405095, "2023" = 1645560, "2024" = 6567125, "2025" = 1634352)
  # A etapa 40 leu só os arquivos de 2022 a 2025; aqui se compara o mesmo recorte
  ig <- partes |> filter(arquivo >= 2022, ano %in% 2022:2025) |>
    group_by(ano) |>
    summarise(etapa_105 = sum(casos), .groups = "drop") |>
    mutate(etapa_40 = unname(ref[as.character(ano)]), igual = etapa_105 == etapa_40)
  antes <- partes |> filter(arquivo == 2021, ano == 2022)
  message("   Notificações de 2022 que estão no arquivo de 2021 (somadas à série): ",
          sum(antes$casos))
  mostrar(ig)
  if (nrow(ig) == 4 && all(ig$igual)) {
    message("Conferência aprovada.")
  } else {
    message("ATENÇÃO: há diferença. Envie esta saída no chat antes de seguir.")
  }

  saveRDS(list(serie = serie, partes = partes, resumo = resumo, conferencia = ig,
               notas = c("Ano civil de DT_NOTIFIC; agravo A90 ou ausente; sem CLASSI_FIN 5 e 13.",
                         "Confirmados: CLASSI_FIN 10-12 e códigos antigos 1-4.")),
          file.path(pasta_sl, "br_105_sinan_criterio_unico_2014_2025.rds"))
  message("\nPronto. Salvo em ", file.path(pasta_sl, "br_105_sinan_criterio_unico_2014_2025.rds"))
  invisible(NULL)
}

executar_etapa105()
