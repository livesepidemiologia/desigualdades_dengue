# ============================================================
# 96 — População municipal 2014–2025 (estimativas RIPSA/MS) via TabNet
# Fonte: DATASUS/TabNet, "População Residente - Estudo de Estimativas
# Populacionais por Município, Idade e Sexo 2000-2026 - Brasil"
# (ibge/cnv/popsvs2024br.def), Linha = Município, Coluna = Ano.
#
# Faz a mesma consulta que o formulário do TabNet, salva o CSV bruto
# e compara 2022–2025 com o arquivo usado até agora
# (populacao_ms_2022_2025, versão 2000-2025 da estimativa).
# ============================================================

executar_etapa96 <- function(anos = 2014:2025) {

  for (p in c("httr2", "dplyr", "tidyr")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages({ library(httr2); library(dplyr) })

  url <- "http://tabnet.datasus.gov.br/cgi/tabcgi.exe?ibge/cnv/popsvs2024br.def"
  pasta_bruta <- "dados_brutos"
  pasta_saida <- "dados_tratados/serie_longa"
  dir.create(pasta_saida, showWarnings = FALSE, recursive = TRUE)

  # ---- Corpo do formulário (o TabNet espera texto em latin1) --------
  campos <- c(
    Linha = "Município", Coluna = "Ano", Incremento = "População_residente",
    setNames(sprintf("pop%02d.dbf", rev(anos) %% 100), rep("Arquivos", length(anos))),
    "SRegião" = "TODAS_AS_CATEGORIAS__",
    "SUnidade_da_Federação" = "TODAS_AS_CATEGORIAS__",
    "SMunicípio" = "TODAS_AS_CATEGORIAS__",
    "SCapital" = "TODAS_AS_CATEGORIAS__",
    "SRegião_de_Saúde_(CIR)" = "TODAS_AS_CATEGORIAS__",
    "SMacrorregião_de_Saúde" = "TODAS_AS_CATEGORIAS__",
    "SMicrorregião_IBGE" = "TODAS_AS_CATEGORIAS__",
    "SRegião_Metropolitana_-_RIDE" = "TODAS_AS_CATEGORIAS__",
    "SMacrorregião_PNDR" = "TODAS_AS_CATEGORIAS__",
    "SAmazônia_Legal" = "TODAS_AS_CATEGORIAS__",
    "SSemiárido" = "TODAS_AS_CATEGORIAS__",
    "SFaixa_de_Fronteira" = "TODAS_AS_CATEGORIAS__",
    "SZona_de_Fronteira" = "TODAS_AS_CATEGORIAS__",
    "SMunicípio_de_extrema_pobreza" = "TODAS_AS_CATEGORIAS__",
    "SSexo" = "TODAS_AS_CATEGORIAS__",
    "SFaixa_Etária_1" = "TODAS_AS_CATEGORIAS__",
    "SFaixa_Etária_2" = "TODAS_AS_CATEGORIAS__",
    "SIdade_simples" = "TODAS_AS_CATEGORIAS__",
    formato = "prn"
  )
  # Codifica byte a byte em latin1 (ex.: "í" vira %ED), como o navegador faz
  cod <- function(x) vapply(x, function(s) {
    b <- as.integer(iconv(s, "UTF-8", "latin1", toRaw = TRUE)[[1]])
    livre <- (b >= 48 & b <= 57) | (b >= 65 & b <= 90) | (b >= 97 & b <= 122) |
      b %in% c(45L, 46L, 95L, 126L)
    paste0(ifelse(livre, vapply(b, function(i) rawToChar(as.raw(i)), ""),
                  sprintf("%%%02X", b)), collapse = "")
  }, character(1), USE.NAMES = FALSE)
  corpo <- paste(paste0(cod(names(campos)), "=", cod(unname(campos))), collapse = "&")

  # ---- Consulta --------------------------------------------------------
  message("1/4 — Consultando o TabNet (pode levar 1 a 2 minutos)...")
  resp <- request(url) |>
    req_method("POST") |>
    req_body_raw(charToRaw(corpo), type = "application/x-www-form-urlencoded") |>
    req_timeout(600) |> req_retry(max_tries = 3, backoff = ~ 15) |>
    req_perform()
  html <- resp_body_string(resp, encoding = "latin1")

  # ---- Extrair a tabela (formato "prn": colunas separadas por ;) ------
  message("2/4 — Lendo a tabela...")
  writeLines(html, file.path(pasta_bruta, "populacao_ms_2014_2025_resposta.html"), useBytes = TRUE)
  texto <- gsub("<[^>]+>", "\n", html)            # remove tags HTML
  texto <- gsub("&quot;", "\"", texto, fixed = TRUE)  # aspas codificadas no HTML
  texto <- gsub("&amp;", "&", texto, fixed = TRUE)
  linhas <- trimws(strsplit(texto, "[\r\n]+")[[1]])
  ini <- grep('^"Munic', linhas)[1]
  fim <- grep('^"Total"', linhas)[1]
  if (is.na(ini) || is.na(fim)) {
    message("Início da resposta do TabNet:")
    cat(substr(gsub("\\s+", " ", texto), 1, 1500), "\n")
    stop("Tabela não encontrada. A resposta completa foi salva em ",
         file.path(pasta_bruta, "populacao_ms_2014_2025_resposta.html"))
  }
  bruto <- linhas[ini:fim]
  writeLines(c("Fonte: DATASUS/TabNet, ibge/cnv/popsvs2024br.def (Estimativas 2000-2026).",
               paste("Consulta:", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
               bruto),
             file.path(pasta_bruta, "populacao_ms_2014_2025.csv"), useBytes = TRUE)

  tab <- read.csv2(text = bruto, check.names = FALSE, stringsAsFactors = FALSE,
                   colClasses = "character")
  names(tab)[1] <- "municipio"
  tab <- tab[tab$municipio != "Total", ]
  pop <- tab |>
    mutate(cod6 = substr(municipio, 1, 6), nome = trimws(substring(municipio, 8))) |>
    tidyr::pivot_longer(as.character(anos), names_to = "ano", values_to = "valor_original") |>
    mutate(ano = as.integer(ano),
           populacao = suppressWarnings(as.numeric(gsub("\\.", "", valor_original))))

  # ---- Conferências ----------------------------------------------------
  message("3/4 — Conferências...")
  message("\nMunicípios e total nacional por ano:")
  print(pop |> group_by(ano) |>
          summarise(municipios = n_distinct(cod6), sem_valor = sum(is.na(populacao)),
                    total = sum(populacao, na.rm = TRUE), .groups = "drop"), width = Inf)

  antigo_arq <- "dados_tratados/populacao_ms_2022_2025.rds"
  if (file.exists(antigo_arq)) {
    antigo <- readRDS(antigo_arq)
    col_cod <- intersect(c("codigo_ibge", "cod6", "codigo", "cod_municipio"), names(antigo))[1]
    col_pop <- intersect(c("populacao", "valor", "pop"), names(antigo))[1]
    if (!is.na(col_cod) && !is.na(col_pop) && "ano" %in% names(antigo)) {
      comp <- antigo |>
        transmute(cod6 = substr(as.character(.data[[col_cod]]), 1, 6),
                  ano = as.integer(ano), pop_antiga = as.numeric(.data[[col_pop]])) |>
        inner_join(pop |> select(cod6, ano, populacao), by = c("cod6", "ano"))
      message("\n2022–2025: versão nova (2000-2026) x arquivo usado (2000-2025):")
      print(comp |> group_by(ano) |>
              summarise(municipios = n(),
                        iguais = sum(pop_antiga == populacao, na.rm = TRUE),
                        dif_total = sum(populacao - pop_antiga, na.rm = TRUE),
                        dif_max_pct = round(max(abs(populacao / pop_antiga - 1), na.rm = TRUE) * 100, 2),
                        .groups = "drop"), width = Inf)
    } else {
      message("Não reconheci as colunas de ", antigo_arq, ": ",
              paste(names(antigo), collapse = ", "))
    }
  }

  # ---- Salvar ----------------------------------------------------------
  message("\n4/4 — Salvando...")
  saveRDS(pop, file.path(pasta_saida, "br_96_populacao_ms_2014_2025.rds"))
  message("Pronto. Copie a saída a partir de 'Municípios e total nacional' e envie no chat.")
  invisible(pop)
}

resultado96 <- executar_etapa96()
