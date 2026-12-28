# ============================================================
# 98a — Localizar no SIDRA as tabelas do Censo 2010 equivalentes
#       às usadas para 2022 (renda, escolaridade, água, esgoto, lixo)
#
# Consulta a API de agregados do IBGE, filtra tabelas do Censo
# Demográfico com período 2010 e nível municipal (N6) e lista as
# candidatas com variáveis e classificações. Não baixa dados.
# A escolha das tabelas será feita na conversa, com base nesta saída.
# ============================================================

executar_etapa98a <- function() {

  for (p in c("httr2", "jsonlite", "dplyr", "purrr")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages({ library(httr2); library(dplyr); library(purrr) })

  api <- "https://servicodados.ibge.gov.br/api/v3/agregados"

  pegar <- function(url) {
    request(url) |> req_timeout(120) |> req_retry(max_tries = 3) |>
      req_perform() |> resp_body_json(simplifyVector = FALSE)
  }

  message("1/3 — Lista de pesquisas e tabelas do IBGE...")
  pesquisas <- pegar(api)

  todas <- map_dfr(pesquisas, function(p) {
    if (length(p$agregados) == 0) return(NULL)
    tibble(pesquisa = p$nome,
           tabela = map_chr(p$agregados, ~ as.character(.x$id)),
           nome = map_chr(p$agregados, ~ .x$nome))
  })

  censo <- todas |> filter(grepl("Censo Demogr", pesquisa, ignore.case = TRUE))

  temas <- list(
    renda        = "rendimento.*per capita|per capita.*rendimento",
    escolaridade = "n[ií]vel de instru",
    agua         = "abastecimento de [aá]gua",
    esgoto       = "esgotamento sanit",
    lixo         = "destino do lixo|lixo"
  )

  candidatas <- map_dfr(names(temas), function(t) {
    censo |> filter(grepl(temas[[t]], nome, ignore.case = TRUE)) |>
      mutate(tema = t, .before = 1)
  }) |> distinct(tema, tabela, .keep_all = TRUE)

  message("   Tabelas do Censo por tema (antes de filtrar 2010 e município): ",
          nrow(candidatas))

  message("2/3 — Lendo metadados (período e nível territorial)...")
  meta <- map_dfr(seq_len(nrow(candidatas)), function(i) {
    m <- tryCatch(pegar(paste0(api, "/", candidatas$tabela[i], "/metadados")),
                  error = function(e) NULL)
    if (is.null(m)) return(NULL)
    niveis <- unlist(m$nivelTerritorial$Administrativo)
    tibble(
      tabela = candidatas$tabela[i],
      inicio = as.character(m$periodicidade$inicio),
      fim = as.character(m$periodicidade$fim),
      municipio = "N6" %in% niveis,
      variaveis = paste(map_chr(m$variaveis, ~ paste0(.x$id, " ", .x$nome)), collapse = " | "),
      classificacoes = paste(map_chr(m$classificacoes, function(cl) {
        cats <- map_chr(cl$categorias, ~ paste0(.x$id, "=", .x$nome))
        paste0("[", cl$id, " ", cl$nome, ": ", paste(head(cats, 12), collapse = "; "),
               if (length(cats) > 12) "; ..." else "", "]")
      }), collapse = " ")
    )
  })

  final <- candidatas |>
    inner_join(meta, by = "tabela") |>
    filter(municipio, as.integer(inicio) <= 2010, as.integer(fim) >= 2010) |>
    arrange(tema, as.integer(tabela))

  message("3/3 — Candidatas com 2010 e nível municipal:\n")
  for (i in seq_len(nrow(final))) {
    cat(sprintf("== [%s] Tabela %s: %s\n", final$tema[i], final$tabela[i], final$nome[i]))
    cat("   Variáveis: ", substr(final$variaveis[i], 1, 400), "\n", sep = "")
    cat("   Classificações: ", substr(final$classificacoes[i], 1, 900), "\n\n", sep = "")
  }

  dir.create("resultados/tabelas", showWarnings = FALSE, recursive = TRUE)
  write.csv2(final, "resultados/tabelas/br_98a_tabelas_censo2010_candidatas.csv",
             row.names = FALSE, fileEncoding = "UTF-8")
  message("Pronto. Copie a saída a partir de '3/3' e envie no chat.")
  invisible(final)
}

resultado98a <- executar_etapa98a()
