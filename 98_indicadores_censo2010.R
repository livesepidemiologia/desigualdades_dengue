# ============================================================
# 98 — Indicadores socioambientais do Censo 2010 (para 2014–2019)
# Mesmas definições usadas com o Censo 2022 (etapa 56):
#   Renda          Tabela 3563, var. 2010: rendimento nominal médio
#                  mensal per capita dos domicílios particulares
#                  permanentes (situação Total, classe Total)
#   Escolaridade   Tabela 3547, var. 1643: % de pessoas de 25 anos
#                  ou mais com médio completo ou superior
#                  (categorias 9495 + 99713 / Total)
#   Água           Tabela 3218, var. 96: % de domicílios sem rede geral
#   Esgotamento    Tabela 3218: % sem rede geral de esgoto/pluvial
#                  ou fossa séptica (9678 + 9679)
#   Lixo           Tabela 3218: % sem coleta (2520 = coletado)
# No SIDRA, "-" significa zero; é lido como 0 (versão 2 do script).
# Municípios instalados após 2010 recebem o valor do município de origem.
#
# Compara com 2022 (correlação de Spearman entre as posições dos
# municípios) e lista os municípios sem dado em 2010.
# ============================================================

executar_etapa98 <- function() {

  for (p in c("httr2", "dplyr", "purrr", "tibble")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages({ library(httr2); library(dplyr); library(purrr) })

  api <- "https://servicodados.ibge.gov.br/api/v3/agregados"
  pasta_bruta <- "dados_brutos/censo2010"
  pasta_saida <- "dados_tratados/serie_longa"
  dir.create(pasta_bruta, showWarnings = FALSE, recursive = TRUE)
  dir.create(pasta_saida, showWarnings = FALSE, recursive = TRUE)

  pegar <- function(url, query = list()) {
    request(url) |> req_url_query(!!!query) |> req_timeout(300) |>
      req_retry(max_tries = 4, backoff = ~ 10) |>
      req_perform() |> resp_body_json(simplifyVector = FALSE)
  }

  # Monta o filtro de classificações: categorias pedidas na classificação
  # de interesse e "Total" em todas as outras da tabela.
  filtro <- function(tabela, alvo) {
    meta <- pegar(paste0(api, "/", tabela, "/metadados"))
    partes <- map_chr(meta$classificacoes, function(cl) {
      id <- as.character(cl$id)
      if (!is.null(alvo[[id]])) {
        cats <- alvo[[id]]
      } else {
        tot <- keep(cl$categorias, ~ grepl("^Total$", .x$nome))
        if (length(tot) == 0) stop("Sem categoria Total na classificação ", id,
                                   " da tabela ", tabela)
        cats <- as.character(tot[[1]]$id)
      }
      paste0(id, "[", paste(cats, collapse = ","), "]")
    })
    paste(partes, collapse = "|")
  }

  baixar <- function(rotulo, tabela, variavel, alvo) {
    arq <- file.path(pasta_bruta, paste0(rotulo, "_v2.rds"))
    if (file.exists(arq)) return(readRDS(arq))
    message("   ", rotulo, " (tabela ", tabela, ")...")
    cls <- filtro(tabela, alvo)
    res <- pegar(paste0(api, "/", tabela, "/periodos/2010/variaveis/", variavel),
                 list(localidades = "N6[all]", classificacao = cls))
    # Leitura com lapply (sem purrr) e tratamento de valores ausentes na API
    partes <- lapply(res[[1]]$resultados, function(r) {
      cat_ids <- vapply(r$classificacoes, function(cl) names(cl$categoria)[1], character(1))
      chave <- paste(cat_ids, collapse = "_")
      linhas <- lapply(r$series, function(s) {
        bruto <- s$serie[["2010"]]
        bruto <- if (is.null(bruto) || length(bruto) == 0) NA_character_ else as.character(bruto)[1]
        data.frame(codigo_ibge = as.character(s$localidade$id),
                   nome = as.character(s$localidade$nome),
                   chave = chave, bruto = bruto, stringsAsFactors = FALSE)
      })
      do.call(rbind, linhas)
    })
    d <- tibble::as_tibble(do.call(rbind, partes))
    # No SIDRA, "-" é zero absoluto; "X" (sigilo), "..." e vazio ficam NA
    d$valor <- ifelse(d$bruto %in% "-", 0, suppressWarnings(as.numeric(d$bruto)))
    attr(d, "classificacao") <- cls
    saveRDS(d, arq)
    d
  }

  # ----------------------------------------------------------
  message("1/4 — Baixando tabelas do Censo 2010 (SIDRA)...")
  # ----------------------------------------------------------
  renda <- baixar("renda_3563", 3563, 2010, list())
  escol <- baixar("escolaridade_3547", 3547, 1643, list("1568" = c("0", "9495", "99713")))
  agua  <- baixar("agua_3218", 3218, 96, list("61" = c("0", "92853")))
  esgot <- baixar("esgoto_3218", 3218, 96, list("299" = c("0", "9678", "9679")))
  lixo  <- baixar("lixo_3218", 3218, 96, list("67" = c("0", "2520")))

  # ----------------------------------------------------------
  message("2/4 — Calculando os indicadores...")
  # ----------------------------------------------------------
  # Em cada tabela, a chave junta as categorias de todas as classificações.
  # A categoria de interesse é identificada por conter o código dela.
  soma <- function(d, codigos) {
    d |> filter(map_lgl(strsplit(chave, "_"), ~ any(.x %in% codigos))) |>
      group_by(codigo_ibge) |> summarise(v = sum(valor, na.rm = FALSE), .groups = "drop")
  }
  total <- function(d) {
    d |> filter(map_lgl(strsplit(chave, "_"), ~ all(.x == "0"))) |>
      transmute(codigo_ibge, total = valor)
  }

  ind <- list(
    renda |> filter(map_lgl(strsplit(chave, "_"), ~ all(.x %in% c("6795", "9680")))) |>
      transmute(codigo_ibge, estratificador = "Renda", valor_2010 = valor),
    total(escol) |> inner_join(soma(escol, c("9495", "99713")), by = "codigo_ibge") |>
      transmute(codigo_ibge, estratificador = "Escolaridade", valor_2010 = 100 * v / total),
    total(agua) |> inner_join(soma(agua, "92853"), by = "codigo_ibge") |>
      transmute(codigo_ibge, estratificador = "Privação de água", valor_2010 = 100 - 100 * v / total),
    total(esgot) |> inner_join(soma(esgot, c("9678", "9679")), by = "codigo_ibge") |>
      transmute(codigo_ibge, estratificador = "Privação de esgotamento", valor_2010 = 100 - 100 * v / total),
    total(lixo) |> inner_join(soma(lixo, "2520"), by = "codigo_ibge") |>
      transmute(codigo_ibge, estratificador = "Privação de coleta de lixo", valor_2010 = 100 - 100 * v / total)
  ) |> bind_rows()

  # Municípios instalados depois do Censo 2010 recebem o valor do
  # município de origem (o de maior área cedida), identificado pelo nome.
  origem <- c("1504752" = "Santarém - PA", "4212650" = "Laguna - SC",
              "4220000" = "Içara - SC", "4314548" = "Bento Gonçalves - RS",
              "5006275" = "Costa Rica - MS", "5101837" = "Sorriso - MT")
  nomes <- renda |> distinct(codigo_ibge, nome)
  cod_origem <- nomes$codigo_ibge[match(origem, nomes$nome)]
  if (anyNA(cod_origem)) {
    stop("Município de origem não encontrado pelo nome: ",
         paste(origem[is.na(cod_origem)], collapse = ", "))
  }
  imput <- tibble(codigo_ibge = names(origem), cod_origem = cod_origem, nome_origem = unname(origem))
  message("\nMunicípios criados após 2010 e município de origem usado:")
  print(imput)
  ind <- bind_rows(
    ind |> mutate(imputado_origem = FALSE),
    imput |> inner_join(ind, by = c("cod_origem" = "codigo_ibge")) |>
      transmute(codigo_ibge, estratificador, valor_2010, imputado_origem = TRUE)
  )

  message("\nResumo por indicador (2010):")
  print(ind |> group_by(estratificador) |>
          summarise(municipios = n(), faltantes = sum(is.na(valor_2010)),
                    minimo = round(min(valor_2010, na.rm = TRUE), 1),
                    mediana = round(median(valor_2010, na.rm = TRUE), 1),
                    maximo = round(max(valor_2010, na.rm = TRUE), 1), .groups = "drop"),
        width = Inf)

  # ----------------------------------------------------------
  message("3/4 — Comparando com 2022 (etapa 56)...")
  # ----------------------------------------------------------
  e56 <- readRDS("dados_tratados/integracao_nacional/br_56_estratificadores_referencia_2022.rds")$atribuicao_municipal |>
    transmute(codigo_ibge = as.character(codigo_ibge), estratificador, valor_2022)

  comp <- e56 |> filter(estratificador %in% unique(ind$estratificador)) |>
    left_join(ind, by = c("codigo_ibge", "estratificador"))

  message("\nCorrelação de Spearman 2010 x 2022 e municípios de 2022 sem dado em 2010:")
  print(comp |> group_by(estratificador) |>
          summarise(rho = round(cor(valor_2010, valor_2022, method = "spearman",
                                    use = "complete.obs"), 3),
                    sem_2010 = sum(is.na(valor_2010)), .groups = "drop"), width = Inf)

  sem <- comp |> filter(is.na(valor_2010)) |> distinct(codigo_ibge)
  message("\nCódigos de 2022 ainda sem valor em 2010 (deveria ser zero ou quase):")
  print(comp |> filter(is.na(valor_2010)) |> count(estratificador))
  print(head(sem$codigo_ibge, 30))

  # ----------------------------------------------------------
  message("4/4 — Salvando...")
  # ----------------------------------------------------------
  saveRDS(list(indicadores_2010 = ind, comparacao_2022 = comp, sem_valor_2010 = sem,
               notas = c("Renda: SIDRA 3563 v2010; Escolaridade: 3547 v1643 (9495+99713);",
                         "Água/Esgoto/Lixo: SIDRA 3218 v96 (61=92853; 299=9678+9679; 67=2520).",
                         "Privações em % de domicílios particulares permanentes.")),
          file.path(pasta_saida, "br_98_indicadores_censo2010.rds"))

  message("Pronto. Copie a saída a partir de 'Resumo por indicador' e envie no chat.")
  invisible(ind)
}

resultado98 <- executar_etapa98()
