# ============================================================
# 91 — Composição do escore de vulnerabilidade acumulada
# Brasil, 2022–2025 | Cenário A | regra atual do numerador
#
# Responde aos comentários do orientador:
#   - S6 Table: composição do escore (indicador, definição,
#     direção, ponto de corte do tercil de pior condição,
#     nº de municípios no tercil e valores médios por tercil)
#   - Distribuição dos municípios da tipologia por região
#     (para descrever a localização sem citar UFs no texto)
#   - Conferência da direção do indicador de escolaridade
#
# Usa as mesmas bases da etapa 88 (etapas 56 e 59).
# Não altera nenhuma base anterior.
# ============================================================

executar_etapa91 <- function() {

  pacotes <- c("dplyr", "tidyr", "tibble", "gt")
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  if (length(faltantes) > 0) {
    stop("Instale os pacotes: ", paste(faltantes, collapse = ", "),
         call. = FALSE)
  }

  suppressPackageStartupMessages({
    library(dplyr)
    library(gt)
  })

  pasta <- "dados_tratados/integracao_nacional"
  relatorios <- "resultados/tabelas"
  pasta_ms <- "resultados/tabelas_manuscrito"
  dir.create(relatorios, showWarnings = FALSE, recursive = TRUE)
  dir.create(pasta_ms, showWarnings = FALSE, recursive = TRUE)

  arquivos <- c(
    etapa59 = file.path(pasta, "br_59_sensibilidade_municipios_sem_registros.rds"),
    etapa56 = file.path(pasta, "br_56_estratificadores_referencia_2022.rds")
  )
  if (any(!file.exists(arquivos))) {
    stop("Arquivos não encontrados:\n",
         paste(arquivos[!file.exists(arquivos)], collapse = "\n"))
  }

  mostrar <- function(x) print(tibble::as_tibble(x), n = Inf, width = Inf)

  num <- function(x, d = 1) {
    ifelse(is.na(x), "",
           formatC(x, format = "f", digits = d,
                   big.mark = ".", decimal.mark = ","))
  }

  # ----------------------------------------------------------
  message("1/5 — Base municipal (igual à etapa 88)...")
  # ----------------------------------------------------------

  etapa59 <- readRDS(arquivos[["etapa59"]])
  etapa56 <- readRDS(arquivos[["etapa56"]])

  painel <- etapa59$base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      ano, populacao,
      casos = as.numeric(casos_fonte_sensibilidade_59)
    )

  municipios <- painel |>
    group_by(codigo_ibge) |>
    summarise(
      casos = sum(casos),
      pessoas_ano = sum(populacao),
      pop_2025 = sum(populacao[ano == 2025]),
      .groups = "drop"
    ) |>
    mutate(
      taxa = casos / pessoas_ano * 1e5,
      cod_uf = substr(codigo_ibge, 1, 2),
      regiao = case_when(
        cod_uf %in% as.character(11:17) ~ "Norte",
        cod_uf %in% as.character(21:29) ~ "Nordeste",
        cod_uf %in% as.character(31:35) ~ "Sudeste",
        cod_uf %in% as.character(41:43) ~ "Sul",
        cod_uf %in% as.character(50:53) ~ "Centro-Oeste"
      )
    )

  if (nrow(municipios) != 5570 || anyNA(municipios$regiao)) {
    stop("A base deveria ter 5.570 municípios com região.")
  }

  # ----------------------------------------------------------
  message("2/5 — Tercis de pior condição (mesma regra da etapa 88)...")
  # ----------------------------------------------------------

  orientacao <- tibble::tribble(
    ~estratificador,              ~sinal, ~definicao_manuscrito,
    "Renda",                       1,     "Renda domiciliar per capita média (R$)",
    "Escolaridade",                1,     "Escolaridade (conferir: qual proporção foi usada)",
    "Privação de água",           -1,     "% de domicílios sem abastecimento por rede geral",
    "Privação de esgotamento",    -1,     "% de domicílios sem rede geral de esgoto ou fossa séptica",
    "Privação de coleta de lixo", -1,     "% de domicílios sem coleta de lixo"
  )

  indicadores <- etapa56$atribuicao_municipal |>
    transmute(codigo_ibge = as.character(codigo_ibge),
              estratificador, valor_2022) |>
    inner_join(orientacao, by = "estratificador") |>
    filter(codigo_ibge %in% municipios$codigo_ibge) |>
    group_by(estratificador) |>
    mutate(tercil_pior = dplyr::ntile(-sinal * valor_2022, 3)) |>
    ungroup()

  # ----------------------------------------------------------
  message("3/5 — S6 Table: composição do escore...")
  # ----------------------------------------------------------

  # Ponto de corte: valor que separa o tercil de pior condição.
  # sinal = +1 (maior é melhor): pior tercil = valores mais baixos -> corte = máximo do tercil 3
  # sinal = -1 (maior é pior):   pior tercil = valores mais altos  -> corte = mínimo do tercil 3
  s6 <- indicadores |>
    group_by(estratificador, definicao_manuscrito, sinal) |>
    summarise(
      municipios_tercil_pior = sum(tercil_pior == 3),
      corte = ifelse(first(sinal) == 1,
                     max(valor_2022[tercil_pior == 3]),
                     min(valor_2022[tercil_pior == 3])),
      media_tercil_melhor = mean(valor_2022[tercil_pior == 1]),
      media_tercil_meio = mean(valor_2022[tercil_pior == 2]),
      media_tercil_pior = mean(valor_2022[tercil_pior == 3]),
      minimo = min(valor_2022),
      maximo = max(valor_2022),
      .groups = "drop"
    ) |>
    mutate(
      criterio = ifelse(sinal == 1,
                        paste0("≤ ", num(corte, 2)),
                        paste0("≥ ", num(corte, 2))),
      ordem = match(estratificador, orientacao$estratificador)
    ) |>
    arrange(ordem) |>
    select(-ordem)

  message("\nConfira a direção: no tercil de PIOR condição a média deve ser")
  message("a mais baixa para renda/escolaridade e a mais alta para as privações.")
  mostrar(s6 |> select(estratificador, criterio, municipios_tercil_pior,
                       media_tercil_melhor, media_tercil_meio, media_tercil_pior))

  # Distribuição do escore (0 a 5)
  escore <- indicadores |>
    group_by(codigo_ibge) |>
    summarise(escore = sum(tercil_pior == 3), .groups = "drop")

  dist_escore <- escore |>
    count(escore, name = "municipios") |>
    mutate(pct = 100 * municipios / sum(municipios))

  message("\nDistribuição do escore (deve bater com a Table 3):")
  mostrar(dist_escore)

  # ----------------------------------------------------------
  message("4/5 — Tipologia por região (para o texto, sem UFs)...")
  # ----------------------------------------------------------

  base <- municipios |>
    left_join(escore, by = "codigo_ibge") |>
    mutate(
      tercil_inc = dplyr::ntile(taxa, 3),
      nivel_vuln = case_when(
        escore >= 3 ~ "alta",
        escore == 0 ~ "favoravel",
        TRUE ~ "intermediaria"
      ),
      tipo = case_when(
        nivel_vuln == "alta" & tercil_inc == 3 ~ "1. Duplo ônus",
        nivel_vuln == "favoravel" & tercil_inc == 3 ~ "2. Favorável e incidência alta",
        nivel_vuln == "alta" & tercil_inc == 1 ~ "3. Vulnerável e incidência baixa",
        nivel_vuln == "favoravel" & tercil_inc == 1 ~ "4. Favorável e incidência baixa",
        TRUE ~ "5. Demais combinações"
      )
    )

  tipo_regiao <- base |>
    count(tipo, regiao, name = "municipios") |>
    group_by(tipo) |>
    mutate(pct = 100 * municipios / sum(municipios)) |>
    arrange(tipo, desc(municipios)) |>
    ungroup()

  message("\nMunicípios de cada tipo por região (confira: Duplo ônus = 191):")
  mostrar(tipo_regiao)

  # ----------------------------------------------------------
  message("5/5 — Salvando...")
  # ----------------------------------------------------------

  write.csv2(s6, file.path(relatorios, "br_91_S6_composicao_escore.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")
  write.csv2(dist_escore, file.path(relatorios, "br_91_distribuicao_escore.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")
  write.csv2(tipo_regiao, file.path(relatorios, "br_91_tipologia_regiao.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")

  g <- s6 |>
    transmute(
      Indicador = estratificador,
      `Definição` = definicao_manuscrito,
      `Critério do tercil de pior condição` = criterio,
      `Municípios no tercil` = num(municipios_tercil_pior, 0),
      `Média no tercil de pior condição` = num(media_tercil_pior, 2),
      `Média no tercil de melhor condição` = num(media_tercil_melhor, 2)
    ) |>
    gt() |>
    tab_header(
      title = "S6 Table. Composição do escore de vulnerabilidade socioambiental acumulada. Brasil, Censo Demográfico de 2022."
    ) |>
    tab_source_note(
      "Escore: número de indicadores (0 a 5) em que o município se situa no tercil de pior condição. Vulnerabilidade alta: escore ≥ 3; condição favorável: escore 0. Tercis definidos pelo número de municípios (n = 5.570)."
    )

  gtsave(g, file.path(pasta_ms, "S6_Table_composicao_escore.docx"))
  gtsave(g, file.path(pasta_ms, "S6_Table_composicao_escore.html"))

  message("\nPronto. Arquivos em ", relatorios, " e ", pasta_ms)
  invisible(list(s6 = s6, dist_escore = dist_escore, tipo_regiao = tipo_regiao))
}

resultado91 <- executar_etapa91()
