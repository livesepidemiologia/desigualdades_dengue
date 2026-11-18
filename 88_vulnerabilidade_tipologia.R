# ============================================================
# 88 — Vulnerabilidade socioambiental acumulada e tipologia
# Brasil, 2022–2025 | Cenário A | regra atual do numerador
#
# Table 3:  incidência segundo o escore de vulnerabilidade
#           acumulada (0 a 5)
# Table 4:  tipologia dos municípios (vulnerabilidade x
#           incidência) com localização predominante
# S4 Table: vulnerabilidade acumulada dentro das regiões
# S5 Table: indicadores por unidade da federação
#
# Escore de vulnerabilidade: em cada um dos cinco indicadores
# sociais e sanitários (renda, escolaridade, água, esgotamento
# e coleta de lixo), conta-se se o município está no tercil de
# PIOR condição. Escore >= 3 = vulnerabilidade alta;
# escore 0 = condição favorável.
#
# Incidência: média anual 2022–2025 (casos somados / pessoas-ano),
# em tercis de municípios.
#
# Mesma base, numerador e indicadores das etapas 56, 59 e 60.
# Não altera as bases anteriores.
# ============================================================

executar_etapa88 <- function() {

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
  message("1/6 — Montando a base municipal do período...")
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

  if (anyNA(painel$casos) || any(painel$populacao <= 0) ||
      anyDuplicated(painel[c("codigo_ibge", "ano")])) {
    stop("Base inválida. Confira a etapa 59.")
  }

  siglas <- c(
    "11" = "RO", "12" = "AC", "13" = "AM", "14" = "RR", "15" = "PA",
    "16" = "AP", "17" = "TO", "21" = "MA", "22" = "PI", "23" = "CE",
    "24" = "RN", "25" = "PB", "26" = "PE", "27" = "AL", "28" = "SE",
    "29" = "BA", "31" = "MG", "32" = "ES", "33" = "RJ", "35" = "SP",
    "41" = "PR", "42" = "SC", "43" = "RS", "50" = "MS", "51" = "MT",
    "52" = "GO", "53" = "DF"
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
      uf = unname(siglas[cod_uf]),
      regiao = case_when(
        cod_uf %in% as.character(11:17) ~ "Norte",
        cod_uf %in% as.character(21:29) ~ "Nordeste",
        cod_uf %in% as.character(31:35) ~ "Sudeste",
        cod_uf %in% as.character(41:43) ~ "Sul",
        cod_uf %in% as.character(50:53) ~ "Centro-Oeste"
      )
    )

  if (anyNA(municipios$uf) || anyNA(municipios$regiao) ||
      any(municipios$pop_2025 <= 0)) {
    stop("Municípios sem UF, região ou população de 2025.")
  }

  # ----------------------------------------------------------
  message("2/6 — Escore de vulnerabilidade acumulada...")
  # ----------------------------------------------------------

  # sinal = +1: valor maior é condição melhor; -1: valor maior é pior
  orientacao <- tibble::tribble(
    ~estratificador,              ~sinal,
    "Renda",                       1,
    "Escolaridade",                1,
    "Privação de água",           -1,
    "Privação de esgotamento",    -1,
    "Privação de coleta de lixo", -1
  )

  indicadores <- etapa56$atribuicao_municipal |>
    transmute(codigo_ibge = as.character(codigo_ibge),
              estratificador, valor_2022) |>
    inner_join(orientacao, by = "estratificador") |>
    filter(codigo_ibge %in% municipios$codigo_ibge)

  # Tercil 3 = pior condição (ntile sobre o valor orientado para "pior")
  vulneravel <- indicadores |>
    group_by(estratificador) |>
    mutate(tercil_pior = dplyr::ntile(-sinal * valor_2022, 3)) |>
    ungroup() |>
    group_by(codigo_ibge) |>
    summarise(
      n_indicadores = sum(!is.na(tercil_pior)),
      escore = sum(tercil_pior == 3, na.rm = TRUE),
      .groups = "drop"
    )

  if (any(vulneravel$n_indicadores != 5) ||
      nrow(vulneravel) != nrow(municipios)) {
    stop("Há municípios sem os cinco indicadores.")
  }

  base <- municipios |>
    left_join(vulneravel, by = "codigo_ibge") |>
    mutate(
      tercil_inc = dplyr::ntile(taxa, 3),
      nivel_vuln = case_when(
        escore >= 3 ~ "alta",
        escore == 0 ~ "favoravel",
        TRUE ~ "intermediaria"
      ),
      tipo = case_when(
        nivel_vuln == "alta" & tercil_inc == 3 ~ "1. Duplo ônus: vulnerabilidade alta e incidência alta",
        nivel_vuln == "favoravel" & tercil_inc == 3 ~ "2. Condição favorável e incidência alta",
        nivel_vuln == "alta" & tercil_inc == 1 ~ "3. Vulnerabilidade alta e incidência baixa",
        nivel_vuln == "favoravel" & tercil_inc == 1 ~ "4. Condição favorável e incidência baixa",
        TRUE ~ "5. Demais combinações"
      )
    )

  total_casos <- sum(base$casos)
  total_pop <- sum(base$pop_2025)

  # ----------------------------------------------------------
  message("3/6 — Table 3: gradiente pela vulnerabilidade acumulada...")
  # ----------------------------------------------------------

  regioes_top <- base |>
    count(escore, regiao) |>
    group_by(escore) |>
    mutate(pct = 100 * n / sum(n)) |>
    arrange(desc(pct), .by_group = TRUE) |>
    slice_head(n = 2) |>
    summarise(regioes = paste0(regiao, " (", num(pct, 0), ")",
                               collapse = "; "),
              .groups = "drop")

  tabela3 <- base |>
    group_by(escore) |>
    summarise(
      municipios = n(),
      pop_2025 = sum(pop_2025),
      casos = sum(casos),
      pessoas_ano = sum(pessoas_ano),
      pct_inc_alta = 100 * mean(tercil_inc == 3),
      .groups = "drop"
    ) |>
    mutate(
      pct_pop = 100 * pop_2025 / total_pop,
      pct_casos = 100 * casos / total_casos,
      taxa = casos / pessoas_ano * 1e5
    ) |>
    left_join(regioes_top, by = "escore")

  # ----------------------------------------------------------
  message("4/6 — Table 4: tipologia e localização...")
  # ----------------------------------------------------------

  ufs_top <- base |>
    count(tipo, uf) |>
    arrange(tipo, desc(n)) |>
    group_by(tipo) |>
    slice_head(n = 5) |>
    summarise(ufs = paste0(uf, " (", n, ")", collapse = "; "),
              .groups = "drop")

  regioes_tipo <- base |>
    count(tipo, regiao) |>
    group_by(tipo) |>
    mutate(pct = 100 * n / sum(n)) |>
    arrange(desc(pct), .by_group = TRUE) |>
    slice_head(n = 2) |>
    summarise(regioes = paste0(regiao, " (", num(pct, 0), "%)",
                               collapse = "; "),
              .groups = "drop")

  tabela4 <- base |>
    group_by(tipo) |>
    summarise(
      municipios = n(),
      pop_2025 = sum(pop_2025),
      casos = sum(casos),
      pessoas_ano = sum(pessoas_ano),
      .groups = "drop"
    ) |>
    mutate(
      pop_milhoes = pop_2025 / 1e6,
      pct_casos = 100 * casos / total_casos,
      taxa = casos / pessoas_ano * 1e5
    ) |>
    left_join(ufs_top, by = "tipo") |>
    left_join(regioes_tipo, by = "tipo") |>
    arrange(tipo)

  # ----------------------------------------------------------
  message("5/6 — S4 e S5 Tables...")
  # ----------------------------------------------------------

  tabela_s4 <- base |>
    mutate(grupo_vuln = cut(escore, c(-1, 0, 2, 5),
                            labels = c("0", "1–2", "3–5"))) |>
    group_by(regiao, grupo_vuln) |>
    summarise(municipios = n(), casos = sum(casos),
              pessoas_ano = sum(pessoas_ano), .groups = "drop") |>
    mutate(taxa = casos / pessoas_ano * 1e5) |>
    group_by(regiao) |>
    mutate(razao_3a5_sobre_0 = taxa[grupo_vuln == "3–5"] /
             taxa[grupo_vuln == "0"]) |>
    ungroup()

  tabela_s5 <- base |>
    group_by(regiao, uf) |>
    summarise(
      municipios = n(),
      casos = sum(casos),
      pessoas_ano = sum(pessoas_ano),
      pct_vuln_alta = 100 * mean(nivel_vuln == "alta"),
      favoravel_inc_alta = sum(grepl("^2\\.", tipo)),
      duplo_onus = sum(grepl("^1\\.", tipo)),
      .groups = "drop"
    ) |>
    mutate(taxa = casos / pessoas_ano * 1e5) |>
    arrange(desc(taxa))

  # ----------------------------------------------------------
  message("6/6 — Salvando e exportando em Word...")
  # ----------------------------------------------------------

  dir.create(relatorios, recursive = TRUE, showWarnings = FALSE)
  dir.create(pasta_ms, recursive = TRUE, showWarnings = FALSE)

  notas <- c(
    "Brasil, 2022–2025; cenário A; regra atual; mesma base das etapas 56, 59 e 60.",
    "Escore de vulnerabilidade: nº de indicadores (renda, escolaridade, água,",
    "esgotamento, coleta de lixo) no tercil de pior condição (0 a 5).",
    "Vulnerabilidade alta: escore >= 3; condição favorável: escore 0.",
    "Tercis por número de municípios (ntile; empates distribuídos pela ordem).",
    "Incidência: média anual 2022–2025, taxa bruta (casos / pessoas-ano).",
    "População: estimativa de 2025.",
    "Arquivos das etapas anteriores não foram alterados."
  )

  resultado <- list(
    base_municipal = as.data.frame(base),
    tabela3 = as.data.frame(tabela3),
    tabela4 = as.data.frame(tabela4),
    tabela_s4 = as.data.frame(tabela_s4),
    tabela_s5 = as.data.frame(tabela_s5),
    notas = notas
  )

  destino <- file.path(pasta, "br_88_vulnerabilidade_tipologia.rds")
  saveRDS(resultado, destino, version = 2, compress = FALSE)

  if (!identical(resultado, readRDS(destino))) {
    stop("O arquivo salvo não corresponde ao resultado em memória.")
  }

  for (n in c("tabela3", "tabela4", "tabela_s4", "tabela_s5")) {
    write.csv2(resultado[[n]], file.path(relatorios, paste0("br_88_", n, ".csv")),
               row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }
  writeLines(notas, file.path(pasta, "br_88_notas_metodologicas.txt"))

  # Tabelas formatadas (mesmo estilo da etapa 87)
  estilo <- function(g, titulo, rodape) {
    g <- g |>
      tab_header(title = titulo) |>
      cols_align("center", columns = everything()) |>
      cols_align("left", columns = 1) |>
      tab_options(
        table.font.names = "Arial", table.font.size = px(11),
        heading.align = "left", heading.title.font.size = px(12),
        heading.title.font.weight = "bold",
        column_labels.font.weight = "bold",
        table.border.top.color = "black",
        table.border.bottom.color = "black",
        column_labels.border.bottom.color = "black",
        table_body.hlines.color = "white",
        table_body.border.bottom.color = "black",
        source_notes.font.size = px(9), data_row.padding = px(2)
      )
    for (r in rodape) g <- g |> tab_source_note(r)
    g
  }

  salvar <- function(g, nome) {
    gtsave(g, file.path(pasta_ms, paste0(nome, ".docx")))
    gtsave(g, file.path(pasta_ms, paste0(nome, ".html")))
  }

  t3 <- tabela3 |>
    transmute(
      `Nº de indicadores em vulnerabilidade alta` = as.character(escore),
      `Municípios` = num(municipios, 0),
      `População 2025 (%)` = num(pct_pop, 1),
      `Casos 2022–2025 (% do total)` = paste0(num(casos, 0), " (", num(pct_casos, 1), ")"),
      `Incidência média anual` = num(taxa, 1),
      `% no tercil de alta incidência` = num(pct_inc_alta, 1),
      `Regiões predominantes (%)` = regioes
    ) |>
    gt() |>
    estilo("Table 3. Incidência de dengue segundo o número de indicadores socioambientais em vulnerabilidade alta. Brasil, 2022–2025.",
           c("Vulnerabilidade alta: município no tercil de pior condição para renda, escolaridade, água, esgotamento ou coleta de lixo.",
             "Incidência média anual por 100 mil habitantes (taxas brutas)."))
  salvar(t3, "br_88_table3_vulnerabilidade_acumulada")

  t4 <- tabela4 |>
    transmute(
      `Tipo de município` = sub("^[0-9]\\. ", "", tipo),
      `Municípios` = num(municipios, 0),
      `População 2025 (milhões)` = num(pop_milhoes, 1),
      `% dos casos` = num(pct_casos, 1),
      `Incidência média anual` = num(taxa, 0),
      `UF com mais municípios` = ufs,
      `Regiões predominantes` = regioes
    ) |>
    gt() |>
    estilo("Table 4. Tipologia dos municípios segundo vulnerabilidade socioambiental acumulada e incidência de dengue. Brasil, 2022–2025.",
           c("Vulnerabilidade alta: >= 3 dos 5 indicadores no tercil de pior condição; condição favorável: nenhum.",
             "Incidência alta e baixa: tercis superior e inferior da incidência média anual de 2022–2025. Entre parênteses, nº de municípios por UF."))
  salvar(t4, "br_88_table4_tipologia")

  s4 <- tabela_s4 |>
    mutate(celula = paste0(num(taxa, 1), " (n = ", num(municipios, 0), ")")) |>
    select(regiao, grupo_vuln, celula, razao_3a5_sobre_0) |>
    tidyr::pivot_wider(names_from = grupo_vuln, values_from = celula) |>
    mutate(regiao = factor(regiao, c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste"))) |>
    arrange(regiao) |>
    transmute(`Região` = as.character(regiao),
              `0 indicadores` = `0`, `1–2 indicadores` = `1–2`,
              `3–5 indicadores` = `3–5`,
              `Razão 3–5 / 0` = num(razao_3a5_sobre_0, 2)) |>
    gt() |>
    estilo("S4 Table. Incidência média anual de dengue (por 100 mil hab.) segundo o número de indicadores em vulnerabilidade alta, por região. Brasil, 2022–2025.",
           "Taxas brutas.")
  salvar(s4, "br_88_S4_table_regioes")

  s5 <- tabela_s5 |>
    transmute(`UF` = uf, `Região` = regiao, `Municípios` = num(municipios, 0),
              `Incidência média anual` = num(taxa, 1),
              `% municípios com vulnerabilidade alta` = num(pct_vuln_alta, 1),
              `Municípios favoráveis com incidência alta` = num(favoravel_inc_alta, 0),
              `Municípios em duplo ônus` = num(duplo_onus, 0)) |>
    gt() |>
    estilo("S5 Table. Incidência, vulnerabilidade e tipologia dos municípios por unidade da federação, em ordem decrescente de incidência. Brasil, 2022–2025.",
           "Taxas brutas por 100 mil habitantes.")
  salvar(s5, "br_88_S5_table_ufs")

  cat("\nTABLE 3 — GRADIENTE PELA VULNERABILIDADE ACUMULADA\n")
  mostrar(tabela3 |> mutate(across(where(is.numeric) & !escore, ~ round(.x, 1))))

  cat("\nTABLE 4 — TIPOLOGIA DOS MUNICÍPIOS\n")
  mostrar(tabela4 |> select(tipo, municipios, pop_milhoes, pct_casos, taxa, ufs) |>
            mutate(across(where(is.double), ~ round(.x, 1))))

  cat("\nS4 TABLE — DENTRO DAS REGIÕES\n")
  mostrar(tabela_s4 |> mutate(across(where(is.double), ~ round(.x, 2))))

  message(
    "\nEtapa 88 concluída.",
    "\nTabelas (.docx e .html) em: ", pasta_ms,
    "\nCompare os números com o manuscrito: pequenas diferenças são esperadas,",
    "\npois aqui são usados exatamente os indicadores da etapa 56."
  )

  invisible(resultado)
}

resultados88 <- executar_etapa88()
