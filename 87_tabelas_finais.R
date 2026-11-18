# ============================================================
# 87 — Tabelas finais do manuscrito (formato de revista)
# Brasil, 2022–2025 | Cenário A | regra atual do numerador
#
# Tabela 1: casos e incidência por região e ano
# Tabela 2: incidência por grupo socioambiental (G1–G5),
#           diferença absoluta e razão de taxas G5 vs G1
# Tabela 3: SII, RII, CIX e MAD por estratificador e ano
# Tabela 4: mudança anual média do SII e do CIX
# Tabela 5: razões de taxas bruta e ajustada (etapa 86)
# Tabela S1 (suplementar): sensibilidade do SII e do CIX
#
# Saída: um .docx por tabela (para colar no manuscrito)
# e um .html de conferência. Números no padrão brasileiro
# (vírgula decimal; IC separado por ponto e vírgula).
#
# Grupos reorientados: G1 = condição mais desfavorável,
# G5 = mais favorável (mesma leitura das figuras).
# Não altera as bases anteriores.
# ============================================================

executar_etapa87 <- function() {
  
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
  pasta_saida <- "resultados/tabelas_manuscrito"
  
  arquivos <- c(
    etapa59 = file.path(pasta, "br_59_sensibilidade_municipios_sem_registros.rds"),
    etapa60 = file.path(pasta, "br_60_taxas_seis_estratificadores.rds"),
    etapa82 = file.path(pasta, "br_82_medidas_resumo_desigualdade.rds"),
    etapa86 = file.path(pasta, "br_86_associacao_estratificadores.rds")
  )
  
  if (any(!file.exists(arquivos))) {
    stop("Arquivos não encontrados:\n",
         paste(arquivos[!file.exists(arquivos)], collapse = "\n"))
  }
  
  dir.create(pasta_saida, recursive = TRUE, showWarnings = FALSE)
  
  # ----------------------------------------------------------
  # Formatação
  # ----------------------------------------------------------
  
  num <- function(x, d = 1) {
    ifelse(is.na(x), "",
           formatC(x, format = "f", digits = d,
                   big.mark = ".", decimal.mark = ","))
  }
  
  ic <- function(e, l, u, d = 1) {
    paste0(num(e, d), " (", num(l, d), "; ", num(u, d), ")")
  }
  
  pval <- function(p) {
    ifelse(p < 0.001, "<0,001", num(p, 3))
  }
  
  orientacao <- tibble::tribble(
    ~estratificador,              ~inverter, ~rotulo,
    "Renda",                      FALSE,     "Renda per capita",
    "Escolaridade",               FALSE,     "Escolaridade",
    "Privação de água",           TRUE,      "Privação de água",
    "Privação de esgotamento",    TRUE,      "Privação de esgotamento",
    "Privação de coleta de lixo", TRUE,      "Privação de coleta de lixo",
    "Densidade demográfica",      FALSE,     "Densidade demográfica"
  )
  
  ordem_rotulo <- orientacao$rotulo
  
  # Estilo comum: fonte Arial 10, só linhas horizontais
  # principais, título à esquerda, notas no rodapé.
  montar_gt <- function(df, titulo, notas, grupo = NULL, linha = NULL) {
    g <- gt::gt(df, groupname_col = grupo, rowname_col = linha) |>
      gt::tab_header(title = titulo) |>
      gt::cols_align(align = "center", columns = everything()) |>
      gt::tab_options(
        table.font.names = "Arial",
        table.font.size = gt::px(11),
        heading.align = "left",
        heading.title.font.size = gt::px(12),
        heading.title.font.weight = "bold",
        column_labels.font.weight = "bold",
        row_group.font.weight = "bold",
        row_group.background.color = "#f2f2f2",
        table.border.top.color = "black",
        table.border.bottom.color = "black",
        column_labels.border.bottom.color = "black",
        table_body.hlines.color = "white",
        table_body.border.bottom.color = "black",
        source_notes.font.size = gt::px(9),
        data_row.padding = gt::px(2)
      )
    if (!is.null(linha)) {
      g <- g |> gt::cols_align(align = "left", columns = gt::stub())
    }
    for (n in notas) {
      g <- g |> gt::tab_source_note(n)
    }
    g
  }
  
  salvar <- function(g, nome) {
    gt::gtsave(g, file.path(pasta_saida, paste0(nome, ".docx")))
    gt::gtsave(g, file.path(pasta_saida, paste0(nome, ".html")))
    message("   ", nome, " salva")
  }
  
  # ----------------------------------------------------------
  message("1/6 — Tabela 1: casos e incidência por região...")
  # ----------------------------------------------------------
  
  etapa59 <- readRDS(arquivos[["etapa59"]])
  
  base <- etapa59$base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    transmute(
      municipio = as.character(codigo_ibge),
      ano, populacao,
      casos = as.numeric(casos_fonte_sensibilidade_59),
      uf = as.integer(substr(municipio, 1, 2))
    ) |>
    mutate(regiao = case_when(
      uf %in% 11:17 ~ "Norte",
      uf %in% 21:29 ~ "Nordeste",
      uf %in% 31:35 ~ "Sudeste",
      uf %in% 41:43 ~ "Sul",
      uf %in% 50:53 ~ "Centro-Oeste"
    ))
  
  if (anyNA(base$regiao)) stop("Municípios sem região.")
  
  resumir <- function(d) {
    d |>
      summarise(municipios = n_distinct(municipio),
                casos = sum(casos), populacao = sum(populacao),
                .groups = "drop") |>
      mutate(taxa = casos / populacao * 1e5)
  }
  
  por_ano <- bind_rows(
    base |> group_by(regiao, ano) |> resumir(),
    base |> group_by(ano) |> resumir() |> mutate(regiao = "Brasil"),
    base |> group_by(regiao) |> resumir() |> mutate(ano = 0L),
    base |> resumir() |> mutate(regiao = "Brasil", ano = 0L)
  ) |>
    mutate(
      periodo = if_else(ano == 0L, "2022–2025", as.character(ano)),
      celula = paste0(num(casos, 0), " (", num(taxa, 1), ")")
    )
  
  n_mun <- por_ano |> filter(ano == 0L) |> select(regiao, municipios)
  
  tabela1 <- por_ano |>
    select(regiao, periodo, celula) |>
    tidyr::pivot_wider(names_from = periodo, values_from = celula) |>
    left_join(n_mun, by = "regiao") |>
    mutate(
      regiao = factor(regiao, levels = c("Norte", "Nordeste", "Sudeste",
                                         "Sul", "Centro-Oeste", "Brasil")),
      Municípios = num(municipios, 0)
    ) |>
    arrange(regiao) |>
    transmute(Região = as.character(regiao), Municípios,
              `2022`, `2023`, `2024`, `2025`, `2022–2025`)
  
  g1 <- montar_gt(
    tabela1,
    "Tabela 1. Casos notificados de dengue e incidência por 100 mil habitantes, por região. Brasil, 2022–2025.",
    c("Células: número de casos (incidência por 100 mil habitantes).",
      "2022–2025: casos somados e incidência média anual (casos / pessoas-ano).",
      "Notificações pela regra atual, por município de residência. Fonte: SINAN; população RIPSA/CGIAE/SVSA."),
    linha = "Região"
  ) |>
    gt::tab_style(gt::cell_text(weight = "bold"),
                  gt::cells_body(rows = Região == "Brasil")) |>
    gt::tab_style(gt::cell_text(weight = "bold"),
                  gt::cells_stub(rows = Região == "Brasil"))
  
  salvar(g1, "br_87_tabela1_regioes")
  
  # ----------------------------------------------------------
  message("2/6 — Tabela 2: incidência por grupo, DA e RT...")
  # ----------------------------------------------------------
  
  etapa60 <- readRDS(arquivos[["etapa60"]])
  
  grupos <- etapa60$taxas |>
    select(estratificador, ano, grupo_60, casos = registros_atual,
           populacao = populacao_total, taxa = taxa_atual_100mil) |>
    left_join(orientacao, by = "estratificador") |>
    mutate(grupo = if_else(inverter, 6L - as.integer(grupo_60),
                           as.integer(grupo_60)))
  
  if (nrow(grupos) != 120 || anyNA(grupos$grupo)) {
    stop("Etapa 60: esperadas 120 linhas com grupo.")
  }
  
  taxas_largas <- grupos |>
    transmute(rotulo, ano, grupo = paste0("G", grupo), taxa = num(taxa, 1)) |>
    tidyr::pivot_wider(names_from = grupo, values_from = taxa)
  
  contraste <- grupos |>
    filter(grupo %in% c(1L, 5L)) |>
    select(rotulo, ano, grupo, casos, populacao, taxa) |>
    tidyr::pivot_wider(names_from = grupo,
                       values_from = c(casos, populacao, taxa)) |>
    mutate(
      da = taxa_5 - taxa_1,
      da_ep = sqrt(casos_5 / populacao_5^2 + casos_1 / populacao_1^2) * 1e5,
      rt = taxa_5 / taxa_1,
      rt_ep = sqrt(1 / casos_5 + 1 / casos_1),
      `Diferença G5 − G1 (IC 95%)` = ic(da, da - 1.96 * da_ep,
                                        da + 1.96 * da_ep, 1),
      `Razão G5/G1 (IC 95%)` = ic(rt, exp(log(rt) - 1.96 * rt_ep),
                                  exp(log(rt) + 1.96 * rt_ep), 2)
    ) |>
    select(rotulo, ano, starts_with("Diferença"), starts_with("Razão"))
  
  tabela2 <- taxas_largas |>
    left_join(contraste, by = c("rotulo", "ano")) |>
    mutate(rotulo = factor(rotulo, levels = ordem_rotulo),
           Ano = as.character(ano)) |>
    arrange(rotulo, ano) |>
    mutate(rotulo = as.character(rotulo)) |>
    select(rotulo, Ano, G1, G2, G3, G4, G5,
           starts_with("Diferença"), starts_with("Razão"))
  
  g2 <- montar_gt(
    tabela2,
    "Tabela 2. Incidência de dengue por 100 mil habitantes segundo grupos de condição socioambiental dos municípios. Brasil, 2022–2025.",
    c("Grupos: quintis de municípios pelos indicadores do Censo 2022. G1 = condição mais desfavorável; G5 = mais favorável.",
      "Nas privações, G1 = maior privação. Densidade demográfica: G1 = menor densidade.",
      "Incidência do grupo = soma dos casos / soma da população. IC 95% pela aproximação de Poisson.",
      "Diferença por 100 mil habitantes. Valores positivos (diferença > 0; razão > 1): incidência maior no G5."),
    grupo = "rotulo", linha = "Ano"
  )
  
  salvar(g2, "br_87_tabela2_grupos")
  
  # ----------------------------------------------------------
  message("3/6 — Tabela 3: SII, RII, CIX e MAD...")
  # ----------------------------------------------------------
  
  etapa82 <- readRDS(arquivos[["etapa82"]])
  
  medidas <- etapa82$medidas |>
    left_join(orientacao |> select(estratificador, rotulo),
              by = "estratificador")
  
  tabela3 <- medidas |>
    filter(cenario == "S0") |>
    mutate(rotulo = factor(rotulo, levels = ordem_rotulo)) |>
    arrange(rotulo, ano) |>
    transmute(
      rotulo = as.character(rotulo),
      Ano = as.character(ano),
      `SII (IC 95%)` = ic(sii, sii_li, sii_ls, 1),
      `RII (IC 95%)` = ic(rii, rii_li, rii_ls, 2),
      `CIX × 100 (IC 95%)` = ic(cix_x100, cix_li_x100, cix_ls_x100, 1),
      `MAD ponderada` = num(mad_ponderada, 1),
      `MAD não ponderada` = num(mad_nao_ponderada, 1)
    )
  
  g3 <- montar_gt(
    tabela3,
    "Tabela 3. Medidas-resumo de desigualdade na incidência de dengue segundo indicadores socioambientais dos municípios. Brasil, 2022–2025.",
    c("SII: índice angular de desigualdade (diferença absoluta entre os extremos da escala social, por 100 mil hab.); regressão linear ponderada pela população.",
      "RII: índice relativo de desigualdade (modelo log-linear de Poisson). CIX: índice de concentração.",
      "Escala social de 0 (condição mais desfavorável) a 1 (mais favorável), ponderada pela população. Valores positivos: incidência maior/concentrada nos municípios em condição favorável.",
      "MAD: diferença média absoluta entre os cinco grupos e a taxa nacional (por 100 mil hab.).",
      "IC 95% por bootstrap de municípios (500 réplicas)."),
    grupo = "rotulo", linha = "Ano"
  )
  
  salvar(g3, "br_87_tabela3_medidas_resumo")
  
  # ----------------------------------------------------------
  message("4/6 — Tabela 4: mudança anual média...")
  # ----------------------------------------------------------
  
  tabela4 <- etapa82$mudanca_anual |>
    filter(cenario == "S0") |>
    left_join(orientacao |> select(estratificador, rotulo),
              by = "estratificador") |>
    mutate(medida = if_else(grepl("^SII", medida), "SII", "CIX"),
           d = if_else(medida == "SII", 1, 2),
           valor = ic(mudanca_anual, li, ls, 1),
           p = pval(p_valor)) |>
    select(rotulo, medida, valor, p) |>
    tidyr::pivot_wider(names_from = medida, values_from = c(valor, p)) |>
    mutate(rotulo = factor(rotulo, levels = ordem_rotulo)) |>
    arrange(rotulo) |>
    transmute(
      Estratificador = as.character(rotulo),
      `SII: mudança anual (IC 95%)` = valor_SII,
      `SII: p` = p_SII,
      `CIX × 100: mudança anual (IC 95%)` = valor_CIX,
      `CIX × 100: p` = p_CIX
    )
  
  g4 <- montar_gt(
    tabela4,
    "Tabela 4. Mudança anual média do índice angular (SII) e do índice de concentração (CIX) de desigualdade na incidência de dengue. Brasil, 2022–2025.",
    c("Mudança anual média estimada por regressão linear ponderada pelo inverso da variância das estimativas anuais.",
      "SII em casos por 100 mil hab. por ano; CIX × 100 por ano. Com quatro anos, as tendências são descritivas."),
    linha = "Estratificador"
  )
  
  salvar(g4, "br_87_tabela4_mudanca_anual")
  
  # ----------------------------------------------------------
  message("5/6 — Tabela 5: associação (etapa 86)...")
  # ----------------------------------------------------------
  
  etapa86 <- readRDS(arquivos[["etapa86"]])
  co <- etapa86$coeficientes
  
  por_grupo <- co |>
    filter(modelo != "tendencia") |>
    mutate(Grupo = sub("^grupo", "", termo),
           valor = ic(rt, li, ls, 2)) |>
    select(rotulo, Grupo, modelo, valor) |>
    tidyr::pivot_wider(names_from = modelo, values_from = valor)
  
  referencia <- orientacao |>
    transmute(rotulo, Grupo = "G1", bruto = "1,00 (referência)",
              ajustado = "1,00 (referência)")
  
  tendencia <- co |>
    filter(modelo == "tendencia") |>
    transmute(rotulo, tend = ic(rt, li, ls, 2), p_tend = pval(p))
  
  tabela5 <- bind_rows(referencia, por_grupo) |>
    left_join(tendencia, by = "rotulo") |>
    mutate(rotulo = factor(rotulo, levels = ordem_rotulo),
           Grupo = factor(Grupo, levels = paste0("G", 1:5))) |>
    arrange(rotulo, Grupo) |>
    group_by(rotulo) |>
    mutate(across(c(tend, p_tend), ~ if_else(row_number() == 1, .x, ""))) |>
    ungroup() |>
    transmute(
      rotulo = as.character(rotulo),
      Grupo = as.character(Grupo),
      `RT bruta (IC 95%)` = bruto,
      `RT ajustada (IC 95%)` = ajustado,
      `RT por grupo, tendência (IC 95%)` = tend,
      `p de tendência` = p_tend
    )
  
  g5 <- montar_gt(
    tabela5,
    "Tabela 5. Razões de taxas (RT) de incidência de dengue segundo grupos de condição socioambiental dos municípios. Brasil, 2022–2025.",
    c("Modelos binomiais negativos com offset do logaritmo da população e intercepto aleatório por município (painel município-ano, n = 22.280).",
      "Bruto: ajustado por ano. Ajustado: região, ano e interação região × ano; dispersão variando por ano e região.",
      "Tendência: grupo como escore ordinal (1–5) no modelo ajustado; RT para cada grupo acima.",
      "G1 = condição mais desfavorável (referência); G5 = mais favorável. Nas privações, G1 = maior privação; densidade: G1 = menor densidade."),
    grupo = "rotulo", linha = "Grupo"
  )
  
  salvar(g5, "br_87_tabela5_associacao")
  
  # ----------------------------------------------------------
  message("6/6 — Tabela S1: sensibilidade...")
  # ----------------------------------------------------------
  
  tabela_s1 <- medidas |>
    select(rotulo, ano, cenario, sii, cix_x100) |>
    mutate(sii = num(sii, 1), cix_x100 = num(cix_x100, 1)) |>
    tidyr::pivot_wider(names_from = cenario,
                       values_from = c(sii, cix_x100)) |>
    mutate(rotulo = factor(rotulo, levels = ordem_rotulo)) |>
    arrange(rotulo, ano) |>
    transmute(
      rotulo = as.character(rotulo),
      Ano = as.character(ano),
      `SII S0` = sii_S0, `SII S1` = sii_S1, `SII S2` = sii_S2,
      `CIX S0` = cix_x100_S0, `CIX S1` = cix_x100_S1, `CIX S2` = cix_x100_S2
    )
  
  gs1 <- montar_gt(
    tabela_s1,
    "Tabela S1. Análise de sensibilidade do índice angular (SII) e do índice de concentração (CIX × 100). Brasil, 2022–2025.",
    c("S0: regra atual do numerador, todos os municípios (análise principal).",
      "S1: apenas casos com classificação final 10–12 (dengue, dengue com sinais de alarme e dengue grave).",
      "S2: regra atual, excluindo municípios do Espírito Santo, do DF com cobertura parcial e de MT sinalizados.",
      "SII por 100 mil habitantes."),
    grupo = "rotulo", linha = "Ano"
  ) |>
    gt::tab_spanner(label = "SII", columns = starts_with("SII")) |>
    gt::tab_spanner(label = "CIX × 100", columns = starts_with("CIX")) |>
    gt::cols_label(`SII S0` = "S0", `SII S1` = "S1", `SII S2` = "S2",
                   `CIX S0` = "S0", `CIX S1` = "S1", `CIX S2` = "S2")
  
  salvar(gs1, "br_87_tabela_S1_sensibilidade")
  
  message(
    "\nEtapa 87 concluída.",
    "\nTabelas (.docx e .html) em: ", pasta_saida,
    "\nPara abrir a pasta: shell.exec(normalizePath('", pasta_saida, "'))"
  )
  
  invisible(list(tabela1 = tabela1, tabela2 = tabela2, tabela3 = tabela3,
                 tabela4 = tabela4, tabela5 = tabela5, tabela_s1 = tabela_s1))
}

resultados87 <- executar_etapa87()