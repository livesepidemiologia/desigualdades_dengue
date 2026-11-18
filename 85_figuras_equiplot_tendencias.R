# ============================================================
# 85 — Figuras 3 e 4
# Brasil, 2022–2025 | Cenário A | regra atual do numerador
#
# Figura 3: equiplots nacionais, painéis A–F (um por
#           estratificador), quatro anos em cada painel.
#           Fonte: etapa 60 (taxas por grupo municipal).
# Figura 4: medidas-resumo ao longo do tempo
#           A. SII (por 100 mil)  B. CIX x 100, com IC 95%.
#           Fonte: etapa 82, cenário principal S0.
#
# Grupos reorientados para a mesma leitura dos mapas:
# G1 = condição mais desfavorável; G5 = mais favorável.
# Nas privações, G1 = maior privação.
#
# VERSÃO 2: exporta também TIFF (PLOS ONE, 300 dpi, LZW).
#
# Não altera as bases anteriores.
# ============================================================

executar_etapa85 <- function() {

  pacotes <- c("dplyr", "tidyr", "tibble", "ggplot2", "patchwork",
               "scales")

  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]

  if (length(faltantes) > 0) {
    stop("Instale os pacotes: ", paste(faltantes, collapse = ", "),
         call. = FALSE)
  }

  suppressPackageStartupMessages({
    library(dplyr)
    library(ggplot2)
    library(patchwork)
  })

  pasta <- "dados_tratados/integracao_nacional"
  pasta_graficos <- "resultados/graficos"

  arquivos <- c(
    etapa60 = file.path(pasta, "br_60_taxas_seis_estratificadores.rds"),
    etapa82 = file.path(pasta, "br_82_medidas_resumo_desigualdade.rds")
  )

  if (any(!file.exists(arquivos))) {
    stop("Arquivos não encontrados:\n",
         paste(arquivos[!file.exists(arquivos)], collapse = "\n"))
  }

  # ----------------------------------------------------------
  message("1/4 — Lendo as etapas 60 e 82...")
  # ----------------------------------------------------------

  etapa60 <- readRDS(arquivos[["etapa60"]])
  etapa82 <- readRDS(arquivos[["etapa82"]])

  orientacao <- tibble::tribble(
    ~estratificador,              ~inverter, ~painel, ~rotulo,
    "Renda",                      FALSE,     "A",     "Renda per capita",
    "Escolaridade",               FALSE,     "B",     "Escolaridade",
    "Privação de água",           TRUE,      "C",     "Privação de água",
    "Privação de esgotamento",    TRUE,      "D",     "Privação de esgotamento",
    "Privação de coleta de lixo", TRUE,      "E",     "Privação de coleta de lixo",
    "Densidade demográfica",      FALSE,     "F",     "Densidade demográfica"
  )

  # Tema comum às figuras
  tema <- theme_minimal(base_size = 9) +
    theme(
      plot.title = element_text(face = "bold", size = 9.5, hjust = 0),
      panel.grid.minor = element_blank(),
      panel.grid.major.y = element_blank(),
      axis.title = element_text(size = 8),
      legend.title = element_text(size = 8),
      legend.text = element_text(size = 7.5),
      legend.position = "bottom"
    )

  # ----------------------------------------------------------
  message("2/4 — Figura 3: equiplots...")
  # ----------------------------------------------------------

  equi <- etapa60$taxas |>
    select(estratificador, ano, grupo_60, taxa = taxa_atual_100mil) |>
    left_join(orientacao, by = "estratificador") |>
    mutate(
      grupo = if_else(inverter, 6L - as.integer(grupo_60),
                      as.integer(grupo_60)),
      grupo = factor(paste0("G", grupo), levels = paste0("G", 1:5)),
      ano = factor(ano, levels = 2025:2022)
    )

  if (nrow(equi) != 120 || anyNA(equi$grupo)) {
    stop("Esperadas 120 linhas (6 x 4 x 5) sem grupos ausentes.")
  }

  # Viridis: perceptualmente uniforme, seguro para daltonismo e
  # legível em P&B (Crameri et al., 2020). G1 (mais desfavorável)
  # = violeta-escuro; G5 (mais favorável) = amarelo.
  cores_grupo <- c(G1 = "#440154", G2 = "#3B528B", G3 = "#21918C",
                   G4 = "#5EC962", G5 = "#FDE725")

  rotulos_grupo <- c(
    G1 = "G1 (mais desfavorável)", G2 = "G2", G3 = "G3", G4 = "G4",
    G5 = "G5 (mais favorável)"
  )

  limites_x <- range(equi$taxa) * c(0.8, 1.25)

  fazer_equiplot <- function(e) {
    info <- orientacao[orientacao$estratificador == e, ]
    d <- equi |> filter(estratificador == e)
    faixa <- d |>
      group_by(ano) |>
      summarise(minimo = min(taxa), maximo = max(taxa), .groups = "drop")

    ggplot() +
      geom_segment(data = faixa,
                   aes(x = minimo, xend = maximo, y = ano, yend = ano),
                   color = "grey60", linewidth = 0.6) +
      geom_point(data = d, aes(x = taxa, y = ano, fill = grupo),
                 shape = 21, size = 2.6, color = "grey15", stroke = 0.35) +
      scale_fill_manual(values = cores_grupo, labels = rotulos_grupo,
                        name = NULL, drop = FALSE) +
      scale_x_log10(limits = limites_x,
                    breaks = c(100, 300, 1000, 3000, 10000),
                    labels = scales::label_number(big.mark = ".",
                                                  decimal.mark = ",")) +
      labs(title = paste0(info$painel, ". ", info$rotulo),
           x = "Incidência por 100 mil hab. (escala log)", y = NULL) +
      tema
  }

  equiplots <- lapply(orientacao$estratificador, fazer_equiplot)

  figura3 <- wrap_plots(equiplots, ncol = 2) +
    plot_layout(guides = "collect", axis_titles = "collect") +
    plot_annotation(
      caption = paste(
        "Grupos: quintis de municípios definidos pelos indicadores de 2022.",
        "Nas privações, G1 = maior privação. Densidade: G1 = menor densidade.",
        "Taxa = soma dos casos / soma da população do grupo. Fonte: SINAN; RIPSA/CGIAE/SVSA; IBGE.",
        sep = "\n"
      ),
      theme = theme(plot.caption = element_text(size = 7, hjust = 0))
    ) &
    theme(legend.position = "bottom")

  # ----------------------------------------------------------
  message("3/4 — Figura 4: SII e CIX ao longo do tempo...")
  # ----------------------------------------------------------

  medidas <- etapa82$medidas |>
    filter(cenario == "S0") |>
    left_join(orientacao |> select(estratificador, rotulo, painel),
              by = "estratificador") |>
    mutate(rotulo = factor(rotulo, levels = orientacao$rotulo))

  # Okabe-Ito: seguro para daltonismo
  cores_estrat <- c(
    "Renda per capita" = "#E69F00",
    "Escolaridade" = "#56B4E9",
    "Privação de água" = "#009E73",
    "Privação de esgotamento" = "#0072B2",
    "Privação de coleta de lixo" = "#D55E00",
    "Densidade demográfica" = "#999999"
  )

  posicao <- position_dodge(width = 0.55)

  painel_tempo <- function(y, li, ls, titulo, eixo_y) {
    ggplot(medidas, aes(x = factor(ano), y = .data[[y]],
                        color = rotulo, group = rotulo)) +
      geom_hline(yintercept = 0, linetype = "dashed", color = "grey40",
                 linewidth = 0.4) +
      geom_errorbar(aes(ymin = .data[[li]], ymax = .data[[ls]]),
                    width = 0, linewidth = 0.5, position = posicao) +
      geom_line(position = posicao, linewidth = 0.5, alpha = 0.7) +
      geom_point(position = posicao, size = 1.8) +
      scale_color_manual(values = cores_estrat, name = NULL) +
      scale_y_continuous(labels = scales::label_number(big.mark = ".",
                                                       decimal.mark = ",")) +
      labs(title = titulo, x = NULL, y = eixo_y) +
      tema +
      theme(panel.grid.major.x = element_blank(),
            panel.grid.major.y = element_line(color = "grey92"))
  }

  figura4 <- (
    painel_tempo("sii", "sii_li", "sii_ls",
                 "A. Índice angular de desigualdade (SII)",
                 "SII (por 100 mil hab.)") |
      painel_tempo("cix_x100", "cix_li_x100", "cix_ls_x100",
                   "B. Índice de concentração (CIX)",
                   "CIX x 100")
  ) +
    plot_layout(guides = "collect") +
    plot_annotation(
      caption = paste(
        "Valores positivos: incidência maior/concentrada nos municípios em condição mais favorável.",
        "IC 95% por bootstrap de municípios (500 réplicas). Ranking ponderado pela população.",
        sep = "\n"
      ),
      theme = theme(plot.caption = element_text(size = 7, hjust = 0))
    ) &
    theme(legend.position = "bottom")

  # ----------------------------------------------------------
  message("4/4 — Salvando...")
  # ----------------------------------------------------------

  dir.create(pasta_graficos, recursive = TRUE, showWarnings = FALSE)

  ggsave(file.path(pasta_graficos, "br_85_figura3_equiplots.png"),
         figura3, width = 18, height = 20, units = "cm", dpi = 300,
         bg = "white")
  ggsave(file.path(pasta_graficos, "br_85_figura3_equiplots.pdf"),
         figura3, width = 18, height = 20, units = "cm")
  ggsave(file.path(pasta_graficos, "br_85_figura4_sii_cix.png"),
         figura4, width = 20, height = 11, units = "cm", dpi = 300,
         bg = "white")
  ggsave(file.path(pasta_graficos, "br_85_figura4_sii_cix.pdf"),
         figura4, width = 20, height = 11, units = "cm")

  # TIFF para a PLOS ONE: 300 dpi, LZW, no máximo 19 x 22,2 cm
  # (limite da revista: 2250 x 2625 px). Mantém a proporção.
  salvar_tiff <- function(arquivo, fig, w, h) {
    w2 <- min(w, 19); h2 <- h * w2 / w
    if (h2 > 22.2) { h2 <- 22.2; w2 <- w * h2 / h }
    ggsave(arquivo, fig, width = w2, height = h2, units = "cm",
           dpi = 300, device = "tiff", compression = "lzw", bg = "white")
  }
  salvar_tiff(file.path(pasta_graficos, "br_85_figura3_equiplots.tif"),
              figura3, 18, 20)
  salvar_tiff(file.path(pasta_graficos, "br_85_figura4_sii_cix.tif"),
              figura4, 20, 11)

  message(
    "\nEtapa 85 concluída.",
    "\nFiguras salvas em: ", pasta_graficos, " (PNG, PDF e TIFF)",
    "\nNa PLOS: equiplots = Fig 2; SII e CIX = Fig 3.",
    "\nPara abrir:",
    "\n  shell.exec(normalizePath('", pasta_graficos,
    "/br_85_figura3_equiplots.png'))",
    "\n  shell.exec(normalizePath('", pasta_graficos,
    "/br_85_figura4_sii_cix.png'))"
  )

  invisible(list(equiplot = equi, medidas = medidas))
}

resultados85 <- executar_etapa85()
