# ============================================================
# 107. Figura das desigualdades, 2014-2025 (usa a etapa 106)
# Linha A: SII com IC 95%. Linha B: CIX x 100 (ponto e IC 95%) sobre
# as parcelas entre regiões e dentro das regiões (barras empilhadas).
# Salva PNG e TIFF (300 dpi, LZW) em resultados/figuras.
# ============================================================
executar_etapa107 <- function(arquivo = "dados_tratados/serie_longa/br_106_analise_final.rds",
                              pasta = "resultados/figuras", tiff = TRUE) {
  suppressPackageStartupMessages({ library(dplyr); library(ggplot2); library(patchwork) })
  fonte <- if (.Platform$OS.type == "windows") "Arial" else "Liberation Sans"
  dir.create(pasta, showWarnings = FALSE, recursive = TRUE)
  ordem <- c("Renda", "Escolaridade", "Privação de água", "Privação de esgotamento",
             "Privação de coleta de lixo")
  rot <- c("Renda", "Escolaridade", "Água", "Esgotamento", "Coleta de lixo")
  med <- readRDS(arquivo)$medidas |>
    filter(cenario == "S0") |>
    mutate(painel = factor(estratificador, ordem, rot))
  sii <- med |> filter(medida == "SII") |> mutate(across(c(valor, li, ls), ~ .x / 1000))
  cix <- med |> filter(medida == "CIX")
  comp <- med |> filter(medida %in% c("entre", "dentro")) |>
    mutate(parcela = factor(medida, c("entre", "dentro"),
                            c("Entre regiões", "Dentro das regiões")))
  tema <- theme_classic(base_size = 9, base_family = fonte) +
    theme(strip.background = element_blank(), strip.text = element_text(size = 9),
          axis.text = element_text(size = 8, colour = "black"),
          axis.title = element_text(size = 8.5),
          axis.line = element_line(linewidth = 0.3), axis.ticks = element_line(linewidth = 0.3),
          panel.grid.major.y = element_line(colour = "grey92", linewidth = 0.3),
          panel.spacing.x = unit(7, "pt"),
          legend.position = "bottom", legend.title = element_blank(),
          legend.text = element_text(size = 8.5), legend.key.size = unit(9, "pt"),
          legend.margin = margin(0, 0, 0, 0),
          plot.tag = element_text(face = "bold", size = 11))
  eixo_x <- scale_x_continuous(breaks = c(2014, 2018, 2022),
                               expand = expansion(add = 0.7))
  a <- ggplot(sii, aes(ano, valor)) +
    geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
    geom_linerange(aes(ymin = li, ymax = ls), linewidth = 0.45, colour = "#1F3B57") +
    geom_point(size = 1.3, colour = "#1F3B57") +
    facet_wrap(~ painel, nrow = 1) + eixo_x +
    scale_y_continuous(breaks = 0:6, labels = function(x) x) +
    labs(x = NULL, y = "SII (mil casos por 100 mil hab.)", tag = "A") + tema
  b <- ggplot() +
    geom_col(data = comp, aes(ano, valor, fill = parcela), width = 0.8) +
    geom_hline(yintercept = 0, linewidth = 0.3, colour = "grey40") +
    geom_linerange(data = cix, aes(ano, ymin = li, ymax = ls), linewidth = 0.4) +
    geom_point(data = cix, aes(ano, valor, shape = "CIX total (IC 95%)"), size = 1.4,
               fill = "white", stroke = 0.6) +
    scale_shape_manual(values = c("CIX total (IC 95%)" = 21)) +
    scale_fill_manual(values = c("Entre regiões" = "#5B8DB8", "Dentro das regiões" = "#F0B35A")) +
    facet_wrap(~ painel, nrow = 1) + eixo_x +
    scale_y_continuous(breaks = seq(-30, 40, 10)) +
    labs(x = "Ano", y = "CIX x 100", tag = "B") + tema +
    theme(strip.text = element_blank()) +
    guides(fill = guide_legend(order = 1), shape = guide_legend(order = 2))
  g <- a / b + plot_layout(heights = c(1, 1.25))
  ggsave(file.path(pasta, "fig_desigualdades_2014_2025.png"), g, width = 7.4, height = 5.4,
         dpi = 300, bg = "white", device = ragg::agg_png)
  if (tiff) ggsave(file.path(pasta, "fig_desigualdades_2014_2025.tiff"), g, width = 7.4,
                   height = 5.4, dpi = 300, bg = "white", compression = "lzw")
  message("Figura salva em ", pasta)
  invisible(NULL)
}
if (!isTRUE(getOption("etapa107_nao_executar"))) executar_etapa107()
