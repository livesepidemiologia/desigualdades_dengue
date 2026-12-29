# ============================================================
# 116. Figura 1: incidência de dengue por município, série completa
#
# Três mapas, um por período do artigo: 2014-2019, 2020-2021 e
# 2022-2025. Casos somados / pessoas-ano somadas, por 100 mil
# habitantes ao ano, com suavização bayesiana empírica local (município
# e vizinhos por contiguidade), igual à da etapa 108.
# Lê a base da etapa 106. Não ajusta modelos.
# Salva PNG e TIFF (300 dpi, LZW) e uma tabela com a proporção de
# municípios em cada classe, por região.
# ============================================================

executar_etapa116 <- function() {
  suppressPackageStartupMessages({ library(dplyr); library(ggplot2); library(patchwork) })
  fonte <- if (.Platform$OS.type == "windows") "Arial" else "Liberation Sans"
  malhas <- "dados_brutos/malhas"; mapas <- "resultados/mapas"; tab <- "resultados/tabelas"
  dir.create(mapas, showWarnings = FALSE, recursive = TRUE)

  message("1. Taxas suavizadas por período...")
  viz <- readRDS(file.path(malhas, "vizinhos_rainha_municipios_2022.rds"))
  base <- readRDS("dados_tratados/serie_longa/br_106_analise_final.rds")$painel |>
    group_by(codigo_ibge, regiao, periodo) |>
    summarise(casos = sum(casos), pop = sum(populacao), .groups = "drop")
  # Bayes empírico local: média e variância no conjunto {município + vizinhos}
  bayes_local <- function(casos, pop, nb) {
    r <- casos / pop
    vapply(seq_along(r), function(i) {
      j <- c(i, nb[[i]][nb[[i]] > 0])
      m <- sum(casos[j]) / sum(pop[j])
      s2 <- max(sum(pop[j] * (r[j] - m)^2) / sum(pop[j]) - m / mean(pop[j]), 0)
      peso <- if (s2 + m / pop[i] > 0) s2 / (s2 + m / pop[i]) else 1
      (m + peso * (r[i] - m)) * 1e5
    }, numeric(1))
  }
  rotulos <- c("< 100", "100 a 299", "300 a 999", "1.000 a 2.999", "≥ 3.000")
  cores <- setNames(c("#ffffb2", "#fecc5c", "#fd8d3c", "#f03b20", "#bd0026"), rotulos)
  titulos <- c(P1 = "A. 2014 a 2019", P2 = "B. 2020 e 2021", P3 = "C. 2022 a 2025")
  taxas <- bind_rows(lapply(names(titulos), function(p) {
    d <- filter(base, periodo == p)
    d <- d[match(viz$chave, d$codigo_ibge), ]
    stopifnot(nrow(d) == 5570, !anyNA(d$pop))
    d$taxa <- bayes_local(d$casos, d$pop, viz$nb)
    d
  })) |>
    mutate(classe = cut(taxa, c(-Inf, 100, 300, 1000, 3000, Inf), labels = rotulos, right = FALSE))

  resumo <- function(d) d |> group_by(regiao, periodo) |>
    summarise(municipios = n(), n_300 = sum(taxa >= 300), pct_300 = 100 * mean(taxa >= 300),
              pct_1000 = 100 * mean(taxa >= 1000), .groups = "drop")
  tabela <- bind_rows(resumo(taxas), resumo(mutate(taxas, regiao = "Brasil")))
  utils::write.csv2(tabela, file.path(tab, "br_116_mapas_periodo.csv"),
                    row.names = FALSE, fileEncoding = "UTF-8")
  print(as.data.frame(tabela), row.names = FALSE, digits = 3)

  message("2. Mapas...")
  crs_br <- 5880  # SIRGAS 2000 / Brazil Polyconic
  mun <- readRDS(file.path(malhas, "geobr_municipios_2022.rds"))
  mun$chave <- sprintf("%.0f", as.numeric(mun$code_muni))
  if (!all(viz$chave %in% mun$chave)) mun$chave <- substr(mun$chave, 1, nchar(viz$chave[1]))
  stopifnot(all(viz$chave %in% mun$chave))
  mun <- sf::st_simplify(sf::st_transform(mun, crs_br), preserveTopology = TRUE, dTolerance = 1000)
  ufs <- readRDS(file.path(malhas, "geobr_ufs_2020.rds")) |> sf::st_transform(crs_br) |>
    sf::st_simplify(preserveTopology = TRUE, dTolerance = 1000)
  cx <- sf::st_bbox(c(xmin = -74.2, xmax = -34.6, ymin = -33.9, ymax = 5.4), crs = sf::st_crs(4674)) |>
    sf::st_as_sfc() |> sf::st_transform(crs_br) |> sf::st_bbox()
  desenhar <- function(p) {
    d <- inner_join(mun, filter(taxas, periodo == p), by = c("chave" = "codigo_ibge"))
    g <- ggplot() + geom_sf(data = d, aes(fill = classe), color = NA, show.legend = TRUE) +
      geom_sf(data = ufs, fill = NA, color = "grey25", linewidth = 0.2) +
      scale_fill_manual(values = cores, drop = FALSE,
                        name = "Incidência anual por\n100 mil hab.\n(Bayes empírico local)") +
      coord_sf(xlim = cx[c("xmin", "xmax")], ylim = cx[c("ymin", "ymax")], expand = FALSE, datum = NA) +
      labs(title = titulos[[p]]) + theme_void(base_size = 9, base_family = fonte) +
      theme(plot.title = element_text(face = "bold", size = 10, hjust = 0, margin = margin(b = 2)),
            legend.title = element_text(size = 8), legend.text = element_text(size = 8),
            plot.margin = margin(2, 4, 2, 2))
    if (p == "P1") {
      # Escala de 500 km (projeção em metros)
      x0 <- cx[["xmin"]] + 1.5e5; y0 <- cx[["ymin"]] + 2.5e5
      g <- g + annotate("rect", xmin = x0 + c(0, 2.5e5), xmax = x0 + c(2.5e5, 5e5), ymin = y0,
                        ymax = y0 + 6e4, fill = c("black", "white"), color = "black", linewidth = 0.2) +
        annotate("text", x = x0 + 2.5e5, y = y0 + 1.1e5, label = "500 km", vjust = 0,
                 size = 8 / .pt, family = fonte)
    }
    g
  }
  fig <- wrap_plots(lapply(names(titulos), desenhar), nrow = 1) + plot_layout(guides = "collect")
  arq <- file.path(mapas, "br_116_figura_mapas_periodo")
  ggsave(paste0(arq, ".png"), fig, width = 19, height = 6.2, units = "cm", dpi = 300, bg = "white",
         device = ragg::agg_png)
  ggsave(paste0(arq, ".tif"), fig, width = 19, height = 6.2, units = "cm", dpi = 300, bg = "white",
         device = ragg::agg_tiff, compression = "lzw")
  message("Figura 1 salva em ", mapas)
  invisible(tabela)
}
executar_etapa116()
