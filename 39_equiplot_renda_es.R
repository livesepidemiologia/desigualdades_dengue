# ============================================================
# 39 — Equiplot de renda: Espírito Santo, 2022–2024
# Usa as taxas já calculadas na etapa 38.
# ============================================================

library(tidyverse)

executar_etapa39 <- function() {
  
  arquivo <- paste0(
    "dados_tratados/dengue_es/",
    "es_38_taxas_quintis_cenarios.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop("Execute primeiro a etapa 38.")
  }
  
  pasta_graficos <- "resultados/graficos"
  pasta_tabelas <- "resultados/tabelas"
  
  dir.create(
    pasta_graficos,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  dir.create(
    pasta_tabelas,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  message("1/3 — Lendo e conferindo as taxas...")
  
  taxas <- as_tibble(readRDS(arquivo))
  
  campos <- c(
    "ano", "cenario", "quintil",
    "municipios_incluidos", "casos_grupo",
    "populacao_grupo", "taxa_100mil"
  )
  
  stopifnot(
    all(campos %in% names(taxas)),
    nrow(taxas) == 45L,
    !anyDuplicated(taxas[c("ano", "cenario", "quintil")]),
    setequal(taxas$ano, 2022:2024),
    setequal(taxas$cenario, c("A", "B", "C")),
    setequal(taxas$quintil, 1:5),
    all(is.finite(taxas$taxa_100mil)),
    all(taxas$taxa_100mil >= 0),
    all(taxas$populacao_grupo > 0)
  )
  
  conferencia <- taxas |>
    count(ano, cenario, name = "quintis")
  
  stopifnot(all(conferencia$quintis == 5L))
  
  rotulos_cenarios <- c(
    A = "A — Ano do diagnóstico",
    B = "B — Ano da notificação",
    C = "C — Diagnóstico; sem intervalos >365 dias"
  )
  
  rotulos_quintis <- c(
    "Q1 — Menor renda",
    "Q2",
    "Q3",
    "Q4",
    "Q5 — Maior renda"
  )
  
  dados_plot <- taxas |>
    mutate(
      ano_plot = factor(
        ano,
        levels = c(2024, 2023, 2022)
      ),
      cenario_plot = factor(
        cenario,
        levels = c("A", "B", "C"),
        labels = unname(rotulos_cenarios)
      ),
      quintil_plot = factor(
        quintil,
        levels = 1:5,
        labels = rotulos_quintis
      )
    )
  
  # A linha cinza representa a amplitude entre os cinco
  # quintis. Não representa intervalo de confiança.
  segmentos <- dados_plot |>
    group_by(cenario_plot, ano_plot) |>
    summarise(
      menor_taxa = min(taxa_100mil),
      maior_taxa = max(taxa_100mil),
      .groups = "drop"
    )
  
  message("2/3 — Construindo o equiplot...")
  
  cores <- c(
    "Q1 — Menor renda" = "#D55E00",
    "Q2" = "#E69F00",
    "Q3" = "#009E73",
    "Q4" = "#0072B2",
    "Q5 — Maior renda" = "#CC79A7"
  )
  
  formas <- c(
    "Q1 — Menor renda" = 16,
    "Q2" = 17,
    "Q3" = 15,
    "Q4" = 18,
    "Q5 — Maior renda" = 8
  )
  
  grafico <- ggplot() +
    geom_segment(
      data = segmentos,
      aes(
        x = menor_taxa,
        xend = maior_taxa,
        y = ano_plot,
        yend = ano_plot
      ),
      colour = "grey65",
      linewidth = 0.8
    ) +
    geom_point(
      data = dados_plot,
      aes(
        x = taxa_100mil,
        y = ano_plot,
        colour = quintil_plot,
        shape = quintil_plot
      ),
      size = 3.5
    ) +
    facet_wrap(
      vars(cenario_plot),
      ncol = 1,
      scales = "fixed"
    ) +
    scale_colour_manual(
      name = "Quintis municipais de renda do ES",
      values = cores,
      drop = FALSE
    ) +
    scale_shape_manual(
      name = "Quintis municipais de renda do ES",
      values = formas,
      drop = FALSE
    ) +
    scale_x_continuous(
      limits = c(0, NA),
      labels = scales::label_number(
        big.mark = ".",
        decimal.mark = ",",
        accuracy = 1
      ),
      expand = expansion(mult = c(0.02, 0.06))
    ) +
    scale_y_discrete(
      expand = expansion(add = 0.6)
    ) +
    labs(
      title = "Dengue e desigualdades de renda no Espírito Santo",
      subtitle = paste(
        "Taxas registradas por quintil de renda municipal",
        "— análise de sensibilidade, 2022–2024"
      ),
      x = "Prováveis operacionais por 100 mil habitantes",
      y = NULL,
      caption = paste(
        "Fonte: microdados estaduais e-SUS VS; população MS; renda do Censo 2022.",
        "Quintis fixos definidos nos 78 municípios do ES; Q1 = menor renda.",
        "Incluídos 77 municípios em 2022 e 78 em 2023–2024.",
        "Dores do Rio Preto/2022 permanece ausente. Mesmo suporte entre cenários em cada ano.",
        "Linha cinza = amplitude entre quintis, não intervalo de confiança.",
        "C retira apenas registros com notificação mais de 365 dias após o diagnóstico.",
        sep = "\n"
      )
    ) +
    theme_minimal(base_size = 12) +
    theme(
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      strip.text = element_text(
        face = "bold",
        hjust = 0,
        size = 11
      ),
      strip.background = element_rect(
        fill = "#F0F3F5",
        colour = NA
      ),
      legend.position = "bottom",
      legend.title = element_text(size = 10),
      legend.text = element_text(size = 10),
      plot.title = element_text(face = "bold"),
      plot.subtitle = element_text(size = 11),
      plot.caption = element_text(
        hjust = 0,
        size = 9,
        colour = "grey35"
      ),
      plot.margin = margin(12, 16, 12, 12)
    ) +
    guides(
      colour = guide_legend(nrow = 1),
      shape = guide_legend(nrow = 1)
    )
  
  # Conferir a quantidade de municípios informada na legenda.
  suporte <- taxas |>
    group_by(ano, cenario) |>
    summarise(
      municipios = sum(municipios_incluidos),
      .groups = "drop"
    )
  
  stopifnot(
    all(suporte$municipios[suporte$ano == 2022] == 77L),
    all(suporte$municipios[suporte$ano %in% 2023:2024] == 78L)
  )
  
  message("3/3 — Salvando o gráfico e a tabela de apoio...")
  
  ggsave(
    filename = file.path(
      pasta_graficos,
      "es_39_equiplot_renda_cenarios.png"
    ),
    plot = grafico,
    width = 12,
    height = 10,
    units = "in",
    dpi = 300,
    bg = "white"
  )
  
  ggsave(
    filename = file.path(
      pasta_graficos,
      "es_39_equiplot_renda_cenarios.pdf"
    ),
    plot = grafico,
    device = grDevices::pdf,
    width = 12,
    height = 10,
    units = "in",
    useDingbats = FALSE
  )
  
  write_excel_csv2(
    taxas |> arrange(ano, cenario, quintil),
    file.path(
      pasta_tabelas,
      "es_39_equiplot_tabela_apoio.csv"
    )
  )
  
  print(grafico)
  
  message(
    "\nEtapa 39 concluída.",
    "\nGráfico salvo em PNG e PDF na pasta resultados/graficos.",
    "\nAs bases anteriores foram preservadas."
  )
}

executar_etapa39()