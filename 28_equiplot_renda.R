# ============================================================
# 28 — Equiplot de dengue por quintil de renda
#
# Taxas registradas por 100 mil habitantes.
# Dois cenários, com a mesma escala.
# Resultados descritivos do recorte provisório.
# ============================================================

library(tidyverse)

pasta_projeto <- path.expand("~/desigualdades_dengue")

if (!dir.exists(pasta_projeto)) {
  stop("Pasta do projeto não encontrada.")
}

setwd(pasta_projeto)

arquivo <- "dados_tratados/taxas_quintis_renda_cenarios.rds"

if (!file.exists(arquivo)) {
  stop("Execute primeiro a etapa 27.")
}

dir.create(
  "resultados/graficos",
  recursive = TRUE,
  showWarnings = FALSE
)

dir.create(
  "resultados/tabelas",
  recursive = TRUE,
  showWarnings = FALSE
)

# 1. Ler e validar --------------------------------------------

message("1/4 — Lendo as taxas por quintil...")

taxas <- readRDS(arquivo)

campos <- c(
  "ano",
  "cenario",
  "quintil_numero",
  "taxa_100mil"
)

if (!all(campos %in% names(taxas))) {
  stop("Há campos necessários ausentes.")
}

stopifnot(
  !anyNA(taxas[campos]),
  all(is.finite(taxas$taxa_100mil)),
  all(taxas$taxa_100mil >= 0),
  setequal(unique(taxas$ano), 2022:2025),
  setequal(unique(taxas$cenario), c("A", "B")),
  setequal(unique(taxas$quintil_numero), 1:5),
  !anyDuplicated(
    taxas[c("ano", "cenario", "quintil_numero")]
  )
)

conferencia_grupos <- taxas |>
  count(ano, cenario, name = "quintis")

stopifnot(
  nrow(conferencia_grupos) == 8L,
  all(conferencia_grupos$quintis == 5L)
)

# 2. Preparar os elementos do gráfico -------------------------

message("2/4 — Preparando pontos e segmentos...")

rotulos_quintis <- c(
  "Q1 - Menor renda",
  "Q2",
  "Q3",
  "Q4",
  "Q5 - Maior renda"
)

dados_grafico <- taxas |>
  mutate(
    quintil = factor(
      quintil_numero,
      levels = 1:5,
      labels = rotulos_quintis
    ),
    
    # 2022 no alto; 2025 na parte inferior.
    ano_grafico = factor(
      ano,
      levels = c(2025, 2024, 2023, 2022)
    ),
    
    painel = factor(
      cenario,
      levels = c("A", "B"),
      labels = c(
        "A: todos os municípios do recorte",
        "B: somente municípios com linha de casos"
      )
    )
  )

amplitudes <- dados_grafico |>
  group_by(painel, ano_grafico) |>
  summarise(
    taxa_minima = min(taxa_100mil),
    taxa_maxima = max(taxa_100mil),
    .groups = "drop"
  )

cores <- c(
  "Q1 - Menor renda" = "#0072B2",
  "Q2" = "#56B4E9",
  "Q3" = "#009E73",
  "Q4" = "#E69F00",
  "Q5 - Maior renda" = "#CC79A7"
)

formas <- c(
  "Q1 - Menor renda" = 16,
  "Q2" = 17,
  "Q3" = 15,
  "Q4" = 18,
  "Q5 - Maior renda" = 8
)

# Limite único para todos os painéis.
limite_x <- max(
  500,
  ceiling(max(dados_grafico$taxa_100mil) / 500) * 500
)

formatar_numero <- function(x) {
  format(
    x,
    big.mark = ".",
    decimal.mark = ",",
    scientific = FALSE,
    trim = TRUE
  )
}

# 3. Construir o equiplot -------------------------------------

message("3/4 — Construindo o equiplot...")

grafico <- ggplot() +
  
  geom_segment(
    data = amplitudes,
    aes(
      x = taxa_minima,
      xend = taxa_maxima,
      y = ano_grafico,
      yend = ano_grafico
    ),
    colour = "#B8BDC5",
    linewidth = 1.1
  ) +
  
  geom_point(
    data = dados_grafico,
    aes(
      x = taxa_100mil,
      y = ano_grafico,
      colour = quintil,
      shape = quintil
    ),
    size = 3.8,
    stroke = 1
  ) +
  
  facet_wrap(
    vars(painel),
    ncol = 1,
    scales = "fixed"
  ) +
  
  scale_colour_manual(
    name = "Renda municipal de 2022",
    values = cores,
    drop = FALSE
  ) +
  
  scale_shape_manual(
    name = "Renda municipal de 2022",
    values = formas,
    drop = FALSE
  ) +
  
  scale_x_continuous(
    limits = c(0, limite_x),
    breaks = seq(0, limite_x, by = 500),
    labels = formatar_numero,
    expand = expansion(mult = c(0.02, 0.03))
  ) +
  
  scale_y_discrete(
    drop = FALSE,
    expand = expansion(add = 0.6)
  ) +
  
  labs(
    title = "Dengue registrada segundo quintis de renda municipal",
    
    subtitle = paste(
      "Anos epidemiológicos de 2022 a 2025",
      "| Recorte provisório de 5.489 municípios"
    ),
    
    x = "Taxa registrada por 100 mil habitantes",
    y = NULL,
    
    caption = paste(
      "A: ausência de linha tratada como zero registro no arquivo.",
      "B: casos e população apenas dos municípios com linha de casos.",
      "Quintis fixos de renda municipal; taxas brutas.",
      "Segmentos mostram mínimo–máximo, não intervalos de confiança.",
      "Recorte sem ES, DF e três municípios do grupo territorial de MT.",
      "Fontes: arquivos de dengue do MS, população MS e Censo 2022/IBGE.",
      sep = "\n"
    )
  ) +
  
  theme_minimal(base_size = 12, base_family = "sans") +
  
  theme(
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_line(
      colour = "#E8EBEF",
      linewidth = 0.4
    ),
    
    strip.text = element_text(
      face = "bold",
      size = 11,
      hjust = 0
    ),
    
    strip.background = element_rect(
      fill = "#EEF4F8",
      colour = NA
    ),
    
    panel.spacing = grid::unit(1.1, "lines"),
    
    legend.position = "bottom",
    legend.title = element_text(size = 10),
    legend.text = element_text(size = 10),
    
    plot.title = element_text(face = "bold", size = 16),
    plot.subtitle = element_text(size = 11),
    
    plot.caption = element_text(
      hjust = 0,
      size = 9,
      colour = "#505050"
    ),
    
    plot.margin = margin(15, 20, 15, 15)
  ) +
  
  guides(
    colour = guide_legend(nrow = 1),
    shape = guide_legend(nrow = 1)
  )

# 4. Salvar antes de tentar mostrar no RStudio -----------------

message("4/4 — Salvando PNG, PDF e tabela de apoio...")

arquivo_png <- "resultados/graficos/equiplot_renda_cenarios.png"
arquivo_pdf <- "resultados/graficos/equiplot_renda_cenarios.pdf"

# Dispositivos explícitos: não dependem do painel Plots.
ggsave(
  filename = arquivo_png,
  plot = grafico,
  device = grDevices::png,
  width = 12,
  height = 9,
  units = "in",
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = arquivo_pdf,
  plot = grafico,
  device = grDevices::pdf,
  width = 12,
  height = 9,
  units = "in",
  bg = "white",
  useDingbats = FALSE
)

tabela_apoio <- dados_grafico |>
  select(
    ano,
    cenario,
    quintil_numero,
    quintil,
    casos,
    populacao,
    taxa_100mil
  ) |>
  arrange(cenario, ano, quintil_numero)

write_excel_csv2(
  tabela_apoio,
  "resultados/tabelas/equiplot_renda_dados.csv"
)

stopifnot(
  file.exists(arquivo_png),
  file.exists(arquivo_pdf),
  file.info(arquivo_png)$size > 0,
  file.info(arquivo_pdf)$size > 0
)

# Mostrar no painel Plots se a versão do RStudio permitir.
tryCatch(
  print(grafico),
  error = function(e) {
    message(
      "Não foi possível mostrar no painel Plots: ",
      conditionMessage(e),
      "\nOs arquivos PNG e PDF já foram salvos."
    )
  }
)

cat(
  "\nPNG salvo em:\n",
  normalizePath(arquivo_png, winslash = "/"),
  "\n\nPDF salvo em:\n",
  normalizePath(arquivo_pdf, winslash = "/"),
  "\n"
)

message("Etapa 28 concluída. Equiplot salvo.")