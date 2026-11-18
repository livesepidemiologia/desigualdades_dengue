# ============================================================
# 48 — Equiplot nacional por quintil de renda, 2022–2025
# Cenário A: SINAN nacional
# Painel fixo e conjunto anual
# ============================================================

executar_etapa48 <- function() {
  
  library(dplyr)
  library(ggplot2)
  library(tibble)
  
  pasta_base <- "dados_tratados/integracao_nacional"
  pasta_graficos <- "resultados/graficos"
  
  arquivo <- file.path(
    pasta_base,
    "br_47_taxas_quintis_cenario_a.rds"
  )
  
  if (!file.exists(arquivo)) {
    stop("Arquivo de taxas não encontrado. Execute a etapa 47.")
  }
  
  dir.create(
    pasta_graficos,
    recursive = TRUE,
    showWarnings = FALSE
  )
  
  message("1/4 — Lendo e conferindo as taxas...")
  
  taxas <- readRDS(arquivo)
  
  obrigatorios <- c(
    "conjunto", "ano", "cenario", "quintil",
    "municipios", "casos_total", "populacao_total",
    "taxa_100mil"
  )
  
  faltam <- setdiff(obrigatorios, names(taxas))
  
  if (length(faltam) > 0L) {
    stop("Campos ausentes: ", paste(faltam, collapse = ", "))
  }
  
  stopifnot(
    nrow(taxas) == 40L,
    setequal(taxas$conjunto, c("anual", "fixo")),
    setequal(taxas$ano, 2022:2025),
    all(taxas$cenario == "A"),
    setequal(taxas$quintil, 1:5),
    !anyDuplicated(taxas[c("conjunto", "ano", "quintil")]),
    all(is.finite(taxas$taxa_100mil)),
    all(taxas$taxa_100mil >= 0),
    all(is.finite(taxas$populacao_total)),
    all(taxas$populacao_total > 0),
    all(is.finite(taxas$casos_total)),
    all(taxas$casos_total >= 0)
  )
  
  taxa_conferida <-
    100000 * taxas$casos_total / taxas$populacao_total
  
  stopifnot(
    all(abs(taxas$taxa_100mil - taxa_conferida) < 1e-8)
  )
  
  grupos <- taxas |>
    group_by(conjunto, ano) |>
    summarise(
      cinco_quintis = setequal(quintil, 1:5),
      .groups = "drop"
    )
  
  estabilidade <- taxas |>
    filter(conjunto == "fixo") |>
    group_by(quintil) |>
    summarise(
      contagens_distintas = n_distinct(municipios),
      .groups = "drop"
    )
  
  stopifnot(
    all(grupos$cinco_quintis),
    all(estabilidade$contagens_distintas == 1L)
  )
  
  # 2. Preparar os rótulos e a amplitude entre quintis ---------
  
  message("2/4 — Preparando os painéis...")
  
  numero <- function(x) {
    format(
      x,
      big.mark = ".",
      decimal.mark = ",",
      scientific = FALSE,
      trim = TRUE
    )
  }
  
  cobertura <- taxas |>
    group_by(conjunto, ano) |>
    summarise(
      total_municipios = sum(municipios),
      .groups = "drop"
    )
  
  n_fixo <- cobertura |>
    filter(conjunto == "fixo") |>
    pull(total_municipios) |>
    unique()
  
  stopifnot(length(n_fixo) == 1L)
  
  titulo_fixo <- paste0(
    "Painel fixo: mesmos ",
    numero(n_fixo),
    " municípios nos quatro anos"
  )
  
  titulo_anual <- "Conjunto anual: municípios disponíveis em cada ano"
  
  dados <- taxas |>
    left_join(
      cobertura,
      by = c("conjunto", "ano"),
      relationship = "many-to-one"
    ) |>
    mutate(
      painel = factor(
        if_else(conjunto == "fixo", titulo_fixo, titulo_anual),
        levels = c(titulo_fixo, titulo_anual)
      ),
      ano_grafico = factor(ano, levels = 2025:2022),
      quintil_grafico = factor(
        quintil,
        levels = 1:5,
        labels = c(
          "Q1 - Menor renda",
          "Q2",
          "Q3",
          "Q4",
          "Q5 - Maior renda"
        )
      )
    )
  
  amplitudes <- dados |>
    group_by(painel, ano_grafico) |>
    summarise(
      menor_taxa = min(taxa_100mil),
      maior_taxa = max(taxa_100mil),
      .groups = "drop"
    )
  
  cobertura_anual <- cobertura |>
    filter(conjunto == "anual") |>
    arrange(ano)
  
  texto_cobertura <- paste(
    paste0(
      cobertura_anual$ano,
      ": ",
      numero(cobertura_anual$total_municipios)
    ),
    collapse = "; "
  )
  
  legenda_rodape <- paste0(
    "Fontes: SINAN nacional; população MS; renda municipal do Censo 2022.\n",
    "Quintis fixados nos 5.570 municípios de referência; ",
    "taxas = soma dos casos / soma da população x 100 mil.\n",
    "Municípios no conjunto anual - ", texto_cobertura, ".\n",
    "Ausência de contagem não equivale a zero. ",
    "Linha cinza: amplitude entre quintis, não intervalo de confiança.\n",
    "Cobertura do ES requer cautela, especialmente em 2025; ",
    "DF parcialmente compatibilizado e mudanças territoriais de MT sinalizadas."
  )
  
  cores <- c(
    "Q1 - Menor renda" = "#D55E00",
    "Q2" = "#E69F00",
    "Q3" = "#009E73",
    "Q4" = "#0072B2",
    "Q5 - Maior renda" = "#CC79A7"
  )
  
  formas <- c(
    "Q1 - Menor renda" = 16,
    "Q2" = 17,
    "Q3" = 15,
    "Q4" = 18,
    "Q5 - Maior renda" = 8
  )
  
  # Mesma escala linear, começando em zero, nos dois painéis.
  maior_taxa <- max(dados$taxa_100mil)
  limite_x <- max(500, ceiling(maior_taxa / 500) * 500)
  
  # 3. Construir e exibir o gráfico ---------------------------
  
  message("3/4 — Construindo o equiplot...")
  
  grafico <- ggplot() +
    geom_segment(
      data = amplitudes,
      aes(
        x = menor_taxa,
        xend = maior_taxa,
        y = ano_grafico,
        yend = ano_grafico
      ),
      colour = "grey65",
      linewidth = 0.7
    ) +
    geom_point(
      data = dados,
      aes(
        x = taxa_100mil,
        y = ano_grafico,
        colour = quintil_grafico,
        shape = quintil_grafico
      ),
      size = 3.4,
      stroke = 0.8
    ) +
    facet_wrap(
      vars(painel),
      ncol = 1,
      scales = "fixed"
    ) +
    scale_colour_manual(
      values = cores,
      name = "Quintis nacionais de renda"
    ) +
    scale_shape_manual(
      values = formas,
      name = "Quintis nacionais de renda"
    ) +
    scale_x_continuous(
      limits = c(0, limite_x),
      labels = function(x) {
        format(
          x,
          big.mark = ".",
          decimal.mark = ",",
          scientific = FALSE,
          trim = TRUE
        )
      },
      expand = expansion(mult = c(0.01, 0.03))
    ) +
    scale_y_discrete(
      expand = expansion(add = 0.55)
    ) +
    labs(
      title = "Dengue e desigualdades de renda no Brasil",
      subtitle = paste0(
        "Cenário A - SINAN nacional, 2022–2025",
        " | Ano civil da notificação"
      ),
      x = "Prováveis operacionais registrados por 100 mil habitantes",
      y = NULL,
      caption = legenda_rodape
    ) +
    theme_minimal(base_size = 11) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 16,
        margin = margin(b = 6)
      ),
      plot.subtitle = element_text(
        size = 11,
        margin = margin(b = 12)
      ),
      plot.title.position = "plot",
      strip.text = element_text(
        face = "bold",
        hjust = 0,
        size = 11
      ),
      strip.background = element_rect(
        fill = "#EEF2F4",
        colour = NA
      ),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_line(
        colour = "#E5E7EB",
        linewidth = 0.35
      ),
      panel.spacing = grid::unit(1.1, "lines"),
      axis.text = element_text(colour = "#333333"),
      axis.title.x = element_text(margin = margin(t = 10)),
      legend.position = "bottom",
      legend.title = element_text(size = 9),
      legend.text = element_text(size = 9),
      legend.key.width = grid::unit(0.6, "cm"),
      plot.caption = element_text(
        hjust = 0,
        size = 8,
        colour = "#555555",
        lineheight = 1.15,
        margin = margin(t = 10)
      ),
      plot.caption.position = "plot",
      plot.margin = margin(15, 18, 15, 15)
    )
  
  print(grafico)
  
  # 4. Salvar PNG e PDF --------------------------------------
  
  message("4/4 — Salvando o gráfico...")
  
  nome <- file.path(
    pasta_graficos,
    "br_48_equiplot_renda_cenario_a_2022_2025"
  )
  
  ggsave(
    filename = paste0(nome, ".png"),
    plot = grafico,
    width = 13,
    height = 9,
    units = "in",
    dpi = 300,
    bg = "white"
  )
  
  # Cairo preserva os caracteres acentuados no PDF.
  if (capabilities("cairo")) {
    ggsave(
      filename = paste0(nome, ".pdf"),
      plot = grafico,
      device = grDevices::cairo_pdf,
      width = 13,
      height = 9,
      units = "in",
      bg = "white"
    )
  } else {
    warning(
      "PNG salvo. PDF não gerado: Cairo indisponível nesta instalação."
    )
  }
  
  stopifnot(
    file.exists(paste0(nome, ".png")),
    file.info(paste0(nome, ".png"))$size > 0
  )
  
  cat("\nCOBERTURA REPRESENTADA NO GRÁFICO\n")
  print(as_tibble(cobertura), n = Inf, width = Inf)
  
  message(
    "\nEtapa 48 concluída.",
    "\nGráfico salvo em resultados/graficos.",
    "\nTaxas e bases anteriores preservadas."
  )
  
  invisible(grafico)
}

executar_etapa48()