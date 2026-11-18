# ============================================================
# 63 — Equiplots nacionais e regionais
# Brasil, 2022–2025 | Seis estratificadores
#
# Usa exclusivamente as taxas salvas nas etapas 60 e 61.
# Não modifica bases, numeradores ou denominadores.
# ============================================================

executar_etapa63 <- function() {
  
  pacotes <- c("dplyr", "tidyr", "ggplot2", "scales")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0) {
    stop(
      "Instale os pacotes: ",
      paste(faltantes, collapse = ", ")
    )
  }
  
  suppressPackageStartupMessages({
    library(dplyr)
    library(ggplot2)
  })
  
  pasta <- "dados_tratados/integracao_nacional"
  saida <- "resultados/graficos/etapa63"
  tabelas <- "resultados/tabelas"
  
  arquivos <- file.path(
    pasta,
    c(
      "br_60_taxas_seis_estratificadores.rds",
      "br_61_taxas_regionais_seis_estratificadores.rds"
    )
  )
  
  if (any(!file.exists(arquivos))) {
    stop(
      "Arquivos não encontrados:\n",
      paste(arquivos[!file.exists(arquivos)], collapse = "\n")
    )
  }
  
  message("1/4 — Lendo as taxas já calculadas...")
  
  nacional <- readRDS(arquivos[1])$taxas
  regional <- readRDS(arquivos[2])$taxas
  
  indicadores <- c(
    "Renda",
    "Escolaridade",
    "Privação de água",
    "Privação de esgotamento",
    "Privação de coleta de lixo",
    "Densidade demográfica"
  )
  
  locais <- c(
    "Brasil", "Norte", "Nordeste",
    "Sudeste", "Sul", "Centro-Oeste"
  )
  
  dados <- bind_rows(
    nacional |>
      transmute(
        estratificador,
        local = "Brasil",
        ano,
        quintil = grupo_60,
        municipios,
        populacao_total,
        taxa_atual_100mil,
        taxa_10_12_100mil
      ),
    
    regional |>
      transmute(
        estratificador,
        local = regiao,
        ano,
        quintil,
        municipios,
        populacao_total,
        taxa_atual_100mil,
        taxa_10_12_100mil
      )
  )
  
  chaves <- c("estratificador", "local", "ano", "quintil")
  
  if (
    nrow(dados) != 720 ||
    anyNA(dados[chaves]) ||
    anyDuplicated(dados[chaves]) ||
    !setequal(unique(dados$estratificador), indicadores) ||
    !setequal(unique(dados$local), locais) ||
    !setequal(unique(dados$ano), 2022:2025) ||
    !setequal(unique(dados$quintil), 1:5)
  ) {
    stop("Combinações inesperadas nas tabelas de entrada.")
  }
  
  if (anyNA(dados$municipios) || any(dados$municipios < 0)) {
    stop("Contagem de municípios inválida.")
  }
  
  for (coluna in c("taxa_atual_100mil", "taxa_10_12_100mil")) {
    
    valores <- dados[[coluna]]
    presentes <- dados$municipios > 0
    
    if (any(
      is.na(valores[presentes]) |
      !is.finite(valores[presentes]) |
      valores[presentes] < 0
    )) {
      stop("Taxas inválidas em grupos com municípios.")
    }
    
    if (any(!is.na(valores[!presentes]))) {
      stop("Grupo vazio com taxa preenchida.")
    }
  }
  
  dados_longos <- dados |>
    tidyr::pivot_longer(
      cols = c(taxa_atual_100mil, taxa_10_12_100mil),
      names_to = "definicao",
      values_to = "taxa_100mil"
    ) |>
    mutate(
      definicao = if_else(
        definicao == "taxa_atual_100mil",
        "atual",
        "restrita"
      ),
      estratificador = factor(
        estratificador,
        levels = indicadores
      ),
      local = factor(local, levels = locais),
      ano_plot = factor(ano, levels = 2025:2022),
      quintil_plot = factor(
        quintil,
        levels = 1:5,
        labels = paste0("Q", 1:5)
      )
    )
  
  cores <- c(
    Q1 = "#D55E00",
    Q2 = "#E69F00",
    Q3 = "#009E73",
    Q4 = "#0072B2",
    Q5 = "#CC79A7"
  )
  
  formas <- c(Q1 = 16, Q2 = 17, Q3 = 15, Q4 = 18, Q5 = 8)
  
  nomes_definicoes <- c(
    atual = "Regra atual",
    restrita = "Classificações 10–12"
  )
  
  detalhes <- c(
    "Renda" = "Renda domiciliar per capita municipal.",
    "Escolaridade" = paste(
      "Percentual das pessoas de 25 anos ou mais",
      "com pelo menos ensino médio completo."
    ),
    "Privação de água" = "Percentual sem acesso à rede de água.",
    "Privação de esgotamento" = paste(
      "Percentual sem rede de esgotamento",
      "nem a categoria de fossa séptica utilizada no indicador."
    ),
    "Privação de coleta de lixo" =
      "Percentual sem coleta de lixo.",
    "Densidade demográfica" =
      "Densidade municipal em habitantes por km²."
  )
  
  # Os limites serão comuns às duas definições do numerador.
  limite_eixo <- function(x) {
    maximo <- max(x, na.rm = TRUE)
    
    if (!is.finite(maximo) || maximo <= 0) {
      return(1)
    }
    
    max(pretty(c(0, maximo * 1.04), n = 5))
  }
  
  legenda_base <- paste(
    "Quintis nacionais fixados em 2022: Q1 = menor valor;",
    "Q5 = maior valor do indicador.",
    "\nFontes: SINAN nacional, população MS e indicadores IBGE.",
    "\nAusências verificadas tratadas como zero registros",
    "na fonte consultada; não comprovam ausência de transmissão.",
    "\nLinha cinza: amplitude entre as taxas dos grupos, não IC.",
    "Resultados descritivos, sem ajuste.",
    "\nPermanecem as ressalvas de cobertura do ES",
    "e de compatibilização territorial do DF e MT."
  )
  
  construir_grafico <- function(
    tabela, faceta, titulo, subtitulo, limite, nota_extra
  ) {
    
    pontos <- tabela |>
      filter(!is.na(taxa_100mil))
    
    amplitudes <- pontos |>
      group_by(across(all_of(c(faceta, "ano_plot")))) |>
      summarise(
        menor_taxa = min(taxa_100mil),
        maior_taxa = max(taxa_100mil),
        .groups = "drop"
      )
    
    ggplot() +
      geom_segment(
        data = amplitudes,
        aes(
          x = menor_taxa,
          xend = maior_taxa,
          y = ano_plot,
          yend = ano_plot
        ),
        colour = "grey65",
        linewidth = 0.6
      ) +
      geom_point(
        data = pontos,
        aes(
          x = taxa_100mil,
          y = ano_plot,
          colour = quintil_plot,
          shape = quintil_plot
        ),
        size = 2.7,
        stroke = 0.8
      ) +
      facet_wrap(
        stats::reformulate(faceta),
        ncol = 2,
        scales = "fixed",
        drop = FALSE,
        labeller = label_wrap_gen(width = 32)
      ) +
      scale_colour_manual(
        values = cores,
        drop = FALSE,
        name = "Quintil nacional"
      ) +
      scale_shape_manual(
        values = formas,
        drop = FALSE,
        name = "Quintil nacional"
      ) +
      scale_x_continuous(
        limits = c(0, limite),
        labels = scales::label_number(
          accuracy = 1,
          big.mark = ".",
          decimal.mark = ","
        ),
        expand = expansion(mult = c(0.015, 0.02))
      ) +
      scale_y_discrete(
        drop = FALSE,
        expand = expansion(add = 0.55)
      ) +
      labs(
        title = titulo,
        subtitle = subtitulo,
        x = "Registros segundo a definição selecionada por 100 mil habitantes",
        y = NULL,
        caption = paste(legenda_base, nota_extra, sep = "\n")
      ) +
      theme_minimal(base_size = 11) +
      theme(
        plot.title = element_text(face = "bold", size = 15),
        plot.subtitle = element_text(size = 10),
        strip.text = element_text(
          face = "bold", hjust = 0, size = 10
        ),
        strip.background = element_rect(
          fill = "#EDF2F5", colour = NA
        ),
        panel.grid.major.y = element_blank(),
        panel.grid.minor = element_blank(),
        panel.spacing = grid::unit(1, "lines"),
        legend.position = "bottom",
        legend.box = "horizontal",
        plot.caption = element_text(
          hjust = 0, size = 8, lineheight = 1.1
        ),
        plot.margin = margin(12, 16, 12, 12)
      )
  }
  
  message("2/4 — Preparando as figuras e as escalas...")
  
  dir.create(saida, recursive = TRUE, showWarnings = FALSE)
  dir.create(tabelas, recursive = TRUE, showWarnings = FALSE)
  
  dispositivo_pdf <- if (capabilities("cairo")) {
    grDevices::cairo_pdf
  } else {
    grDevices::pdf
  }
  
  salvar <- function(grafico, nome) {
    
    png <- file.path(saida, paste0(nome, ".png"))
    pdf <- file.path(saida, paste0(nome, ".pdf"))
    
    ggsave(
      png,
      plot = grafico,
      width = 12,
      height = 11,
      units = "in",
      dpi = 300,
      bg = "white"
    )
    
    ggsave(
      pdf,
      plot = grafico,
      device = dispositivo_pdf,
      width = 12,
      height = 11,
      units = "in",
      bg = "white"
    )
    
    c(png, pdf)
  }
  
  arquivos_salvos <- character()
  graficos_nacionais <- list()
  
  limite_nacional <- limite_eixo(
    dados_longos$taxa_100mil[dados_longos$local == "Brasil"]
  )
  
  for (def in c("atual", "restrita")) {
    
    tabela <- dados_longos |>
      filter(local == "Brasil", definicao == def)
    
    g <- construir_grafico(
      tabela = tabela,
      faceta = "estratificador",
      titulo = "Dengue e características municipais no Brasil",
      subtitulo = paste0(
        nomes_definicoes[[def]],
        " | Ano civil da notificação, 2022–2025",
        "\nConjunto ampliado: 5.570 municípios por ano"
      ),
      limite = limite_nacional,
      nota_extra = paste(
        "Escolaridade: percentual de pessoas de 25 anos ou mais",
        "com pelo menos ensino médio completo.",
        "\nNos indicadores de privação, Q5 indica maior privação;",
        "densidade não é uma escala de vulnerabilidade."
      )
    )
    
    graficos_nacionais[[def]] <- g
    
    arquivos_salvos <- c(
      arquivos_salvos,
      salvar(g, paste0("br_63_nacional_", def))
    )
  }
  
  message("3/4 — Salvando comparações entre Brasil e regiões...")
  
  nomes_arquivos <- c(
    "renda",
    "escolaridade",
    "privacao_agua",
    "privacao_esgotamento",
    "privacao_coleta_lixo",
    "densidade_demografica"
  )
  
  for (i in seq_along(indicadores)) {
    
    indicador <- indicadores[i]
    
    # Mesma escala para Brasil e regiões, quatro anos e
    # duas definições, dentro de cada indicador.
    limite_indicador <- limite_eixo(
      dados_longos$taxa_100mil[
        dados_longos$estratificador == indicador
      ]
    )
    
    for (def in c("atual", "restrita")) {
      
      tabela <- dados_longos |>
        filter(
          estratificador == indicador,
          definicao == def
        )
      
      nota <- paste(
        detalhes[[indicador]],
        "\nGrupos vazios não são desenhados.",
        "Tamanhos dos grupos e populações constam na tabela de apoio."
      )
      
      if (indicador == "Renda") {
        nota <- paste(
          nota,
          "\nRenda: Q1 no Sul é inexistente;",
          "Q1 no Centro-Oeste reúne somente dois municípios."
        )
      }
      
      if (indicador == "Privação de esgotamento") {
        nota <- paste(
          nota,
          "\nEsgotamento: Q1 no Norte reúne quatro municípios."
        )
      }
      
      g <- construir_grafico(
        tabela = tabela,
        faceta = "local",
        titulo = paste("Dengue e", tolower(indicador)),
        subtitulo = paste0(
          nomes_definicoes[[def]],
          " | Ano civil da notificação, 2022–2025",
          "\nComparação por quintis nacionais de 2022"
        ),
        limite = limite_indicador,
        nota_extra = nota
      )
      
      arquivos_salvos <- c(
        arquivos_salvos,
        salvar(
          g,
          paste0(
            "br_63_regional_",
            nomes_arquivos[i],
            "_",
            def
          )
        )
      )
    }
  }
  
  message("4/4 — Salvando a tabela de apoio e conferindo arquivos...")
  
  apoio <- dados_longos |>
    select(
      estratificador, local, ano, quintil,
      definicao, municipios, populacao_total, taxa_100mil
    )
  
  write.csv2(
    apoio,
    file.path(tabelas, "br_63_apoio_equiplots.csv"),
    row.names = FALSE,
    na = "",
    fileEncoding = "UTF-8"
  )
  
  saveRDS(
    as.data.frame(apoio),
    file.path(pasta, "br_63_apoio_equiplots.rds"),
    version = 2
  )
  
  notas <- c(
    legenda_base,
    "Figuras nacionais: escala comum aos seis indicadores e dois numeradores.",
    "Figuras regionais: escala comum dentro de cada indicador,",
    "incluindo Brasil, regiões, quatro anos e dois numeradores.",
    "As escalas podem diferir entre indicadores nas figuras regionais.",
    "Posições não foram deslocadas: pontos coincidentes podem se sobrepor.",
    "Consultar a tabela de apoio para valores exatos.",
    "As figuras representam os cinco quintis, não somente os extremos.",
    "Tamanho municipal pequeno não motivou exclusão automática.",
    "Nenhuma taxa foi recalculada nesta etapa."
  )
  
  writeLines(
    notas,
    file.path(saida, "br_63_notas_dos_graficos.txt")
  )
  
  if (
    length(arquivos_salvos) != 28 ||
    any(!file.exists(arquivos_salvos))
  ) {
    stop("Nem todas as 14 figuras foram salvas em PNG e PDF.")
  }
  
  tamanhos <- file.info(arquivos_salvos)$size
  
  if (anyNA(tamanhos) || any(tamanhos <= 0)) {
    stop("Há arquivo gráfico vazio ou sem tamanho identificável.")
  }
  
  print(graficos_nacionais[["atual"]])
  
  message(
    "\nEtapa 63 concluída.",
    "\n14 figuras salvas em PNG e PDF.",
    "\nPasta: ", normalizePath(saida, winslash = "/"),
    "\nTabela de apoio salva.",
    "\nConfira visualmente os arquivos exportados."
  )
  
  invisible(list(
    arquivos = arquivos_salvos,
    tabela_apoio = apoio,
    grafico_nacional_atual = graficos_nacionais[["atual"]],
    grafico_nacional_restrito = graficos_nacionais[["restrita"]]
  ))
}

graficos63 <- executar_etapa63()