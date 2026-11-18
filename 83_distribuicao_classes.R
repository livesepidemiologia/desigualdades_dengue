# ============================================================
# 83 — Figura com cinco mapas da incidência de dengue
# Brasil, 2022–2025 | Cenário A | regra atual do numerador
# VERSÃO 2: Bayes empírico local, recorte do continente,
# VERSÃO 3: norte no canto superior direito do painel E,
#           legenda sem classe vazia e layout mais compacto
# VERSÃO 4: exporta também TIFF (PLOS ONE, 19 cm, 300 dpi, LZW)
#
# Painéis A–D: incidência anual (2022, 2023, 2024, 2025)
# Painel E:    incidência média anual do período 2022–2025
#
# Taxas suavizadas por Bayes empírico LOCAL: cada município é
# puxado para a taxa da sua vizinhança (ele + vizinhos de
# contiguidade rainha). A versão global fica para comparação.
# Classes fixas e iguais nos cinco painéis, com os cortes
# 100 e 300 por 100 mil usados pela vigilância da dengue.
#
# Mesma base e mesmo numerador da etapa 60 (regra atual).
# Não altera as bases anteriores.
# ============================================================

executar_etapa83 <- function() {
  
  pacotes <- c("dplyr", "tidyr", "tibble", "sf", "geobr",
               "spdep", "ggplot2", "patchwork")
  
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
  pasta_malha <- "dados_brutos/malhas"
  pasta_mapas <- "resultados/mapas"
  relatorios <- "resultados/tabelas"
  
  arquivo59 <- file.path(
    pasta, "br_59_sensibilidade_municipios_sem_registros.rds"
  )
  
  if (!file.exists(arquivo59)) {
    stop("Arquivo da etapa 59 não encontrado.")
  }
  
  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  # Bayes empírico global (Marshall, 1991): só para comparação
  bayes_global <- function(casos, pop) {
    r <- casos / pop
    m <- sum(casos) / sum(pop)
    s2 <- max(sum(pop * (r - m)^2) / sum(pop) - m / mean(pop), 0)
    peso <- s2 / (s2 + m / pop)
    (m + peso * (r - m)) * 1e5
  }
  
  # Bayes empírico local: média e variância calculadas no
  # conjunto {município + vizinhos}. Municípios sem vizinhos
  # (ilhas) mantêm a taxa bruta.
  bayes_local <- function(casos, pop, vizinhos) {
    r <- casos / pop
    vapply(seq_along(r), function(i) {
      j <- c(i, vizinhos[[i]][vizinhos[[i]] > 0])
      m <- sum(casos[j]) / sum(pop[j])
      s2 <- max(sum(pop[j] * (r[j] - m)^2) / sum(pop[j]) -
                  m / mean(pop[j]), 0)
      peso <- if (s2 + m / pop[i] > 0) s2 / (s2 + m / pop[i]) else 1
      (m + peso * (r[i] - m)) * 1e5
    }, numeric(1))
  }
  
  # ----------------------------------------------------------
  message("1/7 — Lendo a base municipal...")
  # ----------------------------------------------------------
  
  etapa59 <- readRDS(arquivo59)
  
  base <- etapa59$base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      ano,
      populacao,
      casos = as.numeric(casos_fonte_sensibilidade_59)
    )
  
  if (anyNA(base$casos) || any(base$populacao <= 0) ||
      anyDuplicated(base[c("codigo_ibge", "ano")])) {
    stop("Base inválida. Confira a etapa 59.")
  }
  
  # ----------------------------------------------------------
  message("2/7 — Lendo as malhas (geobr, salvas em cache)...")
  # ----------------------------------------------------------
  
  dir.create(pasta_malha, recursive = TRUE, showWarnings = FALSE)
  
  arq_mun <- file.path(pasta_malha, "geobr_municipios_2022.rds")
  arq_uf <- file.path(pasta_malha, "geobr_ufs_2020.rds")
  arq_viz <- file.path(pasta_malha, "vizinhos_rainha_municipios_2022.rds")
  
  if (!file.exists(arq_mun)) {
    saveRDS(
      geobr::read_municipality(code_muni = "all", year = 2022,
                               showProgress = FALSE),
      arq_mun
    )
  }
  
  if (!file.exists(arq_uf)) {
    saveRDS(
      geobr::read_state(code_state = "all", year = 2020,
                        showProgress = FALSE),
      arq_uf
    )
  }
  
  crs_br <- 5880  # SIRGAS 2000 / Brazil Polyconic
  
  municipios_original <- readRDS(arq_mun) |>
    mutate(
      cod7 = as.character(code_muni),
      cod6 = substr(cod7, 1, 6)
    )
  
  # Chave: 6 ou 7 dígitos, conforme a base
  digitos <- unique(nchar(base$codigo_ibge))
  
  if (identical(digitos, 6L)) {
    chave <- "cod6"
  } else if (identical(digitos, 7L)) {
    chave <- "cod7"
  } else {
    stop("Códigos IBGE com tamanhos mistos: ",
         paste(digitos, collapse = ", "))
  }
  
  municipios_original$chave <- municipios_original[[chave]]
  
  if (anyDuplicated(municipios_original$chave)) {
    stop("Chave duplicada na malha municipal.")
  }
  
  # ----------------------------------------------------------
  message("3/7 — Vizinhança (contiguidade rainha, salva em cache)...")
  # ----------------------------------------------------------
  
  if (file.exists(arq_viz)) {
    viz <- readRDS(arq_viz)
    if (!identical(viz$chave, municipios_original$chave)) {
      stop("Cache de vizinhos fora de ordem. Apague: ", arq_viz)
    }
  } else {
    message("   Calculando vizinhos (pode levar 1 a 2 minutos)...")
    sf::sf_use_s2(FALSE)
    nb <- spdep::poly2nb(sf::st_make_valid(municipios_original),
                         queen = TRUE)
    viz <- list(chave = municipios_original$chave, nb = nb)
    saveRDS(viz, arq_viz)
  }
  
  sem_vizinho <- sum(vapply(viz$nb, function(x) all(x == 0),
                            logical(1)))
  
  # ----------------------------------------------------------
  message("4/7 — Taxas brutas, Bayes global e Bayes local...")
  # ----------------------------------------------------------
  
  sem_malha <- setdiff(unique(base$codigo_ibge), viz$chave)
  
  conferencia <- tibble::tibble(
    municipios_malha = length(viz$chave),
    municipios_base = n_distinct(base$codigo_ibge),
    base_sem_malha = length(sem_malha),
    malha_sem_dado = sum(!viz$chave %in% base$codigo_ibge),
    municipios_sem_vizinho = sem_vizinho
  )
  
  mostrar(conferencia)
  
  if (length(sem_malha) > 0) {
    stop("Há códigos da base sem polígono: ",
         paste(head(sem_malha, 20), collapse = ", "))
  }
  
  # Alinha cada período à ordem da malha
  suavizar <- function(dados, rotulo) {
    d <- tibble::tibble(chave = viz$chave) |>
      left_join(dados, by = c("chave" = "codigo_ibge"))
    ok <- !is.na(d$casos)
    if (!all(ok)) {
      stop("Período ", rotulo, ": municípios sem dado na malha. ",
           "O Bayes local exige a malha completa.")
    }
    d |>
      mutate(
        periodo = rotulo,
        taxa_bruta = casos / populacao * 1e5,
        taxa_eb_global = bayes_global(casos, populacao),
        taxa_eb_local = bayes_local(casos, populacao, viz$nb)
      )
  }
  
  periodos <- c("2022", "2023", "2024", "2025", "2022–2025")
  
  taxas <- bind_rows(
    lapply(2022:2025, function(a) {
      suavizar(base |> filter(ano == a) |>
                 select(codigo_ibge, casos, populacao),
               as.character(a))
    }),
    suavizar(
      base |>
        group_by(codigo_ibge) |>
        summarise(casos = sum(casos), populacao = sum(populacao),
                  .groups = "drop"),
      "2022–2025"
    )
  ) |>
    rename(codigo_ibge = chave)
  
  # ----------------------------------------------------------
  message("5/7 — Preparando a geometria para o mapa...")
  # ----------------------------------------------------------
  
  municipios <- municipios_original |>
    select(chave) |>
    sf::st_transform(crs_br) |>
    sf::st_simplify(preserveTopology = TRUE, dTolerance = 1000)
  
  ufs <- readRDS(arq_uf) |>
    sf::st_transform(crs_br) |>
    sf::st_simplify(preserveTopology = TRUE, dTolerance = 1000)
  
  # Recorte do continente: tira Trindade e Martim Vaz,
  # que alargavam a moldura e encolhiam os mapas.
  moldura <- sf::st_bbox(
    c(xmin = -74.2, xmax = -34.6, ymin = -33.9, ymax = 5.4),
    crs = sf::st_crs(4674)
  ) |>
    sf::st_as_sfc() |>
    sf::st_transform(crs_br) |>
    sf::st_bbox()
  
  rotulos <- c("< 100", "100 a 299", "300 a 999",
               "1.000 a 2.999", "≥ 3.000")
  
  cores <- c("#ffffb2", "#fecc5c", "#fd8d3c", "#f03b20", "#bd0026")
  names(cores) <- rotulos
  
  classificar <- function(x) {
    cut(x, breaks = c(-Inf, 100, 300, 1000, 3000, Inf),
        labels = rotulos, right = FALSE)
  }
  
  # ----------------------------------------------------------
  message("6/7 — Montando a figura...")
  # ----------------------------------------------------------
  
  titulos <- c("A. 2022", "B. 2023", "C. 2024", "D. 2025",
               "E. 2022–2025 (média anual)")
  
  fazer_mapa <- function(p, titulo) {
    
    dados <- municipios |>
      left_join(
        taxas |> filter(periodo == p) |>
          select(codigo_ibge, taxa_eb_local),
        by = c("chave" = "codigo_ibge")
      ) |>
      mutate(classe = classificar(taxa_eb_local))
    
    ggplot() +
      geom_sf(data = dados, aes(fill = classe), color = NA) +
      geom_sf(data = ufs, fill = NA, color = "grey25",
              linewidth = 0.2) +
      scale_fill_manual(
        values = cores, drop = FALSE,
        name = "Incidência por\n100 mil hab.\n(Bayes empírico local)"
      ) +
      coord_sf(xlim = moldura[c("xmin", "xmax")],
               ylim = moldura[c("ymin", "ymax")],
               expand = FALSE, datum = NA) +
      labs(title = titulo) +
      theme_void(base_size = 9) +
      theme(
        plot.title = element_text(face = "bold", hjust = 0,
                                  margin = margin(b = 2)),
        legend.title = element_text(size = 8),
        legend.text = element_text(size = 8),
        plot.margin = margin(2, 2, 2, 2)
      )
  }
  
  mapas <- Map(fazer_mapa, periodos, titulos)
  
  # Escala e norte no painel E, se ggspatial estiver instalado
  if (requireNamespace("ggspatial", quietly = TRUE)) {
    mapas[[5]] <- mapas[[5]] +
      ggspatial::annotation_scale(location = "bl", width_hint = 0.25,
                                  text_cex = 0.6, height = grid::unit(0.15, "cm")) +
      ggspatial::annotation_north_arrow(
        location = "tr", height = grid::unit(0.7, "cm"),
        width = grid::unit(0.5, "cm"),
        style = ggspatial::north_arrow_minimal()
      )
  }
  
  figura <- (mapas[[1]] | mapas[[2]] | mapas[[3]]) /
    (mapas[[4]] | mapas[[5]] | guide_area()) +
    plot_layout(guides = "collect") +
    plot_annotation(
      caption = paste(
        "Fonte: SINAN; população RIPSA/CGIAE/SVSA; malhas IBGE (geobr).",
        "Notificações pela regra atual, por município de residência.",
        sep = "\n"
      ),
      theme = theme(plot.caption = element_text(size = 7, hjust = 0))
    )
  
  # ----------------------------------------------------------
  message("7/7 — Salvando figura e tabelas...")
  # ----------------------------------------------------------
  
  dir.create(pasta_mapas, recursive = TRUE, showWarnings = FALSE)
  dir.create(relatorios, recursive = TRUE, showWarnings = FALSE)
  
  ggsave(file.path(pasta_mapas, "br_83_figura_mapas_incidencia.png"),
         figura, width = 20, height = 15, units = "cm", dpi = 300,
         bg = "white")
  # PDF vetorial (formato exigido pela RESS)
  ggsave(file.path(pasta_mapas, "br_83_figura_mapas_incidencia.pdf"),
         figura, width = 20, height = 15, units = "cm")
  # TIFF para a PLOS ONE: 19 cm x 14,25 cm a 300 dpi = 2244 x 1683 px
  # (limite da revista: 2250 x 2625 px), compressão LZW
  ggsave(file.path(pasta_mapas, "br_83_figura_mapas_incidencia.tif"),
         figura, width = 19, height = 14.25, units = "cm", dpi = 300,
         device = "tiff", compression = "lzw", bg = "white")
  
  # Distribuição dos municípios por classe (para o texto)
  distribuicao <- taxas |>
    mutate(classe = classificar(taxa_eb_local)) |>
    count(periodo, classe, name = "municipios", .drop = FALSE) |>
    group_by(periodo) |>
    mutate(percentual = round(100 * municipios / sum(municipios), 1)) |>
    ungroup() |>
    mutate(periodo = factor(periodo, levels = periodos)) |>
    arrange(periodo, classe)
  
  # Resumo: bruta x global x local
  resumo <- taxas |>
    group_by(periodo) |>
    summarise(
      municipios = n(),
      taxa_nacional = sum(casos) / sum(populacao) * 1e5,
      mediana_bruta = median(taxa_bruta),
      max_bruta = max(taxa_bruta),
      max_eb_global = max(taxa_eb_global),
      mediana_eb_local = median(taxa_eb_local),
      p90_eb_local = quantile(taxa_eb_local, 0.9),
      max_eb_local = max(taxa_eb_local),
      pct_mun_300_ou_mais = 100 * mean(taxa_eb_local >= 300),
      .groups = "drop"
    ) |>
    mutate(periodo = factor(periodo, levels = periodos)) |>
    arrange(periodo)
  
  notas <- c(
    "Brasil, 2022–2025; cenário A; regra atual; ano civil da notificação.",
    "Mesma base e numerador das etapas 59 e 60.",
    "Mapas: Bayes empírico local (município + vizinhos de contiguidade rainha).",
    "Bayes empírico global (Marshall, 1991) mantido só para comparação.",
    "Municípios sem vizinhos (ilhas) mantêm a taxa bruta.",
    "Período 2022–2025: casos somados / pessoas-ano somadas.",
    "Classes fixas: < 100; 100–299; 300–999; 1.000–2.999; >= 3.000.",
    "Cortes 100 e 300 por 100 mil: baixa, média e alta incidência.",
    "Recorte do continente: ilhas oceânicas distantes fora da moldura.",
    "Malhas: municípios IBGE 2022 e UFs 2020 (geobr), SIRGAS 2000 Policônica.",
    "Ressalvas de cobertura do ES e territoriais do DF e MT permanecem.",
    "Arquivos das etapas anteriores não foram alterados."
  )
  
  resultado <- list(
    taxas_municipais = as.data.frame(taxas),
    distribuicao_classes = as.data.frame(distribuicao),
    resumo = as.data.frame(resumo),
    conferencia_malha = as.data.frame(conferencia),
    notas = notas
  )
  
  destino <- file.path(pasta, "br_83_mapas_incidencia.rds")
  saveRDS(resultado, destino, version = 2, compress = FALSE)
  
  if (!identical(resultado, readRDS(destino))) {
    stop("O arquivo salvo não corresponde ao resultado em memória.")
  }
  
  write.csv2(distribuicao,
             file.path(relatorios, "br_83_distribuicao_classes.csv"),
             row.names = FALSE, na = "", fileEncoding = "UTF-8")
  write.csv2(resumo,
             file.path(relatorios, "br_83_resumo_taxas.csv"),
             row.names = FALSE, na = "", fileEncoding = "UTF-8")
  writeLines(notas, file.path(pasta, "br_83_notas_metodologicas.txt"))
  
  cat("\nRESUMO DAS TAXAS (POR 100 MIL)\n")
  mostrar(resumo |> mutate(across(where(is.numeric), ~ round(.x, 1))))
  
  cat("\nMUNICÍPIOS POR CLASSE DE INCIDÊNCIA (BAYES EMPÍRICO LOCAL)\n")
  mostrar(distribuicao)
  
  message(
    "\nEtapa 83 concluída.",
    "\nFigura salva em: ", pasta_mapas, " (PNG, PDF e TIFF)",
    "\nPara abrir: shell.exec(normalizePath(\"",
    file.path(pasta_mapas, "br_83_figura_mapas_incidencia.png"), "\"))"
  )
  
  invisible(resultado)
}

resultados83 <- executar_etapa83()