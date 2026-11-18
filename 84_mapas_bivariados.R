# ============================================================
# 84 — Mapas bivariados: incidência x condição socioambiental
# Brasil, 2022–2025 | Cenário A | regra atual do numerador
#
# Figura 2 (texto principal): mapas bivariados 3 x 3
#   A. Renda  B. Escolaridade
#   C. Privação de esgotamento  D. Privação de coleta de lixo
#   Incidência: média anual 2022–2025, Bayes empírico local (etapa 83)
#   Condição socioambiental: indicador de 2022 (etapa 56)
#   Os dois eixos em tercis de municípios.
#
# Figura suplementar: LISA bivariado (mesmos quatro painéis)
# Tabela: Moran global bivariado para os seis estratificadores
#
# Eixo social orientado de desfavorecido (1) para favorecido (3):
# nas privações, menor privação = condição mais favorável.
#
# VERSÃO 8: exporta também TIFF (PLOS ONE, 300 dpi, LZW).
# VERSÃO 7: paletas da literatura.
#   Figura 2: "DkViolet" (Grossenbacher & Zehr, 2019; pacote biscale),
#             vermelho = incidência, azul = vulnerabilidade,
#             violeta-escuro = incidência alta + vulnerabilidade alta.
#   LISA: convenção do GeoDa (Anselin, 1995): alto-alto vermelho,
#         baixo-baixo azul, baixo-alto azul claro, alto-baixo rosa.
# VERSÃO 4: mais contraste entre os vermelhos (laranja, magenta,
#           vinho) com degraus claros de luminosidade.
# VERSÃO 3: paleta revista. Incidência sempre em cores quentes
#           (laranja a vermelho) e condição favorável em roxo;
#           LISA com a mesma lógica (incidência alta = quente).
# VERSÃO 2: legendas sem seta Unicode (aviso no PDF),
# "Sem vizinhos" visível na legenda e rodapé corrigido.
#
# Não altera as bases anteriores.
# ============================================================

executar_etapa84 <- function(n_perm = 499, semente = 2026) {

  pacotes <- c("dplyr", "tidyr", "tibble", "sf",
               "ggplot2", "patchwork")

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

  arquivos <- c(
    etapa83 = file.path(pasta, "br_83_mapas_incidencia.rds"),
    etapa56 = file.path(pasta, "br_56_estratificadores_referencia_2022.rds"),
    municipios = file.path(pasta_malha, "geobr_municipios_2022.rds"),
    ufs = file.path(pasta_malha, "geobr_ufs_2020.rds"),
    vizinhos = file.path(pasta_malha, "vizinhos_rainha_municipios_2022.rds")
  )

  if (any(!file.exists(arquivos))) {
    stop("Arquivos não encontrados (rode a etapa 83 antes):\n",
         paste(arquivos[!file.exists(arquivos)], collapse = "\n"))
  }

  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }

  # ----------------------------------------------------------
  message("1/7 — Lendo incidência, indicadores e vizinhança...")
  # ----------------------------------------------------------

  etapa83 <- readRDS(arquivos[["etapa83"]])
  etapa56 <- readRDS(arquivos[["etapa56"]])
  viz <- readRDS(arquivos[["vizinhos"]])

  incidencia <- etapa83$taxas_municipais |>
    filter(periodo == "2022–2025") |>
    transmute(codigo_ibge = as.character(codigo_ibge),
              taxa = taxa_eb_local)

  indicadores <- etapa56$atribuicao_municipal |>
    transmute(codigo_ibge = as.character(codigo_ibge),
              estratificador, valor_2022)

  # sinal = +1: valor maior é condição mais favorável
  # sinal = -1: valor maior é condição menos favorável
  orientacao <- tibble::tribble(
    ~estratificador,              ~sinal, ~painel, ~rotulo,                         ~nota_t3,
    "Renda",                      1,      "A",     "Renda per capita",              "T3 = menor renda",
    "Escolaridade",               1,      "B",     "Escolaridade",                  "T3 = menor escolaridade",
    "Privação de esgotamento",   -1,      "C",     "Privação de esgotamento",       "T3 = maior privação",
    "Privação de coleta de lixo",-1,      "D",     "Privação de coleta de lixo",    "T3 = maior privação",
    "Privação de água",          -1,      NA,      "Privação de água",              "T3 = maior privação",
    "Densidade demográfica",      1,      NA,      "Densidade demográfica",         "T3 = menor densidade"
  )

  # Tudo alinhado à ordem da malha (mesma ordem dos vizinhos)
  base <- tibble::tibble(codigo_ibge = viz$chave) |>
    left_join(incidencia, by = "codigo_ibge")

  if (anyNA(base$taxa)) {
    stop("Municípios da malha sem incidência da etapa 83.")
  }

  largo <- indicadores |>
    tidyr::pivot_wider(names_from = estratificador,
                       values_from = valor_2022)

  base <- base |> left_join(largo, by = "codigo_ibge")

  for (e in orientacao$estratificador) {
    if (anyNA(base[[e]])) {
      stop("Valores ausentes no estratificador: ", e)
    }
  }

  n <- nrow(base)
  nb <- viz$nb
  tem_vizinho <- vapply(nb, function(j) any(j > 0), logical(1))
  k <- vapply(nb, function(j) sum(j > 0), integer(1))

  # Defasagem espacial (média dos vizinhos)
  defasar <- function(z) {
    vapply(seq_len(n), function(i) {
      if (!tem_vizinho[i]) NA_real_ else mean(z[nb[[i]]])
    }, numeric(1))
  }

  padronizar <- function(x) (x - mean(x)) / sd(x)

  # Incidência em log para reduzir a assimetria no Moran
  z_inc <- padronizar(log1p(base$taxa))
  lag_inc <- defasar(z_inc)

  # ----------------------------------------------------------
  message("2/7 — Classificação bivariada em tercis...")
  # ----------------------------------------------------------

  # Tercis de municípios (empates distribuídos pela ordem)
  tercil_inc <- dplyr::ntile(base$taxa, 3)

  # Paleta bivariada 3 x 3, chave "social-incidência".
  # Paleta bivariada publicada "DkViolet" (Grossenbacher & Zehr,
  # 2019; incluída no pacote biscale), na lógica de Stevens (2015).
  # Chave "incidência-vulnerabilidade":
  #   1º índice = tercil de incidência (rampa vermelha)
  #   2º índice = tercil de vulnerabilidade (rampa azul)
  #   3-3 = violeta-escuro = incidência alta + vulnerabilidade alta
  paleta <- c(
    "1-1" = "#CABED0", "2-1" = "#BC7C8F", "3-1" = "#AE3A4E",
    "1-2" = "#89A1C8", "2-2" = "#806A8A", "3-2" = "#77324C",
    "1-3" = "#4885C1", "2-3" = "#435786", "3-3" = "#3F2949"
  )

  bivariada <- lapply(orientacao$estratificador, function(e) {
    s <- orientacao$sinal[orientacao$estratificador == e]
    tibble::tibble(
      codigo_ibge = base$codigo_ibge,
      estratificador = e,
      # Vulnerabilidade: T1 = condição mais favorável,
      # T3 = condição mais desfavorável (pior)
      tercil_social = dplyr::ntile(-s * base[[e]], 3),
      tercil_incidencia = tercil_inc,
      classe = paste(tercil_incidencia, tercil_social, sep = "-")
    )
  }) |>
    bind_rows()

  # Distribuição dos municípios nas 9 células
  tabela_bivariada <- bivariada |>
    count(estratificador, tercil_social, tercil_incidencia,
          name = "municipios") |>
    group_by(estratificador, tercil_social) |>
    mutate(pct_no_tercil_social = round(100 * municipios / sum(municipios), 1)) |>
    ungroup()

  # ----------------------------------------------------------
  message("3/7 — Moran global bivariado (", n_perm, " permutações)...")
  # ----------------------------------------------------------

  set.seed(semente)

  moran_global <- lapply(orientacao$estratificador, function(e) {
    s <- orientacao$sinal[orientacao$estratificador == e]
    z_soc <- padronizar(s * base[[e]])
    ok <- tem_vizinho
    obs <- sum(z_soc[ok] * lag_inc[ok]) / sum(ok)
    sim <- vapply(seq_len(n_perm), function(p) {
      lag_p <- defasar(sample(z_inc))
      sum(z_soc[ok] * lag_p[ok]) / sum(ok)
    }, numeric(1))
    tibble::tibble(
      estratificador = e,
      moran_bivariado = obs,
      esperado_sim = mean(sim),
      z = (obs - mean(sim)) / sd(sim),
      p_pseudo = (sum(abs(sim) >= abs(obs)) + 1) / (n_perm + 1)
    )
  }) |>
    bind_rows()

  # ----------------------------------------------------------
  message("4/7 — LISA bivariado nos quatro painéis...")
  # ----------------------------------------------------------

  # Permutação condicional: o valor do município fica fixo e
  # os vizinhos são sorteados entre os demais municípios.
  rotulos_lisa <- c(
    "Favorecido / incidência alta ao redor",
    "Desfavorecido / incidência baixa ao redor",
    "Favorecido / incidência baixa ao redor",
    "Desfavorecido / incidência alta ao redor",
    "Não significativo (p ≥ 0,05)",
    "Sem vizinhos"
  )

  # Mesma lógica da Figura 2: incidência alta ao redor em
  # cores quentes; incidência baixa ao redor em roxos.
  # Ordem: fav/alta, desf/baixa, fav/baixa, desf/alta, n.s., sem viz.
  # Maior desigualdade observada (favorecido com incidência
  # alta ao redor) = vinho, a cor mais escura.
  # Convenção GeoDa (Anselin, 1995), com o eixo x = condição
  # favorável e y = incidência ao redor:
  # alto-alto vermelho, baixo-baixo azul, alto-baixo rosa,
  # baixo-alto azul claro, não significativo cinza-claro.
  cores_lisa <- c("#e31a1c", "#1f78b4", "#fb9a99",
                  "#a6cee3", "#eeeeee", "#000000")
  names(cores_lisa) <- rotulos_lisa

  lisa <- lapply(orientacao$estratificador[!is.na(orientacao$painel)],
                 function(e) {
    s <- orientacao$sinal[orientacao$estratificador == e]
    z_soc <- padronizar(s * base[[e]])
    I_obs <- z_soc * lag_inc

    p <- rep(NA_real_, n)
    for (i in which(tem_vizinho)) {
      pool <- z_inc[-i]
      lags <- colMeans(matrix(
        sample(pool, k[i] * n_perm, replace = TRUE),
        nrow = k[i]
      ))
      p[i] <- (sum(abs(z_soc[i] * lags) >= abs(I_obs[i])) + 1) /
        (n_perm + 1)
    }

    categoria <- dplyr::case_when(
      !tem_vizinho ~ rotulos_lisa[6],
      p >= 0.05 ~ rotulos_lisa[5],
      z_soc > 0 & lag_inc > 0 ~ rotulos_lisa[1],
      z_soc < 0 & lag_inc < 0 ~ rotulos_lisa[2],
      z_soc > 0 & lag_inc < 0 ~ rotulos_lisa[3],
      TRUE ~ rotulos_lisa[4]
    )

    tibble::tibble(
      codigo_ibge = base$codigo_ibge,
      estratificador = e,
      I_local = I_obs,
      p_pseudo = p,
      categoria = factor(categoria, levels = rotulos_lisa)
    )
  }) |>
    bind_rows()

  tabela_lisa <- lisa |>
    count(estratificador, categoria, name = "municipios", .drop = FALSE) |>
    group_by(estratificador) |>
    mutate(percentual = round(100 * municipios / sum(municipios), 1)) |>
    ungroup()

  # ----------------------------------------------------------
  message("5/7 — Preparando a geometria...")
  # ----------------------------------------------------------

  crs_br <- 5880

  municipios <- readRDS(arquivos[["municipios"]]) |>
    mutate(cod7 = as.character(code_muni), cod6 = substr(cod7, 1, 6))

  chave <- if (all(nchar(base$codigo_ibge) == 6)) "cod6" else "cod7"
  municipios$codigo_ibge <- municipios[[chave]]

  municipios <- municipios |>
    select(codigo_ibge) |>
    sf::st_transform(crs_br) |>
    sf::st_simplify(preserveTopology = TRUE, dTolerance = 1000)

  ufs <- readRDS(arquivos[["ufs"]]) |>
    sf::st_transform(crs_br) |>
    sf::st_simplify(preserveTopology = TRUE, dTolerance = 1000)

  moldura <- sf::st_bbox(
    c(xmin = -74.2, xmax = -34.6, ymin = -33.9, ymax = 5.4),
    crs = sf::st_crs(4674)
  ) |>
    sf::st_as_sfc() |>
    sf::st_transform(crs_br) |>
    sf::st_bbox()

  tema_mapa <- theme_void(base_size = 9) +
    theme(
      plot.title = element_text(face = "bold", hjust = 0),
      plot.subtitle = element_text(size = 7.5, hjust = 0,
                                   color = "grey30"),
      plot.margin = margin(2, 2, 2, 2)
    )

  enquadrar <- coord_sf(xlim = moldura[c("xmin", "xmax")],
                        ylim = moldura[c("ymin", "ymax")],
                        expand = FALSE, datum = NA)

  # ----------------------------------------------------------
  message("6/7 — Montando as figuras...")
  # ----------------------------------------------------------

  paineis <- orientacao |> filter(!is.na(painel)) |> arrange(painel)

  mapa_bivariado <- function(e) {
    info <- paineis[paineis$estratificador == e, ]
    dados <- municipios |>
      left_join(bivariada |> filter(estratificador == e),
                by = "codigo_ibge")
    ggplot() +
      geom_sf(data = dados, aes(fill = classe), color = NA) +
      geom_sf(data = ufs, fill = NA, color = "grey20", linewidth = 0.2) +
      scale_fill_manual(values = paleta, guide = "none") +
      enquadrar +
      labs(title = paste0(info$painel, ". ", info$rotulo),
           subtitle = info$nota_t3) +
      tema_mapa
  }

  # x = vulnerabilidade, y = incidência; classe = "incidência-vulnerab."
  legenda_df <- expand.grid(x = 1:3, y = 1:3) |>
    mutate(classe = paste(y, x, sep = "-"))

  legenda <- ggplot(legenda_df, aes(x, y, fill = classe)) +
    geom_tile(color = "white", linewidth = 0.4) +
    scale_fill_manual(values = paleta, guide = "none") +
    scale_x_continuous(breaks = 1:3, labels = c("T1", "T2", "T3")) +
    scale_y_continuous(breaks = 1:3, labels = c("T1", "T2", "T3")) +
    labs(x = "Vulnerabilidade socioambiental\n(T1 baixa a T3 alta)",
         y = "Incidência\n(T1 baixa a T3 alta)") +
    coord_fixed() +
    theme_minimal(base_size = 7) +
    theme(panel.grid = element_blank(),
          axis.title = element_text(size = 7),
          axis.text = element_text(size = 6))

  mapas_bv <- lapply(paineis$estratificador, mapa_bivariado)

  legenda_coluna <- plot_spacer() / legenda / plot_spacer() +
    plot_layout(heights = c(1, 1.2, 1))

  figura2 <- (((mapas_bv[[1]] | mapas_bv[[2]]) /
                 (mapas_bv[[3]] | mapas_bv[[4]])) | legenda_coluna) +
    plot_layout(widths = c(5, 1.3)) +
    plot_annotation(
      caption = paste(
        "Incidência: média anual 2022–2025 por 100 mil hab., Bayes empírico local.",
        "Indicadores socioambientais: Censo 2022. Tercis de municípios.",
        "Fonte: SINAN; população RIPSA/CGIAE/SVSA; IBGE; malhas geobr.",
        sep = "\n"
      ),
      theme = theme(plot.caption = element_text(size = 7, hjust = 0))
    )

  mapa_lisa <- function(e) {
    info <- paineis[paineis$estratificador == e, ]
    dados <- municipios |>
      left_join(lisa |> filter(estratificador == e), by = "codigo_ibge")
    ggplot() +
      geom_sf(data = dados, aes(fill = categoria), color = NA) +
      geom_sf(data = ufs, fill = NA, color = "grey20", linewidth = 0.2) +
      scale_fill_manual(values = cores_lisa, drop = FALSE,
                        name = "LISA bivariado") +
      enquadrar +
      labs(title = paste0(info$painel, ". ", info$rotulo),
           subtitle = info$nota_t3) +
      tema_mapa +
      theme(legend.title = element_text(size = 8),
            legend.text = element_text(size = 7))
  }

  mapas_lisa <- lapply(paineis$estratificador, mapa_lisa)

  figura_s <- ((mapas_lisa[[1]] | mapas_lisa[[2]]) /
                 (mapas_lisa[[3]] | mapas_lisa[[4]])) +
    plot_layout(guides = "collect") +
    plot_annotation(
      caption = paste(
        "LISA bivariado: condição socioambiental do município x incidência média dos vizinhos\n",
        "(contiguidade rainha; ", n_perm, " permutações condicionais; p < 0,05 sem correção).",
        sep = ""
      ),
      theme = theme(plot.caption = element_text(size = 7, hjust = 0))
    ) &
    theme(legend.position = "right")

  # ----------------------------------------------------------
  message("7/7 — Salvando figuras e tabelas...")
  # ----------------------------------------------------------

  dir.create(pasta_mapas, recursive = TRUE, showWarnings = FALSE)
  dir.create(relatorios, recursive = TRUE, showWarnings = FALSE)

  ggsave(file.path(pasta_mapas, "br_84_figura2_mapas_bivariados.png"),
         figura2, width = 20, height = 17, units = "cm", dpi = 300,
         bg = "white")
  ggsave(file.path(pasta_mapas, "br_84_figura2_mapas_bivariados.pdf"),
         figura2, width = 20, height = 17, units = "cm")
  ggsave(file.path(pasta_mapas, "br_84_suplementar_lisa_bivariado.png"),
         figura_s, width = 22, height = 17, units = "cm", dpi = 300,
         bg = "white")
  ggsave(file.path(pasta_mapas, "br_84_suplementar_lisa_bivariado.pdf"),
         figura_s, width = 22, height = 17, units = "cm")

  # TIFF para a PLOS ONE: 300 dpi, LZW, no máximo 19 x 22,2 cm
  # (limite da revista: 2250 x 2625 px). Mantém a proporção.
  salvar_tiff <- function(arquivo, fig, w, h) {
    w2 <- min(w, 19); h2 <- h * w2 / w
    if (h2 > 22.2) { h2 <- 22.2; w2 <- w * h2 / h }
    ggsave(arquivo, fig, width = w2, height = h2, units = "cm",
           dpi = 300, device = "tiff", compression = "lzw", bg = "white")
  }
  salvar_tiff(file.path(pasta_mapas, "br_84_figura2_mapas_bivariados.tif"),
              figura2, 20, 17)
  salvar_tiff(file.path(pasta_mapas, "br_84_suplementar_lisa_bivariado.tif"),
              figura_s, 22, 17)

  notas <- c(
    "Incidência: média anual 2022–2025, Bayes empírico local (etapa 83).",
    "Indicadores: referência de 2022 (etapa 56).",
    "Eixo social como vulnerabilidade: T1 = mais favorável, T3 = mais desfavorável.",
    "Figura 2: paleta DkViolet (Grossenbacher & Zehr, 2019; biscale).",
    "LISA: cores na convenção do GeoDa (Anselin, 1995).",
    "Privações invertidas: menor privação = condição mais favorável.",
    "Tercis de municípios; empates distribuídos pela ordem (ntile).",
    "Moran bivariado: indicador padronizado x defasagem da log-incidência.",
    "Vizinhança: contiguidade rainha, média simples dos vizinhos.",
    "LISA: permutação condicional com reposição; p < 0,05 sem correção.",
    "Municípios sem vizinhos ficam fora do Moran e do LISA.",
    "Associação ecológica entre municípios; não inferir para indivíduos.",
    "Arquivos das etapas anteriores não foram alterados."
  )

  resultado <- list(
    bivariada = as.data.frame(bivariada),
    tabela_bivariada = as.data.frame(tabela_bivariada),
    moran_global = as.data.frame(moran_global),
    lisa = as.data.frame(lisa),
    tabela_lisa = as.data.frame(tabela_lisa),
    parametros = list(n_perm = n_perm, semente = semente),
    notas = notas
  )

  destino <- file.path(pasta, "br_84_mapas_bivariados.rds")
  saveRDS(resultado, destino, version = 2, compress = FALSE)

  if (!identical(resultado, readRDS(destino))) {
    stop("O arquivo salvo não corresponde ao resultado em memória.")
  }

  for (nome in c("tabela_bivariada", "moran_global", "tabela_lisa")) {
    write.csv2(resultado[[nome]],
               file.path(relatorios, paste0("br_84_", nome, ".csv")),
               row.names = FALSE, na = "", fileEncoding = "UTF-8")
  }

  writeLines(notas, file.path(pasta, "br_84_notas_metodologicas.txt"))

  cat("\nMORAN GLOBAL BIVARIADO (CONDIÇÃO FAVORÁVEL x INCIDÊNCIA AO REDOR)\n")
  mostrar(moran_global |> mutate(across(where(is.numeric), ~ round(.x, 3))))

  cat("\nLISA BIVARIADO — MUNICÍPIOS POR CATEGORIA\n")
  mostrar(tabela_lisa)

  cat("\nINCIDÊNCIA ALTA (T3) POR TERCIL DE VULNERABILIDADE (1 = MENOR, 3 = MAIOR)\n")
  mostrar(
    tabela_bivariada |>
      filter(tercil_incidencia == 3) |>
      select(estratificador, tercil_social, municipios, pct_no_tercil_social)
  )

  message(
    "\nEtapa 84 concluída.",
    "\nFiguras salvas em: ", pasta_mapas, " (PNG, PDF e TIFF)",
    "\nNa PLOS: mapas bivariados = Fig 4; LISA = S1 Fig.",
    "\nPara abrir: shell.exec(normalizePath(\"",
    file.path(pasta_mapas, "br_84_figura2_mapas_bivariados.png"), "\"))"
  )

  invisible(resultado)
}

resultados84 <- executar_etapa84()
