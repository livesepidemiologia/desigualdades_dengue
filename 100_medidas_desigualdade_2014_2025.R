# ============================================================
# 100 — Medidas-resumo de desigualdade, série 2014–2025
# Mesmos métodos da etapa 82 (versão em uso no manuscrito):
#   ridit ponderado pela população do ano;
#   SII: regressão linear ponderada da taxa sobre o ridit;
#   RII: Poisson com offset log(população);
#   CIX: 2·cov ponderada(taxa, ridit)/média ×100;
#   IC 95%: bootstrap de municípios (percentis), B = 500.
# Estratificadores: Censo 2010 para 2014–2019; Censo 2022 para 2020–2025.
# Cenários:
#   S0  principal (todos os municípios, casos prováveis)
#   S2  sem ES, DF e municípios de MT sinalizados
#   S3  Censo 2022 para todos os anos (sensibilidade à troca de censo)
# Tendência: regressão ponderada pelo inverso da variância, 2014–2025
# e sem 2020–2021. Gera a figura da série (SII e CIX).
# ============================================================

executar_etapa100 <- function(n_boot = 500, semente = 2026) {

  for (p in c("dplyr", "tidyr", "tibble", "ggplot2")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages({ library(dplyr); library(ggplot2) })
  mostrar <- function(x, n = Inf) print(tibble::as_tibble(x), n = n, width = Inf)

  pasta_sl <- "dados_tratados/serie_longa"
  pasta_tab <- "resultados/tabelas"
  pasta_fig <- "resultados/figuras"
  dir.create(pasta_tab, showWarnings = FALSE, recursive = TRUE)
  dir.create(pasta_fig, showWarnings = FALSE, recursive = TRUE)

  e99 <- readRDS(file.path(pasta_sl, "br_99_painel_2014_2025.rds"))
  painel <- e99$painel
  estrat <- e99$estratificadores

  # ---- Funções (iguais às da etapa 82) -------------------------------
  rankear <- function(valor, pop, crescente) {
    chave <- if (crescente) valor else -valor
    o <- order(chave); v <- chave[o]; p <- pop[o]
    total <- sum(p); bloco <- match(v, unique(v))
    fim <- as.numeric(tapply(cumsum(p), bloco, max))
    tam <- as.numeric(tapply(p, bloco, sum))
    r_bloco <- (fim - tam / 2) / total
    r <- numeric(length(valor)); r[o] <- r_bloco[bloco]; r
  }
  calcular_cix <- function(casos, pop, r) {
    y <- casos / pop; w <- pop / sum(pop); mu <- sum(w * y)
    2 * sum(w * (y - mu) * (r - sum(w * r))) / mu
  }
  calcular_sii <- function(casos, pop, r) {
    y <- casos / pop * 1e5
    co <- lm.wfit(cbind(1, r), y, pop)$coefficients
    rii <- tryCatch({
      aj <- suppressWarnings(glm.fit(x = cbind(1, r), y = casos,
                                     offset = log(pop), family = poisson()))
      if (isTRUE(aj$converged)) exp(aj$coefficients[[2]]) else NA_real_
    }, error = function(e) NA_real_)
    c(sii = co[[2]], rii = rii)
  }

  orientacao <- tibble::tribble(
    ~estratificador,              ~crescente,
    "Renda",                      TRUE,
    "Escolaridade",               TRUE,
    "Privação de água",           FALSE,
    "Privação de esgotamento",    FALSE,
    "Privação de coleta de lixo", FALSE
  )

  sinalizados <- painel |>
    filter(uf == "32" | codigo_ibge %in% c("5300108", "5106240", "5107925")) |>
    distinct(codigo_ibge) |> pull()

  cenarios <- tibble::tribble(
    ~cenario, ~descricao,
    "S0", "Principal: todos os municípios; censo mais próximo",
    "S2", "Sem ES, DF e municípios de MT sinalizados",
    "S3", "Censo 2022 para todos os anos"
  )

  combinacoes <- tidyr::expand_grid(cenario = cenarios$cenario,
                                    estratificador = orientacao$estratificador,
                                    ano = 2014:2025)

  message("Calculando ", nrow(combinacoes), " combinações (B = ", n_boot,
          "). Pode levar de 20 a 60 minutos...")
  set.seed(semente)
  res <- vector("list", nrow(combinacoes))

  for (i in seq_len(nrow(combinacoes))) {
    cen <- combinacoes$cenario[i]; est <- combinacoes$estratificador[i]; a <- combinacoes$ano[i]
    censo <- if (cen == "S3") 2022L else if (a <= 2019) 2010L else 2022L
    cresc <- orientacao$crescente[orientacao$estratificador == est]

    d <- painel |> filter(ano == a) |>
      select(codigo_ibge, casos, populacao) |>
      inner_join(estrat |> filter(estratificador == est, censo_ref == censo) |>
                   select(codigo_ibge, valor), by = "codigo_ibge")
    if (cen == "S2") d <- d |> filter(!codigo_ibge %in% sinalizados)
    if (anyNA(d$valor)) stop("Valor ausente em ", est, " censo ", censo)

    r <- rankear(d$valor, d$populacao, cresc)
    s <- calcular_sii(d$casos, d$populacao, r)
    cix <- calcular_cix(d$casos, d$populacao, r)

    n <- nrow(d); sb <- rb <- cb <- numeric(n_boot)
    for (b in seq_len(n_boot)) {
      idx <- sample.int(n, n, replace = TRUE)
      r_b <- rankear(d$valor[idx], d$populacao[idx], cresc)
      s_b <- calcular_sii(d$casos[idx], d$populacao[idx], r_b)
      sb[b] <- s_b[["sii"]]; rb[b] <- s_b[["rii"]]
      cb[b] <- calcular_cix(d$casos[idx], d$populacao[idx], r_b)
    }
    q <- function(x, p) unname(quantile(x, p, na.rm = TRUE))

    res[[i]] <- tibble::tibble(
      cenario = cen, estratificador = est, ano = a, censo_ref = censo,
      municipios = n, casos = sum(d$casos), populacao = sum(d$populacao),
      sii = s[["sii"]], sii_ep = sd(sb), sii_li = q(sb, .025), sii_ls = q(sb, .975),
      rii = s[["rii"]], rii_li = q(rb, .025), rii_ls = q(rb, .975),
      cix_x100 = 100 * cix, cix_ep_x100 = 100 * sd(cb),
      cix_li_x100 = 100 * q(cb, .025), cix_ls_x100 = 100 * q(cb, .975)
    )
    if (i %% 12 == 0) message("   ", i, " de ", nrow(combinacoes))
  }
  medidas <- bind_rows(res)

  # ---- Conferência com a etapa 82 (2022–2025, S0) --------------------
  e82 <- file.path("dados_tratados/integracao_nacional", "br_82_medidas_resumo_desigualdade.rds")
  if (file.exists(e82)) {
    antigo <- readRDS(e82)$medidas |>
      filter(cenario == "S0") |>
      transmute(estratificador, ano, cix_82 = cix_x100, sii_82 = sii)
    message("\nConferência 2022–2025 com a etapa 82 (devem ser iguais ou muito próximos):")
    mostrar(medidas |> filter(cenario == "S0", ano >= 2022) |>
              inner_join(antigo, by = c("estratificador", "ano")) |>
              transmute(estratificador, ano,
                        cix = round(cix_x100, 1), cix_82 = round(cix_82, 1),
                        sii = round(sii), sii_82 = round(sii_82)))
  }

  # ---- Tendência -------------------------------------------------------
  tendencia <- function(y, ep, ano) {
    aj <- lm(y ~ ano, weights = 1 / ep^2)
    co <- summary(aj)$coefficients["ano", ]; gl <- aj$df.residual
    tibble::tibble(mudanca_anual = co[["Estimate"]],
                   li = co[["Estimate"]] - qt(.975, gl) * co[["Std. Error"]],
                   ls = co[["Estimate"]] + qt(.975, gl) * co[["Std. Error"]],
                   p_valor = co[["Pr(>|t|)"]])
  }
  mudanca <- bind_rows(
    medidas |> group_by(cenario, estratificador) |>
      group_modify(~ bind_rows(
        tendencia(.x$cix_x100, .x$cix_ep_x100, .x$ano) |> mutate(medida = "CIX x100/ano", .before = 1),
        tendencia(.x$sii, .x$sii_ep, .x$ano) |> mutate(medida = "SII/ano", .before = 1))) |>
      ungroup() |> mutate(periodo = "2014-2025"),
    medidas |> filter(!ano %in% 2020:2021) |> group_by(cenario, estratificador) |>
      group_modify(~ tendencia(.x$cix_x100, .x$cix_ep_x100, .x$ano) |>
                     mutate(medida = "CIX x100/ano", .before = 1)) |>
      ungroup() |> mutate(periodo = "sem 2020-2021")
  )

  # ---- Resultados ------------------------------------------------------
  message("\nCIX x100 por ano (S0) [IC 95%]:")
  mostrar(medidas |> filter(cenario == "S0") |>
            transmute(estratificador, ano,
                      cix = sprintf("%.1f [%.1f; %.1f]", cix_x100, cix_li_x100, cix_ls_x100)) |>
            tidyr::pivot_wider(names_from = estratificador, values_from = cix))

  message("\nSII por ano (S0), casos por 100 mil [IC 95%]:")
  mostrar(medidas |> filter(cenario == "S0") |>
            transmute(estratificador, ano,
                      sii = sprintf("%.0f [%.0f; %.0f]", sii, sii_li, sii_ls)) |>
            tidyr::pivot_wider(names_from = estratificador, values_from = sii))

  message("\nTendência do CIX (S0, S2, S3):")
  mostrar(mudanca |> filter(medida == "CIX x100/ano") |>
            mutate(across(c(mudanca_anual, li, ls), ~ round(.x, 2)),
                   p_valor = signif(p_valor, 2)) |>
            arrange(periodo, cenario, estratificador))

  message("\nAnos com CIX negativo e significativo (dengue concentrada nos vulneráveis), S0:")
  mostrar(medidas |> filter(cenario == "S0", cix_ls_x100 < 0) |>
            select(estratificador, ano, cix_x100, cix_li_x100, cix_ls_x100))

  # ---- Figura ----------------------------------------------------------
  fig_dados <- medidas |> filter(cenario == "S0") |>
    tidyr::pivot_longer(c(sii, cix_x100), names_to = "medida", values_to = "valor") |>
    mutate(li = if_else(medida == "sii", sii_li, cix_li_x100),
           ls = if_else(medida == "sii", sii_ls, cix_ls_x100),
           medida = factor(medida, c("sii", "cix_x100"),
                           c("A. SII (casos por 100 mil)", "B. CIX x 100")))
  g <- ggplot(fig_dados, aes(ano, valor, colour = estratificador)) +
    annotate("rect", xmin = 2019.5, xmax = 2021.5, ymin = -Inf, ymax = Inf,
             fill = "grey90", colour = NA) +
    geom_vline(xintercept = 2019.5, linetype = "dotted", colour = "grey40") +
    geom_hline(yintercept = 0, colour = "grey50") +
    geom_errorbar(aes(ymin = li, ymax = ls), width = 0.2,
                  position = position_dodge(width = 0.5)) +
    geom_point(position = position_dodge(width = 0.5), size = 1.6) +
    geom_line(position = position_dodge(width = 0.5), linewidth = 0.4) +
    facet_wrap(~ medida, ncol = 1, scales = "free_y") +
    scale_x_continuous(breaks = 2014:2025) +
    labs(x = NULL, y = NULL, colour = NULL,
         caption = "Área cinza: 2020–2021 (pandemia). Linha pontilhada: troca do Censo 2010 para o Censo 2022.") +
    theme_minimal(base_size = 11) +
    theme(legend.position = "bottom", panel.grid.minor = element_blank())
  ggsave(file.path(pasta_fig, "fig_serie_sii_cix_2014_2025.png"), g,
         width = 18, height = 18, units = "cm", dpi = 300, bg = "white")
  ggsave(file.path(pasta_fig, "fig_serie_sii_cix_2014_2025.tiff"), g,
         width = 18, height = 18, units = "cm", dpi = 300, compression = "lzw", bg = "white")

  saveRDS(list(medidas = medidas, mudanca = mudanca, cenarios = cenarios,
               sinalizados = sinalizados, parametros = list(n_boot = n_boot, semente = semente)),
          file.path(pasta_sl, "br_100_medidas_2014_2025.rds"))
  write.csv2(medidas, file.path(pasta_tab, "br_100_medidas_2014_2025.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")
  write.csv2(mudanca, file.path(pasta_tab, "br_100_tendencia_2014_2025.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")

  message("\nFigura salva em ", pasta_fig, "/fig_serie_sii_cix_2014_2025.png")
  message("Pronto. Copie a saída a partir de 'Conferência 2022–2025' e envie no chat.")
  invisible(medidas)
}

resultado100 <- executar_etapa100()
