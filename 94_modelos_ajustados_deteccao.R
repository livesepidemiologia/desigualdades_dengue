# ============================================================
# 94 — O gradiente socioambiental persiste quando se considera
#      a capacidade de investigação da vigilância?
# Brasil, 2022–2025 | painel município-ano (n = 22.280)
#
# Indicador de detecção: % de notificações inconclusivas no
# município (2022–2025, etapa 93), em tercis. Municípios com
# menos de 10 casos com critério informado formam um estrato
# próprio ("instável").
#
# Modelos (binomial negativo misto, offset log população,
# intercepto aleatório por município):
#   M1  grupo + região × ano                  (referência, como a Table 4)
#   M2  M1 + tercil de inconclusivos          (ajuste pela detecção)
#   M3  M1 estratificado por tercil           (gradiente dentro de cada estrato)
#
# Indicadores: renda, escolaridade, privação de água e de coleta de lixo
# (os quatro com tendência significativa na Table 4).
# Só lê bases existentes. Tempo estimado: 10 a 30 minutos.
# ============================================================

executar_etapa94 <- function() {

  pacotes <- c("dplyr", "tidyr", "tibble", "glmmTMB")
  faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltantes) > 0) stop("Instale: ", paste(faltantes, collapse = ", "))
  suppressPackageStartupMessages({ library(dplyr); library(glmmTMB) })

  pasta <- "dados_tratados/integracao_nacional"
  relatorios <- "resultados/tabelas"
  dir.create(relatorios, showWarnings = FALSE, recursive = TRUE)

  arq <- c(
    e59 = file.path(pasta, "br_59_sensibilidade_municipios_sem_registros.rds"),
    e56 = file.path(pasta, "br_56_estratificadores_referencia_2022.rds"),
    e93 = file.path(pasta, "br_93_indicadores_deteccao.rds")
  )
  if (any(!file.exists(arq))) stop("Faltam arquivos:\n", paste(arq[!file.exists(arq)], collapse = "\n"))

  mostrar <- function(x, n = 60) print(tibble::as_tibble(x), n = n, width = Inf)

  # ----------------------------------------------------------
  message("1/5 — Painel município-ano...")
  # ----------------------------------------------------------
  painel <- readRDS(arq[["e59"]])$base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    transmute(codigo_ibge = as.character(codigo_ibge), ano = factor(ano),
              populacao, casos = as.numeric(casos_fonte_sensibilidade_59)) |>
    mutate(regiao = factor(case_when(
      substr(codigo_ibge, 1, 1) == "1" ~ "Norte",
      substr(codigo_ibge, 1, 1) == "2" ~ "Nordeste",
      substr(codigo_ibge, 1, 1) == "3" ~ "Sudeste",
      substr(codigo_ibge, 1, 1) == "4" ~ "Sul",
      substr(codigo_ibge, 1, 1) == "5" ~ "Centro-Oeste"
    ), levels = c("Sudeste", "Norte", "Nordeste", "Sul", "Centro-Oeste")))

  if (nrow(painel) != 22280) stop("O painel deveria ter 22.280 linhas.")

  # ----------------------------------------------------------
  message("2/5 — Quintis socioambientais (G1 = pior condição)...")
  # ----------------------------------------------------------
  orientacao <- tibble::tribble(
    ~estratificador,              ~sinal,
    "Renda",                       1,
    "Escolaridade",                1,
    "Privação de água",           -1,
    "Privação de coleta de lixo", -1
  )
  grupos <- readRDS(arq[["e56"]])$atribuicao_municipal |>
    transmute(codigo_ibge = as.character(codigo_ibge), estratificador, valor_2022) |>
    inner_join(orientacao, by = "estratificador") |>
    filter(codigo_ibge %in% painel$codigo_ibge) |>
    group_by(estratificador) |>
    mutate(grupo = factor(paste0("G", dplyr::ntile(sinal * valor_2022, 5)),
                          levels = paste0("G", 1:5))) |>
    ungroup() |>
    select(codigo_ibge, estratificador, grupo)

  # ----------------------------------------------------------
  message("3/5 — Estratos de capacidade de investigação...")
  # ----------------------------------------------------------
  det <- readRDS(arq[["e93"]])$municipio_periodo |>
    transmute(codigo_ibge = as.character(codigo_ibge), pct_inconcl, n_criterio)

  estaveis <- det$n_criterio >= 10
  cortes <- quantile(det$pct_inconcl[estaveis], c(1/3, 2/3), na.rm = TRUE)
  det <- det |>
    mutate(deteccao = case_when(
      n_criterio < 10 ~ "Instável (<10 casos)",
      pct_inconcl <= cortes[1] ~ "T1 menos inconclusivos",
      pct_inconcl <= cortes[2] ~ "T2 intermediário",
      TRUE ~ "T3 mais inconclusivos"
    ),
    deteccao = factor(deteccao, levels = c("T1 menos inconclusivos", "T2 intermediário",
                                           "T3 mais inconclusivos", "Instável (<10 casos)")))

  message("   Cortes dos tercis de % inconclusivos: ",
          round(cortes[1], 1), "% e ", round(cortes[2], 1), "%")
  mostrar(count(det, deteccao))

  # ----------------------------------------------------------
  message("4/5 — Ajustando os modelos (pode demorar)...")
  # ----------------------------------------------------------
  ajustar <- function(d, formula_fixa) {
    f <- as.formula(paste("casos ~", formula_fixa,
                          "+ offset(log(populacao)) + (1 | codigo_ibge)"))
    m <- tryCatch(
      glmmTMB(f, data = d, family = nbinom2, dispformula = ~ ano + regiao),
      error = function(e) NULL
    )
    if (is.null(m)) {
      m <- tryCatch(glmmTMB(f, data = d, family = nbinom2), error = function(e) NULL)
    }
    m
  }

  extrair <- function(m, rotulo) {
    if (is.null(m)) return(tibble::tibble(modelo = rotulo, grupo = NA, irr = NA,
                                          li = NA, ls = NA, convergiu = FALSE))
    cf <- summary(m)$coefficients$cond
    linhas <- grep("^grupoG[2-5]$", rownames(cf), value = TRUE)
    tibble::tibble(
      modelo = rotulo,
      grupo = sub("grupo", "", linhas),
      irr = exp(cf[linhas, "Estimate"]),
      li = exp(cf[linhas, "Estimate"] - 1.96 * cf[linhas, "Std. Error"]),
      ls = exp(cf[linhas, "Estimate"] + 1.96 * cf[linhas, "Std. Error"]),
      convergiu = isTRUE(m$sdr$pdHess)
    )
  }

  resultados <- list()
  for (est in orientacao$estratificador) {
    message("   ", est, "...")
    d <- painel |>
      inner_join(grupos |> filter(estratificador == est), by = "codigo_ibge") |>
      left_join(det |> select(codigo_ibge, deteccao), by = "codigo_ibge") |>
      mutate(deteccao = coalesce(deteccao, factor("Instável (<10 casos)",
                                                  levels = levels(det$deteccao))))

    m1 <- ajustar(d, "grupo + regiao * ano")
    m2 <- ajustar(d, "grupo + regiao * ano + deteccao")
    res <- bind_rows(extrair(m1, "M1 ajustado (região × ano)"),
                     extrair(m2, "M2 = M1 + detecção"))

    for (nv in levels(d$deteccao)[1:3]) {
      ds <- d |> filter(deteccao == nv)
      m3 <- ajustar(ds, "grupo + regiao + ano")
      res <- bind_rows(res, extrair(m3, paste("M3 estrato:", nv)) |>
                         mutate(municipios = n_distinct(ds$codigo_ibge)))
    }
    resultados[[est]] <- res |> mutate(estratificador = est, .before = 1)
  }
  tabela <- bind_rows(resultados)

  # ----------------------------------------------------------
  message("5/5 — Resultados")
  # ----------------------------------------------------------
  message("\nConfira: no M1, renda G5 deve ficar perto de 2,91 (Table 4).")
  message("Se o IRR cair do M1 para o M2, parte do gradiente se deve à detecção.")
  message("Se o gradiente se mantiver dentro dos estratos (M3), ele não se explica só pela detecção.\n")

  mostrar(tabela |>
            filter(grupo == "G5") |>
            mutate(across(c(irr, li, ls), ~ round(.x, 2))) |>
            select(estratificador, modelo, irr, li, ls, convergiu, any_of("municipios")))

  saveRDS(list(tabela = tabela, cortes_inconclusivos = cortes, estratos = count(det, deteccao)),
          file.path(pasta, "br_94_modelos_deteccao.rds"))
  write.csv2(tabela, file.path(relatorios, "br_94_modelos_deteccao.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")

  message("\nPronto. Copie toda a saída do console e envie no chat.")
  invisible(tabela)
}

resultado94 <- executar_etapa94()
