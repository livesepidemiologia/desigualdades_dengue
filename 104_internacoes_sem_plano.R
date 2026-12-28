# ============================================================
# 104. Internações por dengue na população sem plano de saúde
#
# O SIH registra só internações pagas pelo SUS. Aqui o denominador
# passa a ser a população sem plano (população menos vínculos da ANS
# em junho). O resultado é comparado ao da população total.
#
# Premissas: a ANS conta vínculos, então a cobertura é limitada a 80%
# (poucos municípios passam disso); município sem registro na ANS
# recebe zero. Supõe que quem tem plano não interna pelo SUS, o que é
# um cenário extremo: o valor real fica entre os dois denominadores.
#
# Usa as etapas 95, 101, 102 e 103. O que demora fica salvo em disco.
# ============================================================

executar_etapa104 <- function(n_boot = 500, semente = 2026, limite = 0.80,
                              refazer = FALSE) {

  for (p in c("dplyr", "tidyr", "tibble", "glmmTMB")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages(library(dplyr))
  largura <- options(width = 200)
  on.exit(options(largura), add = TRUE)
  mostrar <- function(x) print(as.data.frame(x), row.names = FALSE)
  fmt <- function(x, li, ls, d = 1) {
    sprintf(paste0("%.", d, "f [%.", d, "f; %.", d, "f]"), x, li, ls)
  }

  pasta_sl <- "dados_tratados/serie_longa"
  pasta_tab <- "resultados/tabelas"
  pasta_cache <- file.path(pasta_sl, "etapa104_cache")
  dir.create(pasta_tab, showWarnings = FALSE, recursive = TRUE)
  dir.create(pasta_cache, showWarnings = FALSE, recursive = TRUE)
  arq <- c(
    painel = file.path(pasta_sl, "br_101_painel_corrigido_2014_2025.rds"),
    e102 = file.path(pasta_sl, "br_102_internacoes_deteccao_porte.rds"),
    ans = file.path(pasta_sl, "br_103_beneficiarios_ans.rds"),
    sih = "dados_tratados/integracao_nacional/br_95_sih_dengue.rds"
  )
  if (any(!file.exists(arq))) {
    stop("Faltam arquivos:\n", paste(arq[!file.exists(arq)], collapse = "\n"))
  }

  regioes <- c("Sudeste", "Norte", "Nordeste", "Sul", "Centro-Oeste")
  orientacao <- tibble::tribble(
    ~estratificador,              ~sinal,
    "Renda",                       1,
    "Escolaridade",                1,
    "Privação de água",           -1,
    "Privação de esgotamento",    -1,
    "Privação de coleta de lixo", -1
  )

  # ==========================================================
  message("1. Painel com internações e cobertura de planos...")
  # ==========================================================
  corrigir <- function(x) {
    case_when(substr(x, 1, 2) == "53" ~ "530010", x == "510183" ~ "510792", TRUE ~ x)
  }
  e101 <- readRDS(arq[["painel"]])
  estrat <- e101$estratificadores
  sih <- readRDS(arq[["sih"]])
  if (length(sih$competencias_falhas) > 0) stop("Faltam competências no SIH; rode a etapa 95.")
  int <- sih$municipal |>
    group_by(cod6 = corrigir(cod6), ano) |>
    summarise(internacoes = sum(internacoes), .groups = "drop")
  ans <- readRDS(arq[["ans"]])$beneficiarios |>
    group_by(cod6 = corrigir(cod6), ano) |>
    summarise(vinculos = sum(beneficiarios), .groups = "drop")
  painel <- e101$painel |>
    mutate(cod6 = substr(codigo_ibge, 1, 6)) |>
    left_join(int, by = c("cod6", "ano")) |>
    left_join(ans, by = c("cod6", "ano")) |>
    mutate(internacoes = coalesce(internacoes, 0L),
           cobertura_bruta = coalesce(vinculos, 0) / populacao,
           cobertura = pmin(cobertura_bruta, limite),
           pop_sem_plano = populacao * (1 - cobertura),
           periodo = case_when(ano <= 2019 ~ "2014-2019", ano <= 2021 ~ "2020-2021",
                               TRUE ~ "2022-2025"))
  if (nrow(painel) != 66840 || any(painel$pop_sem_plano <= 0)) stop("Painel inválido.")
  message("   Município-anos com cobertura limitada a ", 100 * limite, "%: ",
          sum(painel$cobertura_bruta > limite))

  # ==========================================================
  # Funções (as mesmas da etapa 102)
  # ==========================================================
  ridit <- function(chave, pop) {
    o <- order(chave)
    ch <- chave[o]
    n <- length(ch)
    acum <- cumsum(pop[o])
    fim <- which(c(ch[-1] != ch[-n], TRUE))
    topo <- acum[fim]
    base <- c(0, topo[-length(topo)])
    r <- numeric(n)
    r[o] <- rep((base + topo) / 2 / acum[n], diff(c(0, fim)))
    r
  }
  # RII: exp(b) da regressão de Poisson log(taxa) = a + b * ridit
  rii <- function(casos, pop, r) {
    b <- c(log(sum(casos) / sum(pop)), 0)
    for (k in 1:50) {
      mu <- pop * exp(b[1] + b[2] * r)
      g <- c(sum(casos - mu), sum((casos - mu) * r))
      h <- matrix(c(sum(mu), sum(mu * r), sum(mu * r), sum(mu * r^2)), 2)
      passo <- solve(h, g)
      b <- b + passo
      if (max(abs(passo)) < 1e-8) break
    }
    exp(b[2])
  }
  medidas <- function(casos, pop, chave, reg) {
    r <- ridit(chave, pop)
    w <- pop / sum(pop)
    y <- casos / pop
    mu <- sum(w * y)
    rb <- sum(w * r)
    cov_t <- sum(w * (y - mu) * (r - rb))
    W <- rowsum(w, reg)[, 1]
    ym <- rowsum(w * y, reg)[, 1] / W
    rm <- rowsum(w * r, reg)[, 1] / W
    cov_e <- sum(W * (ym - mu) * (rm - rb))
    c(SII = 1e5 * cov_t / sum(w * (r - rb)^2),
      RII = rii(casos, pop, r),
      CIX = 200 * cov_t / mu,
      entre = 200 * cov_e / mu,
      dentro = 200 * (cov_t - cov_e) / mu)
  }

  # ==========================================================
  message("\n2. SII, RII e CIX na população sem plano (B = ", n_boot, ")...")
  # ==========================================================
  arq_m <- file.path(pasta_cache, sprintf("medidas_B%d_s%d.rds", n_boot, semente))
  if (file.exists(arq_m) && !refazer) {
    med <- readRDS(arq_m)
    message("   lida do disco")
  } else {
    set.seed(semente)
    med <- list()
    for (e in orientacao$estratificador) {
      sinal <- orientacao$sinal[orientacao$estratificador == e]
      de <- painel |>
        inner_join(estrat |> filter(estratificador == e) |>
                     transmute(codigo_ibge, censo_ref, chave = sinal * valor),
                   by = c("codigo_ibge", "censo_ref"))
      for (a in 2014:2025) {
        d <- de[de$ano == a, ]
        reg <- match(d$regiao, regioes)
        obs <- medidas(d$internacoes, d$pop_sem_plano, d$chave, reg)
        bt <- vapply(seq_len(n_boot), function(b) {
          i <- sample.int(nrow(d), replace = TRUE)
          medidas(d$internacoes[i], d$pop_sem_plano[i], d$chave[i], reg[i])
        }, numeric(5))
        ic <- apply(bt, 1, quantile, c(.025, .975))
        med[[length(med) + 1]] <- tibble::tibble(
          estratificador = e, ano = a, medida = names(obs),
          valor = unname(obs), li = ic[1, ], ls = ic[2, ])
      }
      message("   ", e, " concluído")
    }
    med <- bind_rows(med)
    saveRDS(med, arq_m)
  }

  # ==========================================================
  message("\n3. Modelos ajustados (5 no total)...")
  # ==========================================================
  grupos <- estrat |>
    inner_join(orientacao, by = "estratificador") |>
    group_by(estratificador, censo_ref) |>
    mutate(grupo_num = dplyr::ntile(sinal * valor, 5)) |>
    ungroup() |>
    select(codigo_ibge, estratificador, censo_ref, grupo_num)
  mod <- list()
  for (j in seq_along(orientacao$estratificador)) {
    e <- orientacao$estratificador[j]
    cache <- file.path(pasta_cache, sprintf("m%d.rds", j))
    ini <- Sys.time()
    r <- if (file.exists(cache) && !refazer) readRDS(cache) else NULL
    if (is.null(r) || r$convergencia[1] != 0 || !r$hessiana_ok[1]) {
      d <- painel |>
        inner_join(grupos |> filter(estratificador == e),
                   by = c("codigo_ibge", "censo_ref")) |>
        mutate(grupo = factor(paste0("G", grupo_num), levels = paste0("G", 1:5)),
               municipio = factor(codigo_ibge), ano_fator = factor(ano),
               regiao = factor(regiao, levels = regioes),
               log_pop = log(pop_sem_plano))
      m <- glmmTMB::glmmTMB(
        internacoes ~ grupo + regiao * ano_fator + offset(log_pop) + (1 | municipio),
        data = d, family = glmmTMB::nbinom2(link = "log"),
        dispformula = ~ ano_fator + regiao, sparseX = c(cond = TRUE, disp = TRUE),
        control = glmmTMB::glmmTMBControl(optCtrl = list(iter.max = 3000, eval.max = 3000)))
      co <- summary(m)$coefficients$cond
      k <- grep("^grupo", rownames(co))
      r <- tibble::tibble(estratificador = e, termo = rownames(co)[k],
                          irr = exp(co[k, 1]), li = exp(co[k, 1] - 1.96 * co[k, 2]),
                          ls = exp(co[k, 1] + 1.96 * co[k, 2]), p = co[k, 4],
                          convergencia = m$fit$convergence,
                          hessiana_ok = isTRUE(m$sdr$pdHess))
      saveRDS(r, cache)
      rm(m, d); invisible(gc())
    }
    mod[[j]] <- r
    message(sprintf("   %d/5  %-27s (%.1f min)", j, e,
                    as.numeric(difftime(Sys.time(), ini, units = "mins"))))
  }
  mod <- bind_rows(mod)

  # ==========================================================
  # Taxas por quintil. Os casos são reduzidos na mesma proporção da
  # cobertura, supondo notificação igual com e sem plano.
  # ==========================================================
  quintis <- painel |>
    inner_join(grupos, by = c("codigo_ibge", "censo_ref"),
               relationship = "many-to-many") |>
    group_by(estratificador, periodo, grupo = paste0("G", grupo_num)) |>
    summarise(
      cobertura_pct = 100 * sum(populacao - pop_sem_plano) / sum(populacao),
      int_100mil_total = 1e5 * sum(internacoes) / sum(populacao),
      int_100mil_sem_plano = 1e5 * sum(internacoes) / sum(pop_sem_plano),
      int_100casos_total = 100 * sum(internacoes) / sum(casos),
      int_100casos_sem_plano = 100 * sum(internacoes) / sum(casos * (1 - cobertura)),
      .groups = "drop")

  saveRDS(list(medidas = med, modelos = mod, quintis = quintis,
               parametros = list(n_boot = n_boot, semente = semente, limite = limite)),
          file.path(pasta_sl, "br_104_internacoes_sem_plano.rds"))
  salvar <- function(x, nome) {
    write.csv2(x, file.path(pasta_tab, nome), row.names = FALSE, fileEncoding = "UTF-8")
  }
  salvar(med, "br_104_internacoes_sem_plano_medidas.csv")
  salvar(mod, "br_104_internacoes_sem_plano_modelos.csv")
  salvar(quintis, "br_104_internacoes_sem_plano_quintis.csv")

  # ==========================================================
  # Resultados na tela
  # ==========================================================
  ref <- readRDS(arq[["e102"]])
  message("\n===== RESULTADOS =====")
  message("\n1) Cobertura e internações, G1 (pior) e G5 (melhor)")
  mostrar(quintis |> filter(grupo %in% c("G1", "G5")) |>
            mutate(across(where(is.numeric), ~ round(.x, 1))))
  message("\n2) CIX x 100 das internações: população total e sem plano")
  mostrar(bind_rows(ref$medidas_internacoes |> mutate(base = "total"),
                    med |> mutate(base = "sem_plano")) |>
            filter(medida %in% c("CIX", "dentro")) |>
            mutate(txt = fmt(valor, li, ls)) |>
            select(estratificador, ano, medida, base, txt) |>
            tidyr::pivot_wider(names_from = c(medida, base), values_from = txt))
  message("\n3) IRR ajustada do G5 nas internações")
  mostrar(ref$modelos |>
            filter(modelo == "int_ajustado", termo == "grupoG5") |>
            transmute(estratificador, total = fmt(irr, li, ls, 2)) |>
            left_join(mod |> filter(termo == "grupoG5") |>
                        transmute(estratificador, sem_plano = fmt(irr, li, ls, 2)),
                      by = "estratificador"))
  message("\nModelos convergidos: ",
          sum(mod$convergencia[mod$termo == "grupoG5"] == 0 &
                mod$hessiana_ok[mod$termo == "grupoG5"]), " de 5")
  message("Pronto. Os resultados estão em ", pasta_tab, " (arquivos br_104_*).")
  invisible(NULL)
}

executar_etapa104()
