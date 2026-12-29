# ============================================================
# 110. Internações por dengue (SIH/SUS), 2014-2025, versão final
#
# Usa o painel da etapa 106 (mesma população do artigo). Dois
# denominadores: população total e população sem plano de saúde
# (população menos vínculos da ANS; cobertura limitada a 80%).
# Medidas: SII, RII, CIX, parcelas entre e dentro das regiões, com
# bootstrap; e modelo binomial negativo misto ajustado por região e ano.
# Substitui as internações das etapas 102 e 104.
# ============================================================

executar_etapa110 <- function(n_boot = 500, semente = 2026, refazer = FALSE) {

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
  pasta_cache <- file.path(pasta_sl, "etapa110_cache")
  dir.create(pasta_cache, showWarnings = FALSE, recursive = TRUE)

  painel <- readRDS(file.path(pasta_sl, "br_106_analise_final.rds"))$painel |>
    mutate(pop_sem_plano = populacao * (1 - cobertura))
  estrat <- readRDS(file.path(pasta_sl, "br_101_painel_corrigido_2014_2025.rds"))$estratificadores
  stopifnot(nrow(painel) == 66840, all(painel$pop_sem_plano > 0))
  regioes <- c("Sudeste", "Norte", "Nordeste", "Sul", "Centro-Oeste")
  sinais <- c("Renda" = 1, "Escolaridade" = 1, "Privação de água" = -1,
              "Privação de esgotamento" = -1, "Privação de coleta de lixo" = -1)
  bases <- c(total = "populacao", sem_plano = "pop_sem_plano")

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

  message("1. SII, RII, CIX e decomposição (B = ", n_boot, ")...")
  arq_m <- file.path(pasta_cache, sprintf("medidas_B%d_s%d.rds", n_boot, semente))
  if (file.exists(arq_m) && !refazer) {
    med <- readRDS(arq_m)
  } else {
    set.seed(semente)
    med <- list()
    for (b0 in names(bases)) for (e in names(sinais)) {
      de <- painel |>
        inner_join(estrat |> filter(estratificador == e) |>
                     transmute(codigo_ibge, censo_ref, chave = sinais[[e]] * valor),
                   by = c("codigo_ibge", "censo_ref"))
      for (a in 2014:2025) {
        d <- de[de$ano == a, ]
        reg <- match(d$regiao, regioes)
        pp <- d[[bases[[b0]]]]
        obs <- medidas(d$internacoes, pp, d$chave, reg)
        bt <- vapply(seq_len(n_boot), function(b) {
          i <- sample.int(nrow(d), replace = TRUE)
          medidas(d$internacoes[i], pp[i], d$chave[i], reg[i])
        }, numeric(5))
        ic <- apply(bt, 1, quantile, c(.025, .975))
        med[[length(med) + 1]] <- tibble::tibble(
          base = b0, estratificador = e, ano = a, medida = names(obs),
          valor = unname(obs), li = ic[1, ], ls = ic[2, ])
      }
    }
    med <- bind_rows(med)
    saveRDS(med, arq_m)
  }

  message("2. Modelos ajustados (10 no total)...")
  mod <- list()
  for (b0 in names(bases)) for (j in seq_along(sinais)) {
    e <- names(sinais)[j]
    cache <- file.path(pasta_cache, sprintf("m%d_%s.rds", j, b0))
    ini <- Sys.time()
    r <- if (file.exists(cache) && !refazer) readRDS(cache) else NULL
    if (is.null(r) || r$convergencia[1] != 0 || !r$hessiana_ok[1]) {
      g <- estrat |>
        filter(estratificador == e) |>
        group_by(censo_ref) |>
        mutate(grupo = factor(paste0("G", dplyr::ntile(sinais[[e]] * valor, 5)),
                              levels = paste0("G", 1:5))) |>
        ungroup() |>
        select(codigo_ibge, censo_ref, grupo)
      d <- painel |>
        inner_join(g, by = c("codigo_ibge", "censo_ref")) |>
        mutate(municipio = factor(codigo_ibge), ano_fator = factor(ano),
               regiao = factor(regiao, levels = regioes))
      d$log_pop <- log(d[[bases[[b0]]]])
      # profile = TRUE só acelera: o resultado é o mesmo do ajuste comum.
      m <- glmmTMB::glmmTMB(
        internacoes ~ grupo + regiao * ano_fator + offset(log_pop) + (1 | municipio),
        data = d, family = glmmTMB::nbinom2(link = "log"),
        dispformula = ~ ano_fator + regiao, sparseX = c(cond = TRUE, disp = TRUE),
        control = glmmTMB::glmmTMBControl(profile = TRUE, optCtrl = list(iter.max = 3000, eval.max = 3000)))
      co <- summary(m)$coefficients$cond
      k <- grep("^grupo", rownames(co))
      r <- tibble::tibble(base = b0, estratificador = e, termo = rownames(co)[k],
                          irr = exp(co[k, 1]), li = exp(co[k, 1] - 1.96 * co[k, 2]),
                          ls = exp(co[k, 1] + 1.96 * co[k, 2]), p = co[k, 4],
                          convergencia = m$fit$convergence, hessiana_ok = isTRUE(m$sdr$pdHess))
      saveRDS(r, cache)
      rm(m, d); invisible(gc())
    }
    mod[[paste(b0, j)]] <- r
    message(sprintf("   %-9s %-27s (%.1f min)", b0, e,
                    as.numeric(difftime(Sys.time(), ini, units = "mins"))))
  }
  mod <- bind_rows(mod)

  saveRDS(list(medidas = med, modelos = mod,
               parametros = list(n_boot = n_boot, semente = semente)),
          file.path(pasta_sl, "br_110_internacoes_final.rds"))
  write.csv2(med, file.path(pasta_tab, "br_110_internacoes_medidas.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")
  write.csv2(mod, file.path(pasta_tab, "br_110_internacoes_modelos.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")

  message("\n===== RESULTADOS =====")
  mostrar(med |> filter(medida %in% c("CIX", "entre", "dentro")) |>
            mutate(txt = fmt(valor, li, ls)) |>
            select(estratificador, ano, base, medida, txt) |>
            tidyr::pivot_wider(names_from = c(base, medida), values_from = txt))
  mostrar(mod |> filter(termo == "grupoG5") |> mutate(txt = fmt(irr, li, ls, 2)) |>
            select(estratificador, base, txt) |>
            tidyr::pivot_wider(names_from = base, values_from = txt))
  message("Modelos convergidos: ", sum(mod$convergencia == 0 & mod$hessiana_ok) / 4, " de 10")
  message("Pronto.")
  invisible(NULL)
}

executar_etapa110()
