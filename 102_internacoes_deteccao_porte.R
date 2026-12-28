# ============================================================
# 102. Internações, detecção e porte municipal, 2014-2025
#
# Parte A. Internações por dengue (SIH/SUS), desfecho secundário:
#          SII, RII, CIX, decomposição regional e modelos ajustados.
#          UF e anos com competências faltantes no SIH saem da análise.
# Parte B. Detecção: o gradiente dos casos muda quando se considera a
#          proporção de casos prováveis sem confirmação? Sem corte por
#          número de casos: a proporção de cada município é estabilizada
#          pela média da UF no período (modelo beta-binomial).
# Parte C. Peso populacional: CIX dentro das regiões com peso pela
#          população, com peso igual por município e por porte.
#
# Limites: a internação também depende de acesso a leito, e a proporção
# sem confirmação vem dos próprios casos notificados. As partes A e B
# são análises de sensibilidade; não medem subnotificação.
#
# Usa as saídas das etapas 95 e 101. Tudo o que demora fica salvo em
# disco; se parar, rode de novo.
# ============================================================

executar_etapa102 <- function(n_boot = 500, semente = 2026, refazer = FALSE) {

  for (p in c("dplyr", "tidyr", "tibble", "glmmTMB")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages(library(dplyr))
  largura <- options(width = 200)
  on.exit(options(largura), add = TRUE)
  mostrar <- function(x) {
    if (nrow(x) == 0) message("Nenhum.") else print(as.data.frame(x), row.names = FALSE)
  }
  fmt <- function(x, li, ls, d = 1) {
    sprintf(paste0("%.", d, "f [%.", d, "f; %.", d, "f]"), x, li, ls)
  }

  pasta_sl <- "dados_tratados/serie_longa"
  pasta_tab <- "resultados/tabelas"
  pasta_cache <- file.path(pasta_sl, "etapa102_cache")
  dir.create(pasta_tab, showWarnings = FALSE, recursive = TRUE)
  dir.create(pasta_cache, showWarnings = FALSE, recursive = TRUE)

  arq <- c(
    painel = file.path(pasta_sl, "br_101_painel_corrigido_2014_2025.rds"),
    e101 = file.path(pasta_sl, "br_101_decomposicao_modelos.rds"),
    sih = "dados_tratados/integracao_nacional/br_95_sih_dengue.rds"
  )
  if (any(!file.exists(arq))) {
    stop("Faltam arquivos:\n", paste(arq[!file.exists(arq)], collapse = "\n"))
  }

  regioes <- c("Sudeste", "Norte", "Nordeste", "Sul", "Centro-Oeste")
  periodos <- c(P1 = "2014-2019", P2 = "2020-2021", P3 = "2022-2025")
  orientacao <- tibble::tribble(
    ~estratificador,              ~sinal,
    "Renda",                       1,
    "Escolaridade",                1,
    "Privação de água",           -1,
    "Privação de esgotamento",    -1,
    "Privação de coleta de lixo", -1
  )

  # ==========================================================
  message("1. Juntando internações ao painel...")
  # ==========================================================
  e101p <- readRDS(arq[["painel"]])
  painel <- e101p$painel |>
    mutate(cod6 = substr(codigo_ibge, 1, 6),
           periodo = case_when(ano <= 2019 ~ "P1", ano <= 2021 ~ "P2", TRUE ~ "P3"))
  estrat <- e101p$estratificadores
  sih <- readRDS(arq[["sih"]])

  int <- sih$municipal |>
    mutate(cod6 = case_when(substr(cod6, 1, 2) == "53" ~ "530010",
                            cod6 == "510183" ~ "510792",
                            TRUE ~ cod6)) |>
    group_by(cod6, ano) |>
    summarise(internacoes = sum(internacoes), .groups = "drop")
  sem_par <- anti_join(int, painel, by = c("cod6", "ano"))
  message("   Internações sem município correspondente: ", sum(sem_par$internacoes))

  painel <- painel |>
    left_join(int, by = c("cod6", "ano")) |>
    mutate(internacoes = coalesce(internacoes, 0L))

  # UF-ano com competência faltante não entra nas análises de internação
  ufs <- c(RO = 11, AC = 12, AM = 13, RR = 14, PA = 15, AP = 16, TO = 17,
           MA = 21, PI = 22, CE = 23, RN = 24, PB = 25, PE = 26, AL = 27,
           SE = 28, BA = 29, MG = 31, ES = 32, RJ = 33, SP = 35, PR = 41,
           SC = 42, RS = 43, MS = 50, MT = 51, GO = 52, DF = 53)
  falhas <- sih$competencias_falhas
  excluir <- tibble::tibble(
    uf = as.character(ufs[substr(falhas, 1, 2)]),
    ano = as.integer(substr(falhas, 4, 7))
  ) |> distinct() |> filter(ano <= 2025)
  if (nrow(excluir) > 0) {
    message("   PRELIMINAR: faltam ", length(falhas), " competências no SIH. ",
            "Fora das análises de internação: ",
            paste(names(ufs)[match(excluir$uf, ufs)], excluir$ano, collapse = ", "))
  }
  painel_int <- anti_join(painel, excluir, by = c("uf", "ano"))
  # Resultados de internação são refeitos se a base do SIH mudar
  marca <- paste0("n", sum(painel_int$internacoes), "_l", nrow(painel_int))

  # ==========================================================
  # Funções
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
  cix <- function(y, chave, w) {
    r <- ridit(chave, w)
    w <- w / sum(w)
    mu <- sum(w * y)
    if (mu == 0) return(NA_real_)
    200 * sum(w * (y - mu) * (r - sum(w * r))) / mu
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
  com_estrat <- function(d, e) {
    sinal <- orientacao$sinal[orientacao$estratificador == e]
    d |> inner_join(estrat |> filter(estratificador == e) |>
                      transmute(codigo_ibge, censo_ref, chave = sinal * valor),
                    by = c("codigo_ibge", "censo_ref"))
  }

  # ==========================================================
  message("\n2. Desigualdade nas internações (bootstrap B = ", n_boot, ")...")
  # ==========================================================
  arq_a <- file.path(pasta_cache, sprintf("internacoes_medidas_%s_B%d_s%d.rds", marca, n_boot, semente))
  if (file.exists(arq_a) && !refazer) {
    med_int <- readRDS(arq_a)
    message("   lida do disco")
  } else {
    set.seed(semente)
    med_int <- list()
    for (e in orientacao$estratificador) {
      de <- com_estrat(painel_int, e)
      for (a in 2014:2025) {
        d <- de[de$ano == a, ]
        reg <- match(d$regiao, regioes)
        obs <- medidas(d$internacoes, d$populacao, d$chave, reg)
        bt <- vapply(seq_len(n_boot), function(b) {
          i <- sample.int(nrow(d), replace = TRUE)
          medidas(d$internacoes[i], d$populacao[i], d$chave[i], reg[i])
        }, numeric(5))
        ic <- apply(bt, 1, quantile, c(.025, .975))
        med_int[[length(med_int) + 1]] <- tibble::tibble(
          estratificador = e, ano = a, municipios = nrow(d), medida = names(obs),
          valor = unname(obs), li = ic[1, ], ls = ic[2, ])
      }
      message("   ", e, " concluído")
    }
    med_int <- bind_rows(med_int)
    saveRDS(med_int, arq_a)
  }

  # ==========================================================
  message("\n3. Proporção sem confirmação, estabilizada pela UF...")
  # ==========================================================
  det <- painel |>
    mutate(sem_conf = casos - pmin(confirmados_10_12, casos)) |>
    group_by(codigo_ibge, uf, periodo) |>
    summarise(casos = sum(casos), sem_conf = sum(sem_conf), .groups = "drop") |>
    mutate(casos = round(casos), sem_conf = pmin(round(sem_conf), casos))

  # Média e dispersão de cada UF-período por máxima verossimilhança
  # beta-binomial; municípios com poucos casos se aproximam da média da UF
  estabilizar <- function(x, n) {
    k <- n > 0
    if (sum(k) < 5) return(rep(sum(x) / max(sum(n), 1), length(x)))
    nll <- function(p) {
      m <- plogis(p[1]); f <- exp(p[2])
      -sum(lbeta(x[k] + m * f, n[k] - x[k] + (1 - m) * f) - lbeta(m * f, (1 - m) * f))
    }
    ini <- c(qlogis(min(max(sum(x) / sum(n), .01), .99)), log(5))
    o <- optim(ini, nll, method = "L-BFGS-B", lower = c(-7, -3), upper = c(7, 7))
    m <- plogis(o$par[1]); f <- exp(o$par[2])
    (x + m * f) / (n + f)
  }
  det <- det |>
    group_by(uf, periodo) |>
    mutate(prop = estabilizar(sem_conf, casos)) |>
    group_by(periodo) |>
    mutate(tercil = dplyr::ntile(prop, 3),
           z = as.numeric(scale(qlogis(pmin(pmax(prop, .001), .999))))) |>
    ungroup()
  if (anyNA(det$prop) || nrow(det) != 3 * 5570) stop("Falha ao estabilizar a proporção.")

  resumo_det <- det |>
    group_by(periodo, tercil) |>
    summarise(municipios = n(), sem_casos = sum(casos == 0),
              menos_10_casos = sum(casos < 10),
              mediana_pct = round(100 * median(prop), 1),
              min_pct = round(100 * min(prop), 1),
              max_pct = round(100 * max(prop), 1), .groups = "drop") |>
    mutate(periodo = periodos[periodo])

  # ==========================================================
  message("\n4. Modelos (20 no total; os prontos são lidos do disco)...")
  # ==========================================================
  grupos <- estrat |>
    inner_join(orientacao, by = "estratificador") |>
    group_by(estratificador, censo_ref) |>
    mutate(grupo_num = dplyr::ntile(sinal * valor, 5)) |>
    ungroup() |>
    select(codigo_ibge, estratificador, censo_ref, grupo_num)

  preparar <- function(d, e) {
    d <- d |>
      inner_join(grupos |> filter(estratificador == e),
                 by = c("codigo_ibge", "censo_ref")) |>
      left_join(det |> select(codigo_ibge, periodo, tercil, z),
                by = c("codigo_ibge", "periodo")) |>
      mutate(grupo = factor(paste0("G", grupo_num), levels = paste0("G", 1:5)),
             municipio = factor(codigo_ibge),
             regiao = factor(regiao, levels = regioes),
             ano_fator = factor(ano),
             log_populacao = log(populacao),
             z2 = z^2, T2 = as.numeric(tercil == 2), T3 = as.numeric(tercil == 3))
    for (g in 2:5) {
      for (pr in names(periodos)) {
        d[[paste0("G", g, "_", pr)]] <- as.numeric(d$grupo_num == g & d$periodo == pr)
      }
      for (tt in 1:3) {
        d[[paste0("G", g, "_T", tt)]] <- as.numeric(d$grupo_num == g & d$tercil == tt)
      }
    }
    d
  }
  t_per <- paste(as.vector(outer(paste0("G", 2:5), names(periodos), paste, sep = "_")), collapse = " + ")
  t_ter <- paste(as.vector(outer(paste0("G", 2:5), paste0("T", 1:3), paste, sep = "_")), collapse = " + ")
  modelos <- list(
    int_ajustado  = list(y = "internacoes", f = "grupo + regiao * ano_fator"),
    int_periodo   = list(y = "internacoes", f = paste(t_per, "+ regiao * ano_fator")),
    casos_det     = list(y = "casos", f = "grupo + z + z2 + regiao * ano_fator"),
    casos_tercil  = list(y = "casos", f = paste(t_ter, "+ T2 + T3 + regiao * ano_fator"))
  )

  coefs <- list(); diag <- list(); cont <- 0
  total <- nrow(orientacao) * length(modelos)
  for (j in seq_along(orientacao$estratificador)) {
    e <- orientacao$estratificador[j]
    for (tipo in names(modelos)) {
      cont <- cont + 1
      eh_int <- startsWith(tipo, "int_")
      cache <- file.path(pasta_cache, sprintf("m%d_%s%s.rds", j, tipo,
                                              if (eh_int) paste0("_", marca) else ""))
      ini <- Sys.time()
      r <- if (file.exists(cache) && !refazer) readRDS(cache) else NULL
      if (!is.null(r) && r$diag$convergencia == 0 && r$diag$hessiana_ok) {
        origem <- "lido do disco"
      } else {
        d <- preparar(if (eh_int) painel_int else painel, e)
        f <- as.formula(paste(modelos[[tipo]]$y, "~", modelos[[tipo]]$f,
                              "+ offset(log_populacao) + (1 | municipio)"))
        m <- glmmTMB::glmmTMB(f, data = d,
                              family = glmmTMB::nbinom2(link = "log"),
                              dispformula = ~ ano_fator + regiao,
                              sparseX = c(cond = TRUE, disp = TRUE),
                              control = glmmTMB::glmmTMBControl(
                                optCtrl = list(iter.max = 3000, eval.max = 3000)))
        co <- summary(m)$coefficients$cond
        k <- grep("^grupo|^G[2-5]_|^z|^T[23]$", rownames(co))
        r <- list(
          coef = tibble::tibble(
            estratificador = e, modelo = tipo, termo = rownames(co)[k],
            irr = exp(co[k, 1]),
            li = exp(co[k, 1] - 1.96 * co[k, 2]),
            ls = exp(co[k, 1] + 1.96 * co[k, 2]), p = co[k, 4]),
          diag = tibble::tibble(
            estratificador = e, modelo = tipo,
            hessiana_ok = isTRUE(m$sdr$pdHess), convergencia = m$fit$convergence,
            logLik = as.numeric(logLik(m)), gl = attr(logLik(m), "df"), n = nobs(m)))
        saveRDS(r, cache)
        rm(m, d); invisible(gc())
        origem <- "ajustado"
      }
      coefs[[cont]] <- r$coef
      diag[[cont]] <- r$diag
      message(sprintf("   %2d/%d  %-27s %-13s %s (%.1f min)", cont, total, e, tipo, origem,
                      as.numeric(difftime(Sys.time(), ini, units = "mins"))))
    }
  }
  coefs <- bind_rows(coefs)
  diag <- bind_rows(diag)

  # ==========================================================
  message("\n5. Peso populacional e porte (bootstrap B = ", n_boot, ")...")
  # ==========================================================
  # Média do CIX próprio de cada região-ano, ponderada pelos casos. No
  # bootstrap, o município é sorteado com os seus 12 anos.
  arq_c <- file.path(pasta_cache, sprintf("porte_B%d_s%d.rds", n_boot, semente))
  if (file.exists(arq_c) && !refazer) {
    porte <- readRDS(arq_c)
    message("   lida do disco")
  } else {
    set.seed(semente)
    versoes <- c("peso_populacao", "peso_igual", "menos_100mil", "mais_100mil")
    porte <- list()
    for (e in orientacao$estratificador) {
      de <- com_estrat(painel, e) |> arrange(codigo_ibge, ano)
      mats <- lapply(regioes, function(g) {
        d <- de[de$regiao == g, ]
        mt <- function(v) matrix(d[[v]], ncol = 12, byrow = TRUE)
        list(casos = mt("casos"), pop = mt("populacao"), chave = mt("chave"))
      })
      calcular <- function(indices) {
        v <- matrix(NA_real_, 0, 4); cs <- numeric(0)
        for (g in seq_along(regioes)) {
          i <- indices[[g]]
          for (t in 1:12) {
            cc <- mats[[g]]$casos[i, t]; pp <- mats[[g]]$pop[i, t]
            ch <- mats[[g]]$chave[i, t]; y <- cc / pp; q <- pp < 1e5
            v <- rbind(v, c(cix(y, ch, pp), cix(y, ch, rep(1, length(y))),
                            cix(y[q], ch[q], pp[q]),
                            if (sum(!q) > 9) cix(y[!q], ch[!q], pp[!q]) else NA))
            cs <- c(cs, sum(cc))
          }
        }
        m <- apply(v, 2, function(z) weighted.mean(z, cs, na.rm = TRUE))
        c(m, m[3] - m[4])
      }
      ns <- vapply(mats, function(m) nrow(m$casos), 1L)
      obs <- calcular(lapply(ns, seq_len))
      bt <- vapply(seq_len(n_boot), function(b) {
        calcular(lapply(ns, function(n) sample.int(n, replace = TRUE)))
      }, numeric(5))
      ic <- apply(bt, 1, quantile, c(.025, .975), na.rm = TRUE)
      porte[[e]] <- tibble::tibble(estratificador = e,
                                   versao = c(versoes, "dif_menores_maiores"),
                                   cix = obs, li = ic[1, ], ls = ic[2, ])
      message("   ", e, " concluído")
    }
    porte <- bind_rows(porte)
    saveRDS(porte, arq_c)
  }

  # ==========================================================
  # Internações por 100 casos: quintis de municípios, mesmas UF-anos
  # ==========================================================
  razao <- painel_int |>
    inner_join(grupos, by = c("codigo_ibge", "censo_ref"),
               relationship = "many-to-many") |>
    group_by(estratificador, periodo, grupo = paste0("G", grupo_num)) |>
    summarise(casos_100mil = 1e5 * sum(casos) / sum(populacao),
              int_100mil = 1e5 * sum(internacoes) / sum(populacao),
              int_100casos = 100 * sum(internacoes) / sum(casos), .groups = "drop") |>
    mutate(periodo = periodos[periodo])

  # ==========================================================
  # Salvar
  # ==========================================================
  saveRDS(list(medidas_internacoes = med_int, modelos = coefs, diagnostico = diag,
               porte = porte, razao = razao, deteccao = det, resumo_deteccao = resumo_det,
               excluidos_sih = excluir, periodos = periodos,
               parametros = list(n_boot = n_boot, semente = semente)),
          file.path(pasta_sl, "br_102_internacoes_deteccao_porte.rds"))
  salvar <- function(x, nome) {
    write.csv2(x, file.path(pasta_tab, nome), row.names = FALSE, fileEncoding = "UTF-8")
  }
  salvar(med_int, "br_102_internacoes_medidas.csv")
  salvar(coefs, "br_102_modelos.csv")
  salvar(diag, "br_102_diagnostico_modelos.csv")
  salvar(porte, "br_102_porte_municipal.csv")
  salvar(razao, "br_102_internacoes_por_casos.csv")
  salvar(resumo_det, "br_102_deteccao_tercis.csv")

  # ==========================================================
  # Resultados na tela
  # ==========================================================
  message("\n===== RESULTADOS =====")
  if (nrow(excluir) > 0) message("(internações ainda PRELIMINARES: faltam competências no SIH)")

  message("\n1) Internações: SII (por 100 mil), RII e CIX x 100")
  mostrar(med_int |>
            mutate(txt = fmt(valor, li, ls, ifelse(medida == "RII", 2, 1))) |>
            select(estratificador, ano, medida, txt) |>
            tidyr::pivot_wider(names_from = medida, values_from = txt))

  message("\n2) Internações por 100 casos prováveis, G1 (pior) e G5 (melhor)")
  mostrar(razao |>
            filter(grupo %in% c("G1", "G5")) |>
            mutate(int_100casos = round(int_100casos, 1)) |>
            select(estratificador, periodo, grupo, int_100casos) |>
            tidyr::pivot_wider(names_from = c(periodo, grupo), values_from = int_100casos))

  message("\n3) IRR ajustada do G5: casos (etapa 101), casos com detecção e internações")
  ref <- readRDS(arq[["e101"]])$modelos |>
    filter(modelo == "ajustado", termo == "grupoG5") |>
    transmute(estratificador, casos = fmt(irr, li, ls, 2))
  g5 <- coefs |>
    filter(termo == "grupoG5", modelo %in% c("casos_det", "int_ajustado")) |>
    mutate(txt = fmt(irr, li, ls, 2)) |>
    select(estratificador, modelo, txt) |>
    tidyr::pivot_wider(names_from = modelo, values_from = txt)
  mostrar(left_join(ref, g5, by = "estratificador"))

  message("\n4) IRR ajustada do G5 nos casos, por tercil da proporção sem confirmação")
  message("   (T1 = menos casos sem confirmação; T3 = mais)")
  mostrar(coefs |>
            filter(modelo == "casos_tercil", grepl("^G5_", termo)) |>
            mutate(tercil = sub("G5_", "", termo), txt = fmt(irr, li, ls, 2)) |>
            select(estratificador, tercil, txt) |>
            tidyr::pivot_wider(names_from = tercil, values_from = txt))
  mostrar(resumo_det)

  message("\n5) IRR ajustada do G5 nas internações, por período")
  mostrar(coefs |>
            filter(modelo == "int_periodo", grepl("^G5_", termo)) |>
            mutate(periodo = periodos[sub("G5_", "", termo)], txt = fmt(irr, li, ls, 2)) |>
            select(estratificador, periodo, txt) |>
            tidyr::pivot_wider(names_from = periodo, values_from = txt))

  message("\n6) CIX x 100 dentro das regiões, segundo o peso e o porte")
  mostrar(porte |>
            mutate(txt = fmt(cix, li, ls)) |>
            select(estratificador, versao, txt) |>
            tidyr::pivot_wider(names_from = versao, values_from = txt))

  message("\n7) Modelos com problema de convergência (ideal: nenhum)")
  mostrar(diag |>
            filter(!hessiana_ok | convergencia != 0) |>
            select(estratificador, modelo, hessiana_ok, convergencia))

  message("\nPronto. Os resultados estão em ", pasta_tab, " (arquivos br_102_*).")
  invisible(NULL)
}

executar_etapa102()
