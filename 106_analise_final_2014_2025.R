# ============================================================
# 106. Análise final do artigo, 2014-2025, com base única de casos
#
# Substitui as saídas das etapas 100, 101, 102 (partes que usam casos)
# e 104 (internações por 100 casos). Todas as tabelas do artigo saem
# daqui. Os métodos são os mesmos das etapas anteriores.
#   A. Table 1: casos e incidência por região e período
#   B. SII, RII, CIX e decomposição entre/dentro das regiões
#      S0 principal; S1 só confirmados; S2 sem ES, DF e dois municípios
#      de MT; S3 Censo 2022 em todos os anos
#   C. Tendência anual do CIX e do SII
#   D. Incidência por quintil
#   E. Modelos ajustados, por período e com detecção (30 modelos)
#   F. Porte municipal
#   G. Internações por 100 casos
#   H. Escore de vulnerabilidade e tipologia, 2022-2025
#
# O que demora fica salvo em etapa106_cache; se parar, rode de novo.
# ============================================================

executar_etapa106 <- function(n_boot = 500, semente = 2026, refazer = FALSE) {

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
  pasta_cache <- file.path(pasta_sl, "etapa106_cache")
  dir.create(pasta_tab, showWarnings = FALSE, recursive = TRUE)
  dir.create(pasta_cache, showWarnings = FALSE, recursive = TRUE)
  salvar <- function(x, nome) {
    write.csv2(x, file.path(pasta_tab, paste0("br_106_", nome, ".csv")),
               row.names = FALSE, fileEncoding = "UTF-8")
  }
  arq <- c(
    base = file.path(pasta_sl, "br_101_painel_corrigido_2014_2025.rds"),
    pop = file.path(pasta_sl, "br_96_populacao_ms_2014_2025.rds"),
    casos = file.path(pasta_sl, "br_105_sinan_criterio_unico_2014_2025.rds"),
    ans = file.path(pasta_sl, "br_103_beneficiarios_ans.rds"),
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
  message("1. Painel com a base única de casos...")
  # ==========================================================
  # DF: todas as regiões administrativas em Brasília.
  # Boa Esperança do Norte (MT): somada a Sorriso.
  corrigir <- function(x) {
    case_when(substr(x, 1, 2) == "53" ~ "530010", x == "510183" ~ "510792", TRUE ~ x)
  }
  b101 <- readRDS(arq[["base"]])
  estrat <- b101$estratificadores
  # População: série única do Ministério da Saúde para os doze anos
  pop <- readRDS(arq[["pop"]]) |>
    group_by(cod6 = corrigir(substr(cod6, 1, 6)), ano = as.integer(ano)) |>
    summarise(populacao = sum(populacao, na.rm = TRUE), .groups = "drop")
  casos <- readRDS(arq[["casos"]])$serie |>
    group_by(cod6 = corrigir(cod6), ano) |>
    summarise(across(c(casos, confirmados, inconclusivos), sum), .groups = "drop")
  sih <- readRDS(arq[["sih"]])
  if (length(sih$competencias_falhas) > 0) stop("Faltam competências no SIH; rode a etapa 95.")
  int <- sih$municipal |>
    group_by(cod6 = corrigir(cod6), ano) |>
    summarise(internacoes = sum(internacoes), .groups = "drop")
  ans <- readRDS(arq[["ans"]])$beneficiarios |>
    group_by(cod6 = corrigir(cod6), ano) |>
    summarise(vinculos = sum(beneficiarios), .groups = "drop")

  painel <- b101$painel |>
    transmute(codigo_ibge, cod6 = substr(codigo_ibge, 1, 6), ano, uf, regiao,
              censo_ref,
              periodo = case_when(ano <= 2019 ~ "P1", ano <= 2021 ~ "P2", TRUE ~ "P3")) |>
    left_join(pop, by = c("cod6", "ano")) |>
    left_join(casos, by = c("cod6", "ano")) |>
    left_join(int, by = c("cod6", "ano")) |>
    left_join(ans, by = c("cod6", "ano")) |>
    mutate(across(c(casos, confirmados, inconclusivos, internacoes, vinculos),
                  ~ coalesce(as.numeric(.x), 0)),
           cobertura = pmin(vinculos / populacao, 0.80),
           confirmados_10_12 = confirmados)
  fora <- anti_join(casos, painel, by = c("cod6", "ano"))
  stopifnot(nrow(painel) == 66840, !anyDuplicated(painel[c("codigo_ibge", "ano")]),
            !anyNA(painel), all(painel$populacao > 0),
            all(painel$confirmados <= painel$casos),
            sum(painel$casos) + sum(fora$casos) == sum(casos$casos))
  message("   Casos no painel: ", sum(painel$casos), "; sem município válido: ", sum(fora$casos))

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
  message("\n2. Table 1 e incidência por quintil...")
  # ==========================================================
  com_brasil <- bind_rows(painel, painel |> mutate(regiao = "Brasil"))
  resumir <- function(d) {
    d |> summarise(municipios = n_distinct(codigo_ibge), n_casos = sum(casos),
                   pessoas_ano = sum(populacao), .groups = "drop") |>
      mutate(incidencia = 1e5 * n_casos / pessoas_ano)
  }
  tab1 <- bind_rows(
    com_brasil |> mutate(recorte = periodos[periodo]) |> group_by(regiao, recorte) |> resumir(),
    com_brasil |> mutate(recorte = "2014-2025") |> group_by(regiao, recorte) |> resumir())
  tab1_ano <- com_brasil |> group_by(regiao, ano) |> resumir()

  grupos <- estrat |>
    inner_join(orientacao, by = "estratificador") |>
    group_by(estratificador, censo_ref) |>
    mutate(grupo_num = dplyr::ntile(sinal * valor, 5)) |>
    ungroup() |>
    select(codigo_ibge, estratificador, censo_ref, grupo_num)
  pq <- painel |>
    inner_join(grupos, by = c("codigo_ibge", "censo_ref"), relationship = "many-to-many") |>
    mutate(grupo = paste0("G", grupo_num))
  quintis <- bind_rows(
    pq |> mutate(recorte = periodos[periodo]) |> group_by(estratificador, recorte, grupo) |> resumir(),
    pq |> mutate(recorte = "2014-2025") |> group_by(estratificador, recorte, grupo) |> resumir(),
    pq |> mutate(recorte = as.character(ano)) |> group_by(estratificador, recorte, grupo) |> resumir())

  razao_int <- pq |>
    mutate(recorte = periodos[periodo]) |>
    group_by(estratificador, recorte, grupo) |>
    summarise(cobertura_pct = 100 * sum(populacao * cobertura) / sum(populacao),
              int_100mil = 1e5 * sum(internacoes) / sum(populacao),
              int_100mil_sem_plano = 1e5 * sum(internacoes) / sum(populacao * (1 - cobertura)),
              int_100casos = 100 * sum(internacoes) / sum(casos),
              int_100casos_sem_plano = 100 * sum(internacoes) / sum(casos * (1 - cobertura)),
              .groups = "drop")

  # ==========================================================
  message("\n3. SII, RII, CIX e decomposição, quatro cenários (B = ", n_boot, ")...")
  # ==========================================================
  arq_m <- file.path(pasta_cache, sprintf("medidas_B%d_s%d.rds", n_boot, semente))
  if (file.exists(arq_m) && !refazer) {
    med <- readRDS(arq_m)
    message("   lida do disco")
  } else {
    set.seed(semente)
    med <- list()
    for (cen in c("S0", "S1", "S2", "S3")) {
      dp <- painel
      if (cen == "S1") dp$casos <- dp$confirmados
      if (cen == "S2") {
        dp <- dp |> filter(uf != "32", !codigo_ibge %in% c("5300108", "5106240", "5107925"))
      }
      if (cen == "S3") dp$censo_ref <- 2022L
      for (e in orientacao$estratificador) {
        de <- com_estrat(dp, e)
        for (a in 2014:2025) {
          d <- de[de$ano == a, ]
          reg <- match(d$regiao, regioes)
          obs <- medidas(d$casos, d$populacao, d$chave, reg)
          bt <- vapply(seq_len(n_boot), function(b) {
            i <- sample.int(nrow(d), replace = TRUE)
            medidas(d$casos[i], d$populacao[i], d$chave[i], reg[i])
          }, numeric(5))
          ic <- apply(bt, 1, quantile, c(.025, .975))
          med[[length(med) + 1]] <- tibble::tibble(
            cenario = cen, estratificador = e, ano = a, municipios = nrow(d),
            medida = names(obs), valor = unname(obs), ep = apply(bt, 1, sd),
            li = ic[1, ], ls = ic[2, ])
        }
      }
      message("   ", cen, " concluído")
    }
    med <- bind_rows(med)
    saveRDS(med, arq_m)
  }

  # Mudança anual: regressão ponderada pelo inverso da variância
  tendencia <- function(d) {
    aj <- lm(valor ~ ano, data = d, weights = 1 / ep^2)
    co <- summary(aj)$coefficients["ano", ]
    t <- qt(.975, aj$df.residual)
    tibble::tibble(mudanca = co[[1]], li = co[[1]] - t * co[[2]],
                   ls = co[[1]] + t * co[[2]], p = co[[4]])
  }
  tend <- bind_rows(
    med |> filter(medida %in% c("SII", "CIX", "entre", "dentro")) |>
      group_by(cenario, estratificador, medida) |>
      group_modify(~ tendencia(.x)) |> ungroup() |> mutate(anos = "2014-2025"),
    med |> filter(medida %in% c("SII", "CIX", "entre", "dentro"), !ano %in% 2020:2021) |>
      group_by(cenario, estratificador, medida) |>
      group_modify(~ tendencia(.x)) |> ungroup() |> mutate(anos = "sem 2020-2021"))

  # ==========================================================
  message("\n4. Proporção sem confirmação, estabilizada pela UF...")
  # ==========================================================
  det <- painel |>
    group_by(codigo_ibge, uf, periodo) |>
    summarise(sem_conf = sum(casos - confirmados), casos = sum(casos), .groups = "drop")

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
  message("\n5. Modelos de casos (30 no total)...")
  # ==========================================================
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
  modelos <- c(
    bruto = "grupo + ano_fator",
    ajustado = "grupo + regiao * ano_fator",
    tendencia = "grupo_num + regiao * ano_fator",
    periodo = paste(t_per, "+ regiao * ano_fator"),
    deteccao = "grupo + z + z2 + regiao * ano_fator",
    tercil = paste(t_ter, "+ T2 + T3 + regiao * ano_fator")
  )
  coefs <- list(); diag <- list(); cont <- 0
  for (j in seq_along(orientacao$estratificador)) {
    e <- orientacao$estratificador[j]
    for (tipo in names(modelos)) {
      cont <- cont + 1
      cache <- file.path(pasta_cache, sprintf("m%d_%s.rds", j, tipo))
      ini <- Sys.time()
      r <- if (file.exists(cache) && !refazer) readRDS(cache) else NULL
      if (!is.null(r) && r$diag$convergencia == 0 && r$diag$hessiana_ok) {
        origem <- "lido do disco"
      } else {
        d <- preparar(painel, e)
        stopifnot(nrow(d) == 66840, !anyNA(d$z))
        f <- as.formula(paste("casos ~", modelos[[tipo]],
                              "+ offset(log_populacao) + (1 | municipio)"))
        # profile = TRUE só acelera: o resultado é o mesmo do ajuste comum.
        m <- glmmTMB::glmmTMB(f, data = d,
                              family = glmmTMB::nbinom2(link = "log"),
                              dispformula = ~ ano_fator + regiao,
                              sparseX = c(cond = TRUE, disp = TRUE),
                              control = glmmTMB::glmmTMBControl(
                                profile = TRUE, optCtrl = list(iter.max = 3000, eval.max = 3000)))
        co <- summary(m)$coefficients$cond
        k <- grep("^grupo|^G[2-5]_|^z|^T[23]$", rownames(co))
        r <- list(
          coef = tibble::tibble(
            estratificador = e, modelo = tipo, termo = rownames(co)[k],
            irr = exp(co[k, 1]), li = exp(co[k, 1] - 1.96 * co[k, 2]),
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
      message(sprintf("   %2d/30  %-27s %-10s %s (%.1f min)", cont, e, tipo, origem,
                      as.numeric(difftime(Sys.time(), ini, units = "mins"))))
    }
  }
  coefs <- bind_rows(coefs)
  diag <- bind_rows(diag)
  lrt <- diag |>
    filter(modelo %in% c("ajustado", "periodo")) |>
    select(estratificador, modelo, logLik, gl) |>
    tidyr::pivot_wider(names_from = modelo, values_from = c(logLik, gl)) |>
    transmute(estratificador, qui2 = 2 * (logLik_periodo - logLik_ajustado),
              gl = gl_periodo - gl_ajustado, p = pchisq(qui2, gl, lower.tail = FALSE))

  # ==========================================================
  message("\n6. Peso populacional e porte (B = ", n_boot, ")...")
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
  message("\n7. Escore e tipologia, 2022-2025...")
  # ==========================================================
  escore <- estrat |>
    filter(censo_ref == 2022) |>
    inner_join(orientacao, by = "estratificador") |>
    group_by(estratificador) |>
    mutate(pior = dplyr::ntile(-sinal * valor, 3) == 3) |>
    group_by(codigo_ibge) |>
    summarise(escore = sum(pior), .groups = "drop")
  munic <- painel |>
    filter(ano >= 2022) |>
    group_by(codigo_ibge, regiao) |>
    summarise(n_casos = sum(casos), pessoas_ano = sum(populacao),
              pop_2025 = sum(populacao[ano == 2025]), .groups = "drop") |>
    mutate(taxa = 1e5 * n_casos / pessoas_ano, tercil_inc = dplyr::ntile(taxa, 3)) |>
    inner_join(escore, by = "codigo_ibge") |>
    mutate(tipo = case_when(
      escore >= 3 & tercil_inc == 3 ~ "Duplo ônus",
      escore == 0 & tercil_inc == 3 ~ "Favorável, incidência alta",
      escore >= 3 & tercil_inc == 1 ~ "Vulnerável, incidência baixa",
      escore == 0 & tercil_inc == 1 ~ "Favorável, incidência baixa",
      TRUE ~ "Demais"))
  stopifnot(nrow(munic) == 5570)
  resumo_m <- function(d) {
    d |> summarise(municipios = n(), pop_2025 = sum(pop_2025), n_casos = sum(n_casos),
                   pessoas_ano = sum(pessoas_ano), pct_inc_alta = 100 * mean(tercil_inc == 3),
                   .groups = "drop") |>
      mutate(incidencia = 1e5 * n_casos / pessoas_ano,
             pct_pop = 100 * pop_2025 / sum(munic$pop_2025),
             pct_casos = 100 * n_casos / sum(munic$n_casos))
  }
  tab_escore <- munic |> group_by(escore) |> resumo_m()
  tab_escore_reg <- munic |>
    mutate(classe = case_when(escore == 0 ~ "0", escore <= 2 ~ "1-2", TRUE ~ "3-5")) |>
    group_by(regiao, classe) |> resumo_m()
  tab_tipo <- munic |> group_by(tipo) |> resumo_m()
  tab_tipo_reg <- munic |> count(tipo, regiao, name = "municipios") |>
    group_by(tipo) |> mutate(pct = 100 * municipios / sum(municipios)) |> ungroup()

  # ==========================================================
  # Salvar
  # ==========================================================
  final <- list(table1 = tab1, table1_ano = tab1_ano, quintis = quintis,
                medidas = med, tendencia = tend, modelos = coefs, diagnostico = diag,
                interacao = lrt, deteccao = resumo_det, porte = porte,
                internacoes_razao = razao_int, escore = tab_escore,
                escore_regiao = tab_escore_reg, tipologia = tab_tipo,
                tipologia_regiao = tab_tipo_reg)
  for (n in names(final)) salvar(final[[n]], n)
  saveRDS(c(final, list(painel = painel, municipios = munic, sem_municipio = fora,
                        parametros = list(n_boot = n_boot, semente = semente))),
          file.path(pasta_sl, "br_106_analise_final.rds"))

  message("\n===== RESULTADOS =====")
  message("\n1) Table 1: incidência por 100 mil")
  mostrar(tab1 |> mutate(txt = sprintf("%.0f (%.1f)", n_casos, incidencia)) |>
            select(regiao, municipios, recorte, txt) |>
            tidyr::pivot_wider(names_from = recorte, values_from = txt))
  message("\n2) CIX x 100, análise principal")
  mostrar(med |> filter(cenario == "S0", medida %in% c("CIX", "entre", "dentro")) |>
            mutate(txt = fmt(valor, li, ls)) |> select(estratificador, ano, medida, txt) |>
            tidyr::pivot_wider(names_from = medida, values_from = txt))
  message("\n3) IRR do G5 em relação ao G1")
  mostrar(coefs |> filter(termo %in% c("grupoG5", "grupo_num")) |>
            mutate(txt = fmt(irr, li, ls, 2)) |> select(estratificador, modelo, txt) |>
            tidyr::pivot_wider(names_from = modelo, values_from = txt))
  message("\n4) Tipologia, 2022-2025")
  mostrar(tab_tipo |> mutate(across(where(is.numeric), ~ round(.x, 1))))
  message("\nModelos convergidos: ", sum(diag$convergencia == 0 & diag$hessiana_ok), " de ", nrow(diag))
  message("Pronto. Os resultados estão em ", pasta_tab, " (arquivos br_106_*).")
  invisible(NULL)
}

executar_etapa106()
