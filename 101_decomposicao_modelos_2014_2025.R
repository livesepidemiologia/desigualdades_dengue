# ============================================================
# 101. Série 2014-2025: correção do painel, decomposição regional
#      do índice de concentração e modelos ajustados
#
# Parte A. Corrige Boa Esperança do Norte (MT): população e casos
#          somados a Sorriso também em 2022-2025. O painel da etapa
#          99 não é alterado; a versão corrigida é salva à parte.
# Parte B. Decompõe o CIX em dois componentes que somam o total:
#            entre regiões  = diferenças entre as médias regionais
#            dentro         = gradiente entre municípios da região
#          Usa a posição social nacional (ridit), sem resíduo.
#          Calcula também o CIX próprio de cada região.
# Parte C. Modelos da etapa 86 no painel de 12 anos:
#            bruto, ajustado (região x ano), tendência e
#            interação grupo x período.
#
# Estratificadores: Censo 2010 (2014-2019) e Censo 2022 (2020-2025).
# Densidade demográfica não entra: não foi extraída para 2010.
# A decomposição e os modelos são salvos em disco; se parar, rode de
# novo. Modelos salvos sem convergência são reajustados.
# Versão 2: matriz esparsa (menos memória) e mais iterações.
# ============================================================

executar_etapa101 <- function(n_boot = 500, semente = 2026, refazer = FALSE) {

  for (p in c("dplyr", "tidyr", "tibble", "glmmTMB")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages(library(dplyr))
  largura <- options(width = 200)
  on.exit(options(largura), add = TRUE)
  mostrar <- function(x) {
    if (nrow(x) == 0) message("Nenhum.") else print(as.data.frame(x), row.names = FALSE)
  }

  pasta_sl <- "dados_tratados/serie_longa"
  pasta_tab <- "resultados/tabelas"
  pasta_cache <- file.path(pasta_sl, "etapa101_modelos")
  dir.create(pasta_tab, showWarnings = FALSE, recursive = TRUE)
  dir.create(pasta_cache, showWarnings = FALSE, recursive = TRUE)

  arq <- c(
    e99 = file.path(pasta_sl, "br_99_painel_2014_2025.rds"),
    e96 = file.path(pasta_sl, "br_96_populacao_ms_2014_2025.rds"),
    e93 = "dados_tratados/integracao_nacional/br_93_indicadores_deteccao.rds"
  )
  if (any(!file.exists(arq))) {
    stop("Faltam arquivos:\n", paste(arq[!file.exists(arq)], collapse = "\n"))
  }

  # ==========================================================
  message("A. Corrigindo Boa Esperança do Norte...")
  # ==========================================================
  e99 <- readRDS(arq[["e99"]])
  painel <- e99$painel
  estrat <- e99$estratificadores

  if ("5101837" %in% painel$codigo_ibge) {
    stop("Boa Esperança do Norte já está no painel como município próprio.")
  }

  # 2014-2021 já foram somados na etapa 99; aqui só 2022-2025
  pop_ben <- readRDS(arq[["e96"]]) |>
    filter(cod6 == "510183", ano %in% 2022:2025) |>
    transmute(ano, pop_extra = coalesce(populacao, 0))
  casos_ben <- readRDS(arq[["e93"]])$codigos_sem_correspondencia |>
    filter(cod6 == "510183") |>
    transmute(ano = as.integer(ano), casos_extra = as.numeric(notificados))

  extra <- tibble::tibble(codigo_ibge = "5107925", ano = 2022:2025) |>
    left_join(pop_ben, by = "ano") |>
    left_join(casos_ben, by = "ano") |>
    mutate(pop_extra = coalesce(pop_extra, 0),
           casos_extra = coalesce(casos_extra, 0))
  message("Valores somados a Sorriso:")
  mostrar(extra)

  painel <- painel |>
    left_join(extra, by = c("codigo_ibge", "ano")) |>
    mutate(populacao = populacao + coalesce(pop_extra, 0),
           casos = casos + coalesce(casos_extra, 0)) |>
    select(-pop_extra, -casos_extra)

  if (nrow(painel) != 66840 || anyNA(painel$casos) ||
      any(painel$populacao <= 0)) stop("Painel inválido após a correção.")

  saveRDS(list(painel = painel, estratificadores = estrat,
               notas = c(e99$notas,
                         "Etapa 101: Boa Esperança do Norte somada a Sorriso em 2022-2025.")),
          file.path(pasta_sl, "br_101_painel_corrigido_2014_2025.rds"))

  orientacao <- tibble::tribble(
    ~estratificador,              ~sinal,
    "Renda",                       1,
    "Escolaridade",                1,
    "Privação de água",           -1,
    "Privação de esgotamento",    -1,
    "Privação de coleta de lixo", -1
  )
  regioes <- c("Sudeste", "Norte", "Nordeste", "Sul", "Centro-Oeste")

  # ==========================================================
  message("\nB. Decomposição do CIX (bootstrap B = ", n_boot, ")...")
  # ==========================================================

  # Posição social relativa; empates recebem a mesma posição
  ridit <- function(chave, pop) {
    o <- order(chave)
    ch <- chave[o]
    n <- length(ch)
    acum <- cumsum(pop[o])
    fim <- which(c(ch[-1] != ch[-n], TRUE))
    topo <- acum[fim]
    base <- c(0, topo[-length(topo)])
    pos <- (base + topo) / 2 / acum[n]
    r <- numeric(n)
    r[o] <- rep(pos, diff(c(0, fim)))
    r
  }

  # cov(y, r) = entre regiões + dentro das regiões
  decompor <- function(casos, pop, chave, reg) {
    r <- ridit(chave, pop)
    w <- pop / sum(pop)
    y <- casos / pop
    mu <- sum(w * y)
    W <- rowsum(w, reg)[, 1]
    ym <- rowsum(w * y, reg)[, 1] / W
    rm <- rowsum(w * r, reg)[, 1] / W
    entre <- sum(W * (ym - mu) * (rm - sum(w * r)))
    total <- sum(w * (y - mu) * (r - sum(w * r)))
    200 * c(total = total, entre = entre, dentro = total - entre) / mu
  }
  cix <- function(casos, pop, chave) {
    r <- ridit(chave, pop)
    w <- pop / sum(pop)
    y <- casos / pop
    mu <- sum(w * y)
    if (mu == 0) return(NA_real_)
    200 * sum(w * (y - mu) * (r - sum(w * r))) / mu
  }

  cache_dec <- file.path(pasta_cache, sprintf("decomposicao_B%d_s%d.rds", n_boot, semente))
  usar_dec <- file.exists(cache_dec) && !refazer
  set.seed(semente)
  dec <- list()
  proprio <- list()

  for (e in if (usar_dec) character(0) else orientacao$estratificador) {
    sinal <- orientacao$sinal[orientacao$estratificador == e]
    for (a in 2014:2025) {
      censo <- if (a <= 2019) 2010 else 2022
      d <- painel |>
        filter(ano == a) |>
        select(codigo_ibge, casos, populacao, regiao) |>
        inner_join(estrat |>
                     filter(estratificador == e, censo_ref == censo) |>
                     select(codigo_ibge, valor), by = "codigo_ibge")
      if (nrow(d) != 5570 || anyNA(d$valor)) stop("Base incompleta: ", e, " ", a)
      chave <- sinal * d$valor
      reg <- match(d$regiao, regioes)

      obs <- decompor(d$casos, d$populacao, chave, reg)
      bt <- vapply(seq_len(n_boot), function(b) {
        i <- sample.int(5570, 5570, replace = TRUE)
        decompor(d$casos[i], d$populacao[i], chave[i], reg[i])
      }, numeric(3))
      ic <- apply(bt, 1, quantile, c(.025, .975))
      dec[[length(dec) + 1]] <- tibble::tibble(
        estratificador = e, ano = a, componente = names(obs),
        cix = unname(obs), li = ic[1, ], ls = ic[2, ]
      )

      for (g in seq_along(regioes)) {
        k <- which(reg == g)
        v <- cix(d$casos[k], d$populacao[k], chave[k])
        bg <- vapply(seq_len(n_boot), function(b) {
          i <- sample(k, length(k), replace = TRUE)
          cix(d$casos[i], d$populacao[i], chave[i])
        }, numeric(1))
        q <- quantile(bg, c(.025, .975), na.rm = TRUE)
        proprio[[length(proprio) + 1]] <- tibble::tibble(
          estratificador = e, ano = a, regiao = regioes[g],
          cix = v, li = q[[1]], ls = q[[2]]
        )
      }
    }
    message("   ", e, " concluído")
  }
  if (usar_dec) {
    message("   lida do disco")
    dec <- readRDS(cache_dec)$dec
    proprio <- readRDS(cache_dec)$proprio
  } else {
    dec <- bind_rows(dec)
    proprio <- bind_rows(proprio)
    saveRDS(list(dec = dec, proprio = proprio), cache_dec)
  }

  fmt <- function(x, li, ls, d = 1) {
    sprintf(paste0("%.", d, "f [%.", d, "f; %.", d, "f]"), x, li, ls)
  }

  # ==========================================================
  message("\nC. Modelos no painel de 12 anos (20 no total)...")
  # ==========================================================
  periodos <- c(P1 = "2014-2019", P2 = "2020-2021", P3 = "2022-2025")

  base_mod <- painel |>
    transmute(
      codigo_ibge, casos, censo_ref,
      log_populacao = log(populacao),
      municipio = factor(codigo_ibge),
      regiao = factor(regiao, levels = regioes),
      ano_fator = factor(ano),
      periodo = case_when(ano <= 2019 ~ "P1", ano <= 2021 ~ "P2", TRUE ~ "P3")
    )

  # Quintis de municípios refeitos em cada censo; G1 = pior condição
  grupos <- estrat |>
    inner_join(orientacao, by = "estratificador") |>
    group_by(estratificador, censo_ref) |>
    mutate(grupo_num = dplyr::ntile(sinal * valor, 5)) |>
    ungroup() |>
    select(codigo_ibge, estratificador, censo_ref, grupo_num)

  termos_int <- as.vector(outer(paste0("G", 2:5), names(periodos), paste, sep = "_"))
  fixos <- c(
    bruto = "grupo + ano_fator",
    ajustado = "grupo + regiao * ano_fator",
    tendencia = "grupo_num + regiao * ano_fator",
    interacao = paste(paste(termos_int, collapse = " + "), "+ regiao * ano_fator")
  )

  coefs <- list()
  diag <- list()
  cont <- 0
  total <- nrow(orientacao) * length(fixos)

  for (j in seq_along(orientacao$estratificador)) {
    e <- orientacao$estratificador[j]
    d <- base_mod |>
      inner_join(grupos |> filter(estratificador == e),
                 by = c("codigo_ibge", "censo_ref")) |>
      mutate(grupo = factor(paste0("G", grupo_num), levels = paste0("G", 1:5)))
    if (nrow(d) != 66840) stop("Municípios sem grupo em ", e)
    for (t in termos_int) {
      pt <- strsplit(t, "_")[[1]]
      d[[t]] <- as.numeric(d$grupo == pt[1] & d$periodo == pt[2])
    }

    for (tipo in names(fixos)) {
      cont <- cont + 1
      cache <- file.path(pasta_cache, sprintf("m%d_%s.rds", j, tipo))
      ini <- Sys.time()
      # Só reaproveita modelo salvo que tenha convergido
      r <- if (file.exists(cache) && !refazer) readRDS(cache) else NULL
      if (!is.null(r) && r$diag$convergencia == 0 && r$diag$hessiana_ok) {
        origem <- "lido do disco"
      } else {
        f <- as.formula(paste("casos ~", fixos[[tipo]],
                              "+ offset(log_populacao) + (1 | municipio)"))
        m <- glmmTMB::glmmTMB(f, data = d,
                              family = glmmTMB::nbinom2(link = "log"),
                              dispformula = ~ ano_fator + regiao,
                              sparseX = c(cond = TRUE, disp = TRUE),
                              control = glmmTMB::glmmTMBControl(
                                optCtrl = list(iter.max = 3000, eval.max = 3000)))
        co <- summary(m)$coefficients$cond
        k <- grep("^grupo|^G[2-5]_P", rownames(co))
        r <- list(
          coef = tibble::tibble(
            estratificador = e, modelo = tipo, termo = rownames(co)[k],
            irr = exp(co[k, 1]),
            li = exp(co[k, 1] - 1.96 * co[k, 2]),
            ls = exp(co[k, 1] + 1.96 * co[k, 2]),
            p = co[k, 4]),
          diag = tibble::tibble(
            estratificador = e, modelo = tipo,
            hessiana_ok = isTRUE(m$sdr$pdHess),
            convergencia = m$fit$convergence,
            logLik = as.numeric(logLik(m)), gl = attr(logLik(m), "df"),
            n = nobs(m)))
        saveRDS(r, cache)
        rm(m)
        invisible(gc())
        origem <- "ajustado"
      }
      coefs[[cont]] <- r$coef
      diag[[cont]] <- r$diag
      message(sprintf("   %2d/%d  %-27s %-10s %s (%.1f min)", cont, total, e,
                      tipo, origem,
                      as.numeric(difftime(Sys.time(), ini, units = "mins"))))
    }
  }
  coefs <- bind_rows(coefs)
  diag <- bind_rows(diag)

  # O gradiente muda entre períodos? (razão de verossimilhança)
  lrt <- diag |>
    filter(modelo %in% c("ajustado", "interacao")) |>
    select(estratificador, modelo, logLik, gl) |>
    tidyr::pivot_wider(names_from = modelo, values_from = c(logLik, gl)) |>
    transmute(estratificador,
              qui2 = 2 * (logLik_interacao - logLik_ajustado),
              gl = gl_interacao - gl_ajustado,
              p = pchisq(qui2, gl, lower.tail = FALSE))

  # ==========================================================
  # Salvar
  # ==========================================================
  saveRDS(list(decomposicao = dec, cix_regional = proprio, modelos = coefs,
               diagnostico = diag, interacao_periodo = lrt,
               periodos = periodos,
               parametros = list(n_boot = n_boot, semente = semente)),
          file.path(pasta_sl, "br_101_decomposicao_modelos.rds"))
  salvar <- function(x, nome) {
    write.csv2(x, file.path(pasta_tab, nome), row.names = FALSE,
               fileEncoding = "UTF-8")
  }
  salvar(dec, "br_101_decomposicao_cix.csv")
  salvar(proprio, "br_101_cix_por_regiao.csv")
  salvar(coefs, "br_101_modelos_2014_2025.csv")
  salvar(diag, "br_101_diagnostico_modelos.csv")
  salvar(lrt, "br_101_interacao_periodo.csv")

  # ==========================================================
  # Resultados na tela
  # ==========================================================
  message("\n===== RESULTADOS =====")
  message("\n1) CIX x 100: total = entre regiões + dentro das regiões")
  mostrar(dec |>
            mutate(txt = fmt(cix, li, ls)) |>
            select(estratificador, ano, componente, txt) |>
            tidyr::pivot_wider(names_from = componente, values_from = txt))

  message("\n2) Modelos: IRR do G5 em relação ao G1, 2014-2025")
  mostrar(coefs |>
            filter(termo == "grupoG5") |>
            transmute(estratificador, modelo, IRR = fmt(irr, li, ls, 2)))

  message("\n3) Tendência por grupo (modelo ajustado)")
  mostrar(coefs |>
            filter(modelo == "tendencia") |>
            transmute(estratificador, IRR = fmt(irr, li, ls, 2),
                      p = signif(p, 2)))

  message("\n4) IRR ajustada do G5 em cada período")
  mostrar(coefs |>
            filter(modelo == "interacao", grepl("^G5", termo)) |>
            mutate(periodo = periodos[sub("G5_", "", termo)],
                   IRR = fmt(irr, li, ls, 2)) |>
            select(estratificador, periodo, IRR) |>
            tidyr::pivot_wider(names_from = periodo, values_from = IRR))

  message("\n5) Teste de interação grupo x período")
  mostrar(lrt |> mutate(qui2 = round(qui2, 1), p = signif(p, 2)))

  message("\n6) Modelos com problema de convergência (ideal: nenhum)")
  mostrar(diag |>
            filter(!hessiana_ok | convergencia != 0) |>
            select(estratificador, modelo, hessiana_ok, convergencia))

  message("\nPronto. Os resultados estão em ", pasta_tab, " (arquivos br_101_*).")
  invisible(NULL)
}

executar_etapa101()
