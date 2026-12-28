# ============================================================
# 112. Sensibilidade: tendência, tipologia e dependência espacial
#
# A. Tendência do CIX e de suas parcelas sem os anos extremos e com
#    ajuste pela incidência nacional do ano.
# B. Tipologia (vulnerabilidade x incidência) com taxas suavizadas.
# C. Modelos da etapa 111 (casos, com urbanização) trocando o efeito da
#    região pelo da unidade da federação (UF), e autocorrelação espacial
#    (Moran) dos interceptos municipais nos dois modelos.
# D. Modelo de erro espacial (SEM) por município, em 2014-2019 e em
#    2022-2025: log da incidência, com urbanização e região. Considera
#    a dependência entre vizinhos ao estimar os intervalos.
#
# Lê as saídas das etapas 101, 106, 108 e 111. Rode depois delas.
# Cada modelo fica salvo em etapa112_cache; se parar, rode de novo.
# ============================================================

executar_etapa112 <- function(indicadores = 1:5) {
  for (p in c("dplyr", "tidyr", "glmmTMB", "spdep", "spatialreg")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages(library(dplyr))
  sl <- "dados_tratados/serie_longa"
  tab <- "resultados/tabelas"
  cache <- file.path(sl, "etapa112_cache")
  dir.create(cache, showWarnings = FALSE, recursive = TRUE)
  dir.create(tab, showWarnings = FALSE, recursive = TRUE)
  salvar <- function(x, nome) utils::write.csv2(
    x, file.path(tab, paste0("br_112_", nome, ".csv")), row.names = FALSE, fileEncoding = "UTF-8")
  mostrar <- function(x) print(as.data.frame(x), row.names = FALSE)

  e106 <- readRDS(file.path(sl, "br_106_analise_final.rds"))
  painel <- e106$painel

  # ---------------- A. Tendência ----------------
  inc <- painel |> group_by(ano) |> summarise(taxa = 1e5 * sum(casos) / sum(populacao))
  med <- e106$medidas |> filter(cenario == "S0", medida %in% c("CIX", "entre", "dentro")) |>
    left_join(inc, by = "ano")
  ajuste <- function(d, com_inc = FALSE, peso = TRUE) {
    d$w <- if (peso) 1 / d$ep^2 else rep(1, nrow(d))
    m <- if (com_inc) lm(valor ~ ano + log(taxa), data = d, weights = w) else
      lm(valor ~ ano, data = d, weights = w)
    s <- summary(m)$coefficients["ano", ]; ic <- confint(m)["ano", ]
    tibble::tibble(anual = s[1], li = ic[1], ls = ic[2], p = s[4])
  }
  versoes <- list(
    "Todos os anos" = \(d) ajuste(d),
    "Sem 2020 e 2021" = \(d) ajuste(filter(d, !ano %in% 2020:2021)),
    "Sem 2024 e 2025" = \(d) ajuste(filter(d, !ano %in% 2024:2025)),
    "Sem 2017 e 2018" = \(d) ajuste(filter(d, !ano %in% 2017:2018)),
    "Ajustada pela incidência nacional" = \(d) ajuste(d, com_inc = TRUE),
    "Sem ponderação" = \(d) ajuste(d, peso = FALSE))
  tend <- bind_rows(lapply(names(versoes), \(v) med |> group_by(estratificador, medida) |>
    group_modify(~ versoes[[v]](.x)) |> ungroup() |> mutate(versao = v)))
  salvar(tend, "tendencia_sensibilidade")
  message("A. Tendência do CIX de renda e das parcelas")
  mostrar(tend |> filter(estratificador == "Renda") |> mutate(across(where(is.double), ~ round(.x, 3))))

  # ---------------- B e C usam estes dados ----------------
  estrat <- readRDS(file.path(sl, "br_101_painel_corrigido_2014_2025.rds"))$estratificadores
  sinais <- c("Renda" = 1, "Escolaridade" = 1, "Privação de água" = -1,
              "Privação de esgotamento" = -1, "Privação de coleta de lixo" = -1)
  grupos <- estrat |> filter(estratificador %in% names(sinais)) |>
    group_by(estratificador, censo_ref) |>
    mutate(posto = sinais[estratificador] * valor, grupo_num = ntile(posto, 5),
           pior = ntile(-posto, 3) == 3) |> ungroup()

  # ---------------- B. Tipologia suavizada ----------------
  t108 <- readRDS("dados_tratados/integracao_nacional/br_108_mapas_incidencia.rds")
  tx <- t108$taxas_municipais |> filter(!periodo %in% as.character(2022:2025)) |>
    transmute(codigo_ibge = as.character(codigo_ibge), taxa_eb_local)
  bruta <- painel |> filter(ano >= 2022) |> group_by(codigo_ibge) |>
    summarise(taxa = 1e5 * sum(casos) / sum(populacao))
  esc <- grupos |> filter(censo_ref == 2022) |> group_by(codigo_ibge) |>
    summarise(escore = sum(pior))
  tip <- esc |> inner_join(bruta, by = "codigo_ibge") |> inner_join(tx, by = "codigo_ibge") |>
    mutate(t_bruta = ntile(taxa, 3), t_suave = ntile(taxa_eb_local, 3))
  stopifnot(nrow(tip) == 5570, sum(tip$escore >= 3 & tip$t_bruta == 3) == 191)
  resumo <- tibble::tibble(
    alta_bruta = sum(tip$escore >= 3 & tip$t_bruta == 3),
    alta_suave = sum(tip$escore >= 3 & tip$t_suave == 3),
    nos_dois = sum(tip$escore >= 3 & tip$t_suave == 3 & tip$t_bruta == 3))
  salvar(resumo, "tipologia_suavizada")
  message("\nB. Vulnerabilidade alta e incidência alta: taxa bruta, suavizada e nas duas")
  mostrar(resumo)

  # ---------------- C. Modelos com UF e Moran ----------------
  urb <- readRDS(file.path(sl, "br_111_modelos_urbanizacao.rds"))$urbanizacao
  viz <- readRDS("dados_brutos/malhas/vizinhos_rainha_municipios_2022.rds")
  regioes <- c("Sudeste", "Norte", "Nordeste", "Sul", "Centro-Oeste")
  esp <- c(regiao = "grupo + u1 + u2 + regiao * ano_fator",
           uf = "grupo + u1 + u2 + uf + regiao:ano_fator")
  res <- list()
  for (j in indicadores) for (v in names(esp)) {
    e <- names(sinais)[j]; arq <- file.path(cache, sprintf("m%d_%s.rds", j, v)); ini <- Sys.time()
    if (!file.exists(arq)) {
      d <- painel |>
        inner_join(grupos |> filter(estratificador == e), by = c("codigo_ibge", "censo_ref")) |>
        inner_join(urb, by = c("codigo_ibge", "censo_ref")) |>
        mutate(grupo = factor(paste0("G", grupo_num), levels = paste0("G", 1:5)),
               municipio = factor(codigo_ibge), ano_fator = factor(ano),
               regiao = factor(regiao, levels = regioes),
               uf = relevel(factor(substr(codigo_ibge, 1, 2)), "35"), log_pop = log(populacao))
      stopifnot(nrow(d) == 66840)
      f <- if (v == "uf") {
        # efeito de UF (constante) mais efeito de cada ano em cada região
        for (r in regioes) for (a in 2015:2025)
          d[[paste0("ra_", match(r, regioes), "_", a)]] <- as.numeric(d$regiao == r & d$ano == a)
        ra <- grep("^ra_", names(d), value = TRUE)
        as.formula(paste("casos ~ grupo + u1 + u2 + uf +", paste(ra, collapse = " + "),
                         "+ offset(log_pop) + (1 | municipio)"))
      } else as.formula(paste("casos ~", esp[[v]], "+ offset(log_pop) + (1 | municipio)"))
      m <- glmmTMB::glmmTMB(f, data = d, family = glmmTMB::nbinom2(link = "log"),
        dispformula = ~ ano_fator + regiao, sparseX = c(cond = TRUE, disp = TRUE),
        control = glmmTMB::glmmTMBControl(profile = TRUE,
                                          optCtrl = list(iter.max = 3000, eval.max = 3000)))
      co <- summary(m)$coefficients$cond; k <- grep("^grupo", rownames(co))
      re <- glmmTMB::ranef(m)$cond$municipio
      saveRDS(list(coef = tibble::tibble(estratificador = e, modelo = v, termo = rownames(co)[k],
          irr = exp(co[k, 1]), li = exp(co[k, 1] - 1.96 * co[k, 2]), ls = exp(co[k, 1] + 1.96 * co[k, 2])),
        diag = tibble::tibble(estratificador = e, modelo = v, convergencia = m$fit$convergence,
          hessiana_ok = isTRUE(m$sdr$pdHess), logLik = as.numeric(logLik(m)), gl = attr(logLik(m), "df")),
        interceptos = tibble::tibble(codigo_ibge = rownames(re), re = re[[1]])), arq)
      rm(m); invisible(gc())
    }
    res[[paste(j, v)]] <- readRDS(arq)
    message(sprintf("   %-27s %-7s (%.1f min)", e, v, as.numeric(difftime(Sys.time(), ini, units = "mins"))))
  }
  if (length(indicadores) < 5) return(invisible(NULL))
  # Moran dos interceptos municipais (vizinhança por contiguidade)
  lw <- spdep::nb2listw(viz$nb, style = "W", zero.policy = TRUE)
  moran <- bind_rows(lapply(res, function(r) {
    x <- r$interceptos$re[match(viz$chave, r$interceptos$codigo_ibge)]
    stopifnot(!anyNA(x))
    t <- spdep::moran.test(x, lw, zero.policy = TRUE)
    tibble::tibble(estratificador = r$diag$estratificador, modelo = r$diag$modelo,
                   moran = unname(t$estimate[1]), p = t$p.value)
  }))
  salvar(moran, "moran_interceptos"); message("\nMoran dos interceptos municipais"); mostrar(moran)
  coefs <- bind_rows(lapply(res, `[[`, "coef")); diag <- bind_rows(lapply(res, `[[`, "diag"))
  salvar(coefs, "modelos_uf"); salvar(diag, "diagnostico")
  # ---------------- D. Erro espacial ----------------
  sem <- list()
  for (e in names(sinais)) for (pr in c("P1", "P3")) {
    ce <- if (pr == "P1") 2010 else 2022
    d <- painel |> filter(periodo == pr) |> group_by(codigo_ibge, regiao) |>
      summarise(casos = sum(casos), pa = sum(populacao), .groups = "drop") |>
      inner_join(grupos |> filter(estratificador == e, censo_ref == ce), by = "codigo_ibge") |>
      inner_join(urb |> filter(censo_ref == ce), by = "codigo_ibge") |>
      mutate(grupo = factor(paste0("G", grupo_num), levels = paste0("G", 1:5)),
             y = log(1e5 * (casos + 0.5) / pa))
    d <- d[match(viz$chave, d$codigo_ibge), ]; stopifnot(!anyNA(d$y), nrow(d) == 5570)
    f <- y ~ grupo + u1 + u2 + regiao
    m0 <- lm(f, data = d)
    m1 <- spatialreg::errorsarlm(f, data = d, listw = lw, method = "Matrix", zero.policy = TRUE)
    k <- spdep::moran.test(residuals(m1), lw, zero.policy = TRUE)
    linha <- function(m, nome, b, ep) tibble::tibble(estratificador = e, periodo = pr, modelo = nome,
      razao = exp(b), li = exp(b - 1.96 * ep), ls = exp(b + 1.96 * ep))
    c0 <- summary(m0)$coefficients["grupoG5", 1:2]; c1 <- summary(m1)$Coef["grupoG5", 1:2]
    sem[[paste(e, pr)]] <- bind_rows(linha(m0, "sem termo espacial", c0[1], c0[2]),
      linha(m1, "erro espacial", c1[1], c1[2]) |>
        mutate(lambda = unname(m1$lambda), moran_residuo = unname(k$estimate[1])))
  }
  sem <- bind_rows(sem); salvar(sem, "erro_espacial")
  message("\nD. Razão de incidência do G5: modelo comum e de erro espacial")
  mostrar(sem |> mutate(across(where(is.double), ~ round(.x, 2))))

  saveRDS(list(erro_espacial = sem, tendencia = tend, tipologia = resumo, modelos = coefs, diagnostico = diag, moran = moran,
               interceptos = lapply(res, `[[`, "interceptos")),
          file.path(sl, "br_112_sensibilidade.rds"))
  message("\nC. IRR do G5, com região e com UF")
  mostrar(coefs |> filter(termo == "grupoG5") |> mutate(across(where(is.double), ~ round(.x, 2))))
  mostrar(diag)
  invisible(NULL)
}
executar_etapa112(getOption("etapa112_indicadores", 1:5))
