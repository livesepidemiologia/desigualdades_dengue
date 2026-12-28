# ============================================================
# 111. Modelos ajustados também pela urbanização e pela cobertura da
#      Estratégia Saúde da Família, 2014-2025
#
# Pergunta: quanto da associação entre condição socioambiental e dengue
# se mantém entre municípios com urbanização parecida? E com cobertura
# parecida da atenção primária?
#
# Urbanização: % da população em domicílios urbanos. Censo 2010 (SIDRA
#   202) para 2014-2019 e Censo 2022 (SIDRA 9923) para 2020-2025.
#   Municípios criados após 2010 recebem o valor do município de origem.
# Cobertura da Saúde da Família: equipes cadastradas no CNES em junho de
#   cada ano x 3.450 pessoas / população, limitada a 100%. TabNet
#   "CNES - Equipes de Saúde", tipos ESF (01 a 03, 12 a 15, 24 a 39 e 70).
#
# Modelos (binomial negativo misto, iguais aos das etapas 106 e 110):
#   urb          casos, grupo + urbanização (linear e quadrática)
#   urb_aps      igual, mais cobertura da Saúde da Família
#   urb_periodo  igual ao urb, com efeito do grupo por período
#   int_total    internações, população total, com urbanização
#   int_semplano internações, população sem plano, com urbanização
#
# Lê dados_brutos/situacao_domicilio/populacao_urbana_2010_2022.csv
# (se faltar, baixa do IBGE) e
# dados_brutos/cnes/equipes_saude_familia_junho_2014_2025.csv.
# Cada modelo fica salvo em etapa111_cache; se parar, rode de novo.
# ============================================================

executar_etapa111 <- function(indicadores = 1:5, refazer = FALSE) {

  for (p in c("dplyr", "tidyr", "tibble", "glmmTMB")) {
    if (!requireNamespace(p, quietly = TRUE)) stop("Instale o pacote ", p)
  }
  suppressPackageStartupMessages(library(dplyr))
  largura <- options(width = 200)
  on.exit(options(largura), add = TRUE)
  mostrar <- function(x) print(as.data.frame(x), row.names = FALSE)
  pasta_sl <- "dados_tratados/serie_longa"
  pasta_tab <- "resultados/tabelas"
  pasta_cache <- file.path(pasta_sl, "etapa111_cache")
  dir.create(pasta_cache, showWarnings = FALSE, recursive = TRUE)
  dir.create(pasta_tab, showWarnings = FALSE, recursive = TRUE)
  salvar <- function(x, nome) {
    write.csv2(x, file.path(pasta_tab, paste0("br_111_", nome, ".csv")),
               row.names = FALSE, fileEncoding = "UTF-8")
  }

  # ==========================================================
  message("1. População urbana (Censos 2010 e 2022)...")
  # ==========================================================
  arq_urb <- "dados_brutos/situacao_domicilio/populacao_urbana_2010_2022.csv"
  if (!file.exists(arq_urb)) {
    if (!requireNamespace("jsonlite", quietly = TRUE)) stop("Instale o pacote jsonlite")
    dir.create(dirname(arq_urb), showWarnings = FALSE, recursive = TRUE)
    options(timeout = max(600, getOption("timeout")))
    pegar <- function(tab, ano, classe) {
      j <- jsonlite::fromJSON(utils::URLencode(paste0(
        "https://servicodados.ibge.gov.br/api/v3/agregados/", tab, "/periodos/", ano,
        "/variaveis/93?localidades=N6[all]&classificacao=", classe)), simplifyVector = FALSE)
      bind_rows(lapply(j[[1]]$resultados, function(r) {
        cl <- Filter(function(k) k$id == "1", r$classificacoes)[[1]]$categoria[[1]]
        tibble::tibble(codigo_ibge = vapply(r$series, function(s) s$localidade$id, ""),
                       cat = cl,
                       v = vapply(r$series, function(s) as.numeric(s$serie[[1]]), 0))
      })) |> tidyr::pivot_wider(names_from = cat, values_from = v)
    }
    u22 <- pegar(9923, 2022, "1[6795,1]") |> rename(pop_total_2022 = Total, pop_urbana_2022 = Urbana)
    u10 <- pegar(202, 2010, "2[0]|1[0,1]") |> rename(pop_total_2010 = Total, pop_urbana_2010 = Urbana)
    write.csv2(left_join(u22, u10, by = "codigo_ibge"), arq_urb, row.names = FALSE, na = "", quote = FALSE)
  }
  u <- utils::read.csv2(arq_urb, colClasses = c(codigo_ibge = "character"))
  stopifnot(nrow(u) == 5570,
            sum(u$pop_total_2022) == 203080756, sum(u$pop_total_2010, na.rm = TRUE) == 190755799)
  origem <- c("1504752" = "1506807",   # Mojuí dos Campos: Santarém
              "4212650" = "4209409",   # Pescaria Brava: Laguna
              "4220000" = "4207007",   # Balneário Rincão: Içara
              "4314548" = "4302105",   # Pinto Bandeira: Bento Gonçalves
              "5006275" = "5003256")   # Paraíso das Águas: Costa Rica
  stopifnot(setequal(u$codigo_ibge[is.na(u$pop_total_2010)], names(origem)))
  u <- u |> mutate(p10 = 100 * pop_urbana_2010 / pop_total_2010, p22 = 100 * pop_urbana_2022 / pop_total_2022)
  k <- match(names(origem), u$codigo_ibge)
  u$p10[k] <- u$p10[match(origem, u$codigo_ibge)]
  urb <- bind_rows(u |> transmute(codigo_ibge, censo_ref = 2010L, urbana = p10),
                   u |> transmute(codigo_ibge, censo_ref = 2022L, urbana = p22)) |>
    group_by(censo_ref) |>
    mutate(u1 = (urbana - 65) / 20, u2 = u1^2) |>
    ungroup()
  stopifnot(!anyNA(urb$urbana), all(urb$urbana >= 0 & urb$urbana <= 100))

  painel <- readRDS(file.path(pasta_sl, "br_106_analise_final.rds"))$painel |>
    mutate(pop_sem_plano = populacao * (1 - cobertura))
  arq_esf <- "dados_brutos/cnes/equipes_saude_familia_junho_2014_2025.csv"
  if (!file.exists(arq_esf)) stop("Falta o arquivo ", arq_esf)
  esf <- utils::read.csv2(arq_esf, colClasses = "character") |>
    tidyr::pivot_longer(-cod6, names_to = "ano", names_prefix = "esf_", values_to = "equipes") |>
    mutate(ano = as.integer(ano), equipes = as.numeric(gsub("[.]", "", equipes)),
           cod6 = case_when(substr(cod6, 1, 2) == "53" ~ "530010", cod6 == "510183" ~ "510792",
                            TRUE ~ cod6)) |>
    group_by(cod6, ano) |> summarise(equipes = sum(equipes), .groups = "drop")
  painel <- painel |> left_join(esf, by = c("cod6", "ano")) |>
    mutate(equipes = coalesce(equipes, 0), cob_esf = pmin(100, 100 * 3450 * equipes / populacao),
           a1 = (cob_esf - 80) / 20, a2 = a1^2)
  fora <- anti_join(esf, painel, by = c("cod6", "ano"))
  message("   Equipes no painel: ", sum(painel$equipes), "; fora do painel: ", sum(fora$equipes))
  estrat <- readRDS(file.path(pasta_sl, "br_101_painel_corrigido_2014_2025.rds"))$estratificadores
  regioes <- c("Sudeste", "Norte", "Nordeste", "Sul", "Centro-Oeste")
  sinais <- c("Renda" = 1, "Escolaridade" = 1, "Privação de água" = -1,
              "Privação de esgotamento" = -1, "Privação de coleta de lixo" = -1)
  grupos <- estrat |>
    filter(estratificador %in% names(sinais)) |>
    group_by(estratificador, censo_ref) |>
    mutate(grupo_num = dplyr::ntile(sinais[estratificador] * valor, 5),
           posto = sinais[estratificador] * valor) |>
    ungroup() |>
    select(codigo_ibge, estratificador, censo_ref, grupo_num, posto)

  desc <- grupos |> inner_join(urb, by = c("codigo_ibge", "censo_ref")) |>
    group_by(estratificador, censo_ref) |>
    summarise(spearman = cor(posto, urbana, method = "spearman"),
              urbana_G1 = median(urbana[grupo_num == 1]), urbana_G5 = median(urbana[grupo_num == 5]),
              .groups = "drop")
  desc_esf <- grupos |> filter(estratificador == "Renda") |>
    inner_join(painel, by = c("codigo_ibge", "censo_ref")) |>
    group_by(periodo, grupo_num) |>
    summarise(cob_ponderada = 100 * sum(pmin(3450 * equipes, populacao)) / sum(populacao),
              mediana = median(cob_esf), .groups = "drop")
  message("   Cobertura da Saúde da Família por grupo de renda:")
  mostrar(desc_esf |> mutate(across(where(is.double), ~ round(.x, 1))))
  message("   Correlação com a urbanização e mediana de % urbana em G1 e G5:")
  mostrar(desc |> mutate(across(where(is.double), ~ round(.x, 2))))

  # ==========================================================
  message("\n2. Modelos (25 no total)...")
  # ==========================================================
  periodo_termos <- paste(as.vector(outer(paste0("G", 2:5), paste0("P", 1:3), paste, sep = "_")), collapse = " + ")
  esp <- tibble::tribble(
    ~modelo,       ~desfecho,      ~pop,             ~rhs,
    "urb",         "casos",        "populacao",      "grupo + u1 + u2",
    "urb_aps",     "casos",        "populacao",      "grupo + u1 + u2 + a1 + a2",
    "urb_periodo", "casos",        "populacao",      paste(periodo_termos, "+ u1 + u2"),
    "int_total",   "internacoes",  "populacao",      "grupo + u1 + u2",
    "int_semplano","internacoes",  "pop_sem_plano",  "grupo + u1 + u2")
  res <- list(); diag <- list(); n <- 0
  for (j in indicadores) {
    e <- names(sinais)[j]
    d0 <- painel |>
      inner_join(grupos |> filter(estratificador == e), by = c("codigo_ibge", "censo_ref")) |>
      inner_join(urb, by = c("codigo_ibge", "censo_ref")) |>
      mutate(grupo = factor(paste0("G", grupo_num), levels = paste0("G", 1:5)),
             municipio = factor(codigo_ibge), ano_fator = factor(ano),
             regiao = factor(regiao, levels = regioes))
    for (g in 2:5) for (pr in paste0("P", 1:3)) {
      d0[[paste0("G", g, "_", pr)]] <- as.numeric(d0$grupo_num == g & d0$periodo == pr)
    }
    stopifnot(nrow(d0) == 66840)
    for (i in seq_len(nrow(esp))) {
      n <- n + 1
      cache <- file.path(pasta_cache, sprintf("m%d_%s.rds", j, esp$modelo[i]))
      ini <- Sys.time()
      r <- if (file.exists(cache) && !refazer) readRDS(cache) else NULL
      if (is.null(r) || r$diag$convergencia != 0 || !r$diag$hessiana_ok) {
        d0$log_pop <- log(d0[[esp$pop[i]]])
        # profile = TRUE só acelera: o resultado é o mesmo do ajuste comum.
        m <- glmmTMB::glmmTMB(
          as.formula(paste(esp$desfecho[i], "~", esp$rhs[i],
                           "+ regiao * ano_fator + offset(log_pop) + (1 | municipio)")),
          data = d0, family = glmmTMB::nbinom2(link = "log"),
          dispformula = ~ ano_fator + regiao, sparseX = c(cond = TRUE, disp = TRUE),
          control = glmmTMB::glmmTMBControl(
            profile = TRUE, optCtrl = list(iter.max = 3000, eval.max = 3000)))
        co <- summary(m)$coefficients$cond
        k <- grep("^grupo|^G[2-5]_|^[ua][12]$", rownames(co))
        r <- list(
          coef = tibble::tibble(estratificador = e, modelo = esp$modelo[i], termo = rownames(co)[k],
                                irr = exp(co[k, 1]), li = exp(co[k, 1] - 1.96 * co[k, 2]),
                                ls = exp(co[k, 1] + 1.96 * co[k, 2]), p = co[k, 4]),
          diag = tibble::tibble(estratificador = e, modelo = esp$modelo[i],
                                hessiana_ok = isTRUE(m$sdr$pdHess), convergencia = m$fit$convergence,
                                logLik = as.numeric(logLik(m)), gl = attr(logLik(m), "df"), n = nobs(m)))
        saveRDS(r, cache)
        rm(m); invisible(gc())
      }
      res[[n]] <- r$coef; diag[[n]] <- r$diag
      message(sprintf("   %2d/25  %-27s %-12s (%.1f min)", n, e, esp$modelo[i],
                      as.numeric(difftime(Sys.time(), ini, units = "mins"))))
    }
  }
  if (length(indicadores) < 5) return(invisible(NULL))
  res <- bind_rows(res); diag <- bind_rows(diag)
  lrt <- diag |> filter(modelo %in% c("urb", "urb_periodo")) |>
    select(estratificador, modelo, logLik, gl) |>
    tidyr::pivot_wider(names_from = modelo, values_from = c(logLik, gl)) |>
    transmute(estratificador, qui2 = 2 * (logLik_urb_periodo - logLik_urb),
              gl = gl_urb_periodo - gl_urb, p = pchisq(qui2, gl, lower.tail = FALSE))

  saveRDS(list(urbanizacao = urb, descritivo = desc, descritivo_esf = desc_esf, modelos = res, diagnostico = diag, interacao = lrt),
          file.path(pasta_sl, "br_111_modelos_urbanizacao.rds"))
  salvar(res, "modelos"); salvar(diag, "diagnostico"); salvar(desc, "descritivo"); salvar(desc_esf, "descritivo_esf"); salvar(lrt, "interacao")

  message("\n===== RESULTADOS: IRR do G5 em relação ao G1 =====")
  f <- function(x, li, ls) sprintf("%.2f [%.2f; %.2f]", x, li, ls)
  mostrar(res |> filter(termo == "grupoG5") |> mutate(txt = f(irr, li, ls)) |>
            select(estratificador, modelo, txt) |> tidyr::pivot_wider(names_from = modelo, values_from = txt))
  mostrar(res |> filter(grepl("^G5_P", termo)) |> mutate(txt = f(irr, li, ls)) |>
            select(estratificador, termo, txt) |> tidyr::pivot_wider(names_from = termo, values_from = txt))
  mostrar(lrt)
  message("Modelos convergidos: ", sum(diag$convergencia == 0 & diag$hessiana_ok), " de 25")
  message("Pronto.")
  invisible(NULL)
}

executar_etapa111()
