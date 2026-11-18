# ============================================================
# 82 — Medidas-resumo de desigualdade
# Brasil, 2022–2025 | Cenário A | seis estratificadores
# VERSÃO CORRIGIDA: SII principal ponderado pela população
# VERSÃO 3: RII por quasi-Poisson (log-linear, offset da população)
#
# SII  (índice angular, regressão linear ponderada pela população)
# RII  (quasi-Poisson: exp do coeficiente do ridit)
# SII e RII da binomial negativa ficam só para comparação
# CIX  (índice de concentração, x 100)
# MAD  (diferença média absoluta, ponderada e não ponderada)
# Mudança anual média do SII e do CIX
#
# Sensibilidade embutida:
#   S0 regra atual, conjunto completo (principal)
#   S1 classificações 10–12, conjunto completo
#   S2 regra atual, sem ES, DF parcial e MT sinalizados
#
# Mesma base e mesmos numeradores da etapa 60.
# Não altera as bases anteriores.
# ============================================================

executar_etapa82 <- function(n_boot = 500, semente = 2026) {
  
  pacotes <- c("dplyr", "tidyr", "tibble", "MASS")
  
  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]
  
  if (length(faltantes) > 0) {
    stop("Instale os pacotes: ", paste(faltantes, collapse = ", "),
         call. = FALSE)
  }
  
  suppressPackageStartupMessages(library(dplyr))
  
  pasta <- "dados_tratados/integracao_nacional"
  relatorios <- "resultados/tabelas"
  
  arquivos <- c(
    etapa59 = file.path(
      pasta, "br_59_sensibilidade_municipios_sem_registros.rds"
    ),
    etapa56 = file.path(
      pasta, "br_56_estratificadores_referencia_2022.rds"
    )
  )
  
  if (any(!file.exists(arquivos))) {
    stop("Arquivos não encontrados:\n",
         paste(arquivos[!file.exists(arquivos)], collapse = "\n"))
  }
  
  mostrar <- function(x) {
    print(tibble::as_tibble(x), n = Inf, width = Inf)
  }
  
  # ----------------------------------------------------------
  # Funções de cálculo
  # ----------------------------------------------------------
  
  # Posição social média (ridit) ponderada pela população.
  # 0 = mais desfavorecido; 1 = mais favorecido.
  # Municípios empatados recebem a mesma posição.
  rankear <- function(valor, pop, crescente) {
    chave <- if (crescente) valor else -valor
    o <- order(chave)
    v <- chave[o]
    p <- pop[o]
    total <- sum(p)
    bloco <- match(v, unique(v))
    fim <- as.numeric(tapply(cumsum(p), bloco, max))
    tam <- as.numeric(tapply(p, bloco, sum))
    r_bloco <- (fim - tam / 2) / total
    r <- numeric(length(valor))
    r[o] <- r_bloco[bloco]
    r
  }
  
  # CIX para taxas com unidades agregadas, ponderado pela população.
  # Negativo: dengue concentrada nos mais desfavorecidos.
  calcular_cix <- function(casos, pop, r) {
    y <- casos / pop
    w <- pop / sum(pop)
    mu <- sum(w * y)
    r_med <- sum(w * r)
    2 * sum(w * (y - mu) * (r - r_med)) / mu
  }
  
  # SII principal: regressão linear da taxa municipal no ridit,
  # ponderada pela população (mesma ponderação do CIX).
  # SII = taxa prevista em r = 1 menos taxa prevista em r = 0.
  # Negativo: mais dengue no extremo desfavorecido.
  calcular_sii <- function(casos, pop, r) {
    y <- casos / pop * 1e5
    co <- lm.wfit(cbind(1, r), y, pop)$coefficients
    t0 <- co[[1]]
    t1 <- co[[1]] + co[[2]]
    
    # RII log-linear: Poisson com offset da população.
    # Pondera pelos casos esperados (proporcional à população)
    # e nunca prevê taxa negativa. Estimativa pontual igual à
    # da quasi-Poisson; o IC vem do bootstrap.
    rii <- tryCatch({
      ajuste <- suppressWarnings(glm.fit(
        x = cbind(1, r), y = casos,
        offset = log(pop), family = poisson()
      ))
      if (isTRUE(ajuste$converged)) exp(ajuste$coefficients[[2]])
      else NA_real_
    }, error = function(e) NA_real_)
    
    c(sii = co[[2]], t0 = t0, t1 = t1, rii = rii)
  }
  
  # Comparação: binomial negativa municipal sem ponderação
  # populacional (cada município pesa igual na verossimilhança).
  ajustar_nb <- function(d) {
    
    metodo <- "Binomial negativa"
    
    ajuste <- tryCatch(
      suppressWarnings(MASS::glm.nb(
        casos ~ ridit + offset(log(populacao)),
        data = d
      )),
      error = function(e) NULL
    )
    
    if (is.null(ajuste) || !isTRUE(ajuste$converged)) {
      metodo <- "Quasi-Poisson (binomial negativa não convergiu)"
      ajuste <- glm(
        casos ~ ridit + offset(log(populacao)),
        family = quasipoisson(),
        data = d
      )
    }
    
    b <- coef(ajuste)
    V <- vcov(ajuste)
    
    t0 <- exp(b[[1]])
    t1 <- exp(b[[1]] + b[[2]])
    
    sii <- (t1 - t0) * 1e5
    gradiente <- c(t1 - t0, t1)
    sii_ep <- sqrt(drop(t(gradiente) %*% V %*% gradiente)) * 1e5
    
    ep_log <- sqrt(V[2, 2])
    
    tibble::tibble(
      nb_metodo = metodo,
      nb_sii = sii,
      nb_sii_li = sii - 1.96 * sii_ep,
      nb_sii_ls = sii + 1.96 * sii_ep,
      nb_rii = exp(b[[2]]),
      nb_rii_li = exp(b[[2]] - 1.96 * ep_log),
      nb_rii_ls = exp(b[[2]] + 1.96 * ep_log)
    )
  }
  
  # MAD entre os cinco grupos da etapa 56 (formato WHO HEAT).
  calcular_mad <- function(d) {
    g <- d |>
      group_by(grupo) |>
      summarise(casos = sum(casos), pop = sum(populacao),
                .groups = "drop") |>
      mutate(taxa = casos / pop * 1e5, peso = pop / sum(pop))
    mu <- sum(g$casos) / sum(g$pop) * 1e5
    tibble::tibble(
      taxa_nacional = mu,
      mad_ponderada = sum(g$peso * abs(g$taxa - mu)),
      mad_nao_ponderada = mean(abs(g$taxa - mu))
    )
  }
  
  # ----------------------------------------------------------
  message("1/6 — Lendo a base e os grupos de referência...")
  # ----------------------------------------------------------
  
  etapa59 <- readRDS(arquivos[["etapa59"]])
  etapa56 <- readRDS(arquivos[["etapa56"]])
  
  if (!is.data.frame(etapa59$base) ||
      !is.data.frame(etapa56$atribuicao_municipal)) {
    stop("Estrutura inesperada nos arquivos das etapas 56 ou 59.")
  }
  
  atribuicoes <- etapa56$atribuicao_municipal |>
    transmute(
      codigo_ibge = as.character(codigo_ibge),
      estratificador,
      valor_2022,
      grupo = quintil
    )
  
  # Direção social do ranking (r = 0 é o extremo desfavorecido)
  orientacao <- tibble::tribble(
    ~estratificador,              ~crescente, ~extremo_r0,                 ~extremo_r1,
    "Renda",                      TRUE,       "Menor renda",               "Maior renda",
    "Escolaridade",               TRUE,       "Menor escolaridade",        "Maior escolaridade",
    "Privação de água",           FALSE,      "Maior privação",            "Menor privação",
    "Privação de esgotamento",    FALSE,      "Maior privação",            "Menor privação",
    "Privação de coleta de lixo", FALSE,      "Maior privação",            "Menor privação",
    "Densidade demográfica",      TRUE,       "Menor densidade",           "Maior densidade"
  )
  
  if (!setequal(unique(atribuicoes$estratificador),
                orientacao$estratificador)) {
    stop("A etapa 56 não contém exatamente os seis estratificadores.")
  }
  
  # ----------------------------------------------------------
  message("2/6 — Preparando numeradores e cenários...")
  # ----------------------------------------------------------
  
  analise <- etapa59$base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    mutate(
      codigo_ibge = as.character(codigo_ibge),
      registros_atual = as.numeric(casos_fonte_sensibilidade_59),
      registros_10_12 = if_else(
        zero_registros_atribuido_59, 0, as.numeric(classificados_a)
      ),
      sinalizado = residente_es_59 %in% TRUE |
        flag_df_parcial %in% TRUE |
        flag_territorio_mt %in% TRUE
    )
  
  if (anyDuplicated(analise[c("codigo_ibge", "ano")]) ||
      !setequal(unique(analise$ano), 2022:2025) ||
      any(analise$populacao <= 0) ||
      anyNA(analise$registros_atual) ||
      anyNA(analise$registros_10_12)) {
    stop("Base de análise inválida. Confira a etapa 59.")
  }
  
  expandida <- analise |>
    select(codigo_ibge, ano, populacao,
           registros_atual, registros_10_12, sinalizado) |>
    left_join(atribuicoes, by = "codigo_ibge",
              relationship = "many-to-many") |>
    left_join(orientacao, by = "estratificador")
  
  if (anyNA(expandida$grupo) || anyNA(expandida$valor_2022)) {
    stop("Há municípios sem grupo ou sem valor de 2022. ",
         "Nenhum município foi excluído automaticamente.")
  }
  
  cenarios <- tibble::tribble(
    ~cenario, ~descricao,                                   ~numerador,        ~excluir_sinalizados,
    "S0",     "Regra atual, conjunto completo (principal)", "registros_atual", FALSE,
    "S1",     "Classificações 10–12, conjunto completo",    "registros_10_12", FALSE,
    "S2",     "Regra atual, sem ES, DF parcial e MT",       "registros_atual", TRUE
  )
  
  combinacoes <- tidyr::expand_grid(
    cenario = cenarios$cenario,
    estratificador = orientacao$estratificador,
    ano = 2022:2025
  )
  
  # ----------------------------------------------------------
  message("3/6 — Calculando SII, RII, CIX e MAD (",
          nrow(combinacoes), " combinações, bootstrap B = ",
          n_boot, ")...")
  # ----------------------------------------------------------
  
  set.seed(semente)
  
  resultados <- vector("list", nrow(combinacoes))
  
  for (i in seq_len(nrow(combinacoes))) {
    
    cen <- cenarios[cenarios$cenario == combinacoes$cenario[i], ]
    est <- combinacoes$estratificador[i]
    a <- combinacoes$ano[i]
    
    d <- expandida |>
      filter(estratificador == est, ano == a)
    
    if (cen$excluir_sinalizados) {
      d <- d |> filter(!sinalizado)
    }
    
    d$casos <- d[[cen$numerador]]
    cresc <- d$crescente[1]
    d$ridit <- rankear(d$valor_2022, d$populacao, cresc)
    
    nb <- ajustar_nb(d)
    mad <- calcular_mad(d)
    cix <- calcular_cix(d$casos, d$populacao, d$ridit)
    sii <- calcular_sii(d$casos, d$populacao, d$ridit)
    
    # Bootstrap de municípios para os IC do SII, RII e CIX
    n <- nrow(d)
    cix_boot <- numeric(n_boot)
    sii_boot <- numeric(n_boot)
    rii_boot <- numeric(n_boot)
    for (b in seq_len(n_boot)) {
      idx <- sample.int(n, n, replace = TRUE)
      r_b <- rankear(d$valor_2022[idx], d$populacao[idx], cresc)
      cix_boot[b] <- calcular_cix(d$casos[idx], d$populacao[idx], r_b)
      s_b <- calcular_sii(d$casos[idx], d$populacao[idx], r_b)
      sii_boot[b] <- s_b[["sii"]]
      rii_boot[b] <- s_b[["rii"]]
    }
    
    q <- function(x, p) unname(quantile(x, p, na.rm = TRUE))
    
    resultados[[i]] <- tibble::tibble(
      cenario = cen$cenario,
      estratificador = est,
      ano = a,
      municipios = n,
      casos = sum(d$casos),
      populacao = sum(d$populacao)
    ) |>
      mutate(
        taxa_prevista_r0 = sii[["t0"]],
        taxa_prevista_r1 = sii[["t1"]],
        sii_ep = sd(sii_boot),
        sii_li = q(sii_boot, 0.025),
        sii_ls = q(sii_boot, 0.975),
        rii = sii[["rii"]],
        rii_li = q(rii_boot, 0.025),
        rii_ls = q(rii_boot, 0.975),
        rii_boot_invalidos = sum(is.na(rii_boot)),
        sii = sii[["sii"]]
      ) |>
      bind_cols(mad, nb) |>
      mutate(
        cix_x100 = 100 * cix,
        cix_ep_x100 = 100 * sd(cix_boot),
        cix_li_x100 = 100 * q(cix_boot, 0.025),
        cix_ls_x100 = 100 * q(cix_boot, 0.975)
      )
    
    if (i %% 12 == 0) {
      message("   ", i, " de ", nrow(combinacoes), " concluídas")
    }
  }
  
  medidas <- bind_rows(resultados) |>
    left_join(orientacao |> select(-crescente), by = "estratificador") |>
    left_join(cenarios |> select(cenario, descricao), by = "cenario")
  
  # ----------------------------------------------------------
  message("4/6 — Mudança anual média do SII e do CIX...")
  # ----------------------------------------------------------
  
  # Regressão linear ponderada pelo inverso da variância.
  # Com quatro anos, o IC é amplo: tendência descritiva.
  tendencia <- function(y, ep, ano) {
    ajuste <- lm(y ~ ano, weights = 1 / ep^2)
    co <- summary(ajuste)$coefficients["ano", ]
    gl <- ajuste$df.residual
    tibble::tibble(
      mudanca_anual = co[["Estimate"]],
      li = co[["Estimate"]] - qt(0.975, gl) * co[["Std. Error"]],
      ls = co[["Estimate"]] + qt(0.975, gl) * co[["Std. Error"]],
      p_valor = co[["Pr(>|t|)"]]
    )
  }
  
  mudanca <- medidas |>
    group_by(cenario, estratificador) |>
    group_modify(function(x, ...) {
      bind_rows(
        tendencia(x$sii, x$sii_ep, x$ano) |>
          mutate(medida = "SII (por 100 mil/ano)", .before = 1),
        tendencia(x$cix_x100, x$cix_ep_x100, x$ano) |>
          mutate(medida = "CIX x 100 (por ano)", .before = 1)
      )
    }) |>
    ungroup()
  
  # ----------------------------------------------------------
  message("5/6 — Salvando...")
  # ----------------------------------------------------------
  
  notas <- c(
    "Brasil, 2022–2025; cenário A; ano civil da notificação.",
    "Mesma base, numeradores e grupos de 2022 das etapas 56, 59 e 60.",
    "Ridit: posição social média ponderada pela população do ano.",
    "r = 0 é o extremo desfavorecido; r = 1 é o favorecido.",
    "Privações: ordem invertida (maior privação = desfavorecido).",
    "Densidade: gradiente de urbanização, não hierarquia social.",
    "SII: diferença das taxas previstas entre r = 1 e r = 0, por 100 mil.",
    "SII: regressão linear da taxa no ridit, ponderada pela população.",
    "RII: quasi-Poisson com offset da população, exp do coeficiente do ridit.",
    "RII > 1: taxa maior no extremo favorecido.",
    "IC do SII e do RII: bootstrap de municípios, percentis 2,5 e 97,5.",
    "Binomial negativa (nb_) não pondera pela população: só comparação.",
    "SII negativo e CIX negativo: dengue concentrada nos desfavorecidos.",
    "CIX: covariância ponderada entre taxa e ridit, x 100.",
    "IC do CIX: bootstrap de municípios, percentis 2,5 e 97,5.",
    "MAD: entre os cinco grupos da etapa 56, em relação à taxa nacional.",
    "Mudança anual: regressão linear ponderada pelo inverso da variância.",
    "Com quatro anos, as tendências são descritivas.",
    "S1 e S2 são análises de sensibilidade.",
    "Resultados são descritivos; não estimam efeitos causais.",
    "Arquivos das etapas anteriores não foram alterados."
  )
  
  resultado <- list(
    medidas = as.data.frame(medidas),
    mudanca_anual = as.data.frame(mudanca),
    orientacao = as.data.frame(orientacao),
    cenarios = as.data.frame(cenarios),
    parametros = list(n_boot = n_boot, semente = semente),
    notas = notas
  )
  
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
  dir.create(relatorios, recursive = TRUE, showWarnings = FALSE)
  
  destino <- file.path(pasta, "br_82_medidas_resumo_desigualdade.rds")
  saveRDS(resultado, destino, version = 2, compress = FALSE)
  
  if (!identical(resultado, readRDS(destino))) {
    stop("O arquivo salvo não corresponde ao resultado em memória.")
  }
  
  for (nome in c("medidas", "mudanca_anual")) {
    write.csv2(
      resultado[[nome]],
      file.path(relatorios, paste0("br_82_", nome, ".csv")),
      row.names = FALSE, na = "", fileEncoding = "UTF-8"
    )
  }
  
  writeLines(notas, file.path(pasta, "br_82_notas_metodologicas.txt"))
  
  # ----------------------------------------------------------
  message("6/6 — Exibindo os resultados...")
  # ----------------------------------------------------------
  
  cat("\nSII, RII E CIX — CENÁRIO PRINCIPAL (S0)\n")
  mostrar(
    medidas |>
      filter(cenario == "S0") |>
      transmute(
        estratificador, ano,
        SII = round(sii, 1),
        SII_IC = paste0(round(sii_li, 1), " a ", round(sii_ls, 1)),
        RII = round(rii, 2),
        RII_IC = paste0(round(rii_li, 2), " a ", round(rii_ls, 2)),
        CIX = round(cix_x100, 1),
        CIX_IC = paste0(round(cix_li_x100, 1), " a ",
                        round(cix_ls_x100, 1))
      ) |>
      arrange(estratificador, ano)
  )
  
  cat("\nCOMPARAÇÃO DO SII: PONDERADO x BINOMIAL NEGATIVA (S0)\n")
  mostrar(
    medidas |>
      filter(cenario == "S0") |>
      transmute(
        estratificador, ano,
        SII_ponderado = round(sii, 1),
        SII_nb = round(nb_sii, 1),
        RII_ponderado = round(rii, 2),
        RII_nb = round(nb_rii, 2),
        nb_metodo
      ) |>
      arrange(estratificador, ano)
  )
  
  cat("\nMAD — CENÁRIO PRINCIPAL (S0), POR 100 MIL\n")
  mostrar(
    medidas |>
      filter(cenario == "S0") |>
      transmute(
        estratificador, ano,
        taxa_nacional = round(taxa_nacional, 1),
        MAD_ponderada = round(mad_ponderada, 1),
        MAD_nao_ponderada = round(mad_nao_ponderada, 1)
      ) |>
      arrange(estratificador, ano)
  )
  
  cat("\nMUDANÇA ANUAL MÉDIA — CENÁRIO PRINCIPAL (S0)\n")
  mostrar(
    mudanca |>
      filter(cenario == "S0") |>
      mutate(across(c(mudanca_anual, li, ls), ~ round(.x, 2)),
             p_valor = signif(p_valor, 2))
  )
  
  cat("\nSENSIBILIDADE — SII PONDERADO NOS TRÊS CENÁRIOS\n")
  mostrar(
    medidas |>
      select(cenario, estratificador, ano, sii) |>
      mutate(sii = round(sii, 1)) |>
      tidyr::pivot_wider(names_from = cenario, values_from = sii) |>
      arrange(estratificador, ano)
  )
  
  cat("\nSENSIBILIDADE — CIX x 100 NOS TRÊS CENÁRIOS\n")
  mostrar(
    medidas |>
      select(cenario, estratificador, ano, cix_x100) |>
      mutate(cix_x100 = round(cix_x100, 1)) |>
      tidyr::pivot_wider(names_from = cenario, values_from = cix_x100) |>
      arrange(estratificador, ano)
  )
  
  message(
    "\nEtapa 82 concluída.",
    "\nSII, RII, CIX, MAD e mudança anual calculados nos três cenários.",
    "\nResultados salvos e relidos com sucesso."
  )
  
  invisible(resultado)
}

resultados82 <- executar_etapa82()