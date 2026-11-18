# ============================================================
# 86 — Associação entre condição socioambiental e incidência
# Brasil, 2022–2025 | Cenário A | regra atual do numerador
# Tabela 5 do manuscrito
#
# Para cada um dos seis estratificadores:
#   Bruto:    casos ~ grupo + ano_fator
#   Ajustado: casos ~ grupo + regiao * ano_fator
#   Tendência: igual ao ajustado, com o grupo como escore 1–5
# Todos com offset(log(populacao)) e intercepto aleatório
# por município (dados em painel, 4 anos por município).
#
# Família binomial negativa (nbinom2) e dispersão variando
# por ano e região, como no modelo M5 da etapa 69.
#
# Grupos reorientados: G1 = condição mais desfavorável
# (referência); G5 = mais favorável. RT > 1 em G5 significa
# incidência maior nos municípios em condição favorável.
#
# VERSÃO 2: conferência de grupos restrita aos municípios analisados.
#
# Modelos salvos um a um: se a execução parar, ao rodar de
# novo os já ajustados são lidos do disco.
# Não altera as bases anteriores.
# ============================================================

executar_etapa86 <- function(refazer = FALSE) {

  pacotes <- c("dplyr", "tidyr", "tibble", "glmmTMB")

  faltantes <- pacotes[
    !vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)
  ]

  if (length(faltantes) > 0) {
    stop("Instale os pacotes: ", paste(faltantes, collapse = ", "),
         call. = FALSE)
  }

  suppressPackageStartupMessages(library(dplyr))

  pasta <- "dados_tratados/integracao_nacional"
  pasta_modelos <- "resultados/modelos/etapa86"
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
  message("1/5 — Montando a base municipal-ano...")
  # ----------------------------------------------------------

  etapa59 <- readRDS(arquivos[["etapa59"]])
  etapa56 <- readRDS(arquivos[["etapa56"]])

  base <- etapa59$base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    transmute(
      municipio = as.character(codigo_ibge),
      ano,
      populacao,
      casos = as.numeric(casos_fonte_sensibilidade_59)
    ) |>
    mutate(
      uf = as.integer(substr(municipio, 1, 2)),
      regiao = case_when(
        uf %in% 11:17 ~ "Norte",
        uf %in% 21:29 ~ "Nordeste",
        uf %in% 31:35 ~ "Sudeste",
        uf %in% 41:43 ~ "Sul",
        uf %in% 50:53 ~ "Centro-Oeste",
        TRUE ~ NA_character_
      ),
      regiao = factor(regiao, levels = c("Sudeste", "Norte", "Nordeste",
                                         "Sul", "Centro-Oeste")),
      ano_fator = factor(ano),
      log_populacao = log(populacao),
      municipio = factor(municipio)
    )

  if (anyNA(base$regiao) || anyNA(base$casos) ||
      any(base$populacao <= 0) ||
      anyDuplicated(base[c("municipio", "ano")])) {
    stop("Base inválida (região, casos, população ou chave).")
  }

  orientacao <- tibble::tribble(
    ~estratificador,              ~inverter, ~rotulo,
    "Renda",                      FALSE,     "Renda per capita",
    "Escolaridade",               FALSE,     "Escolaridade",
    "Privação de água",           TRUE,      "Privação de água",
    "Privação de esgotamento",    TRUE,      "Privação de esgotamento",
    "Privação de coleta de lixo", TRUE,      "Privação de coleta de lixo",
    "Densidade demográfica",      FALSE,     "Densidade demográfica"
  )

  grupos <- etapa56$atribuicao_municipal |>
    transmute(municipio = as.character(codigo_ibge),
              estratificador, quintil = as.integer(quintil)) |>
    left_join(orientacao, by = "estratificador") |>
    mutate(grupo_num = if_else(inverter, 6L - quintil, quintil))

  # A etapa 56 classifica todos os municípios da referência de
  # 2022; alguns ficam sem grupo, mas estão fora do conjunto de
  # análise da etapa 59. Só importam os municípios analisados.
  grupos <- grupos |>
    filter(municipio %in% as.character(base$municipio))

  cobertura <- grupos |>
    filter(!is.na(grupo_num)) |>
    count(municipio, name = "n_estratificadores")

  sem_grupo <- setdiff(as.character(unique(base$municipio)),
                       cobertura$municipio[cobertura$n_estratificadores == 6])

  if (length(sem_grupo) > 0) {
    stop(length(sem_grupo), " municípios analisados sem os seis grupos: ",
         paste(head(sem_grupo, 10), collapse = ", "))
  }

  # ----------------------------------------------------------
  message("2/5 — Ajustando os modelos (18 no total)...")
  # ----------------------------------------------------------

  dir.create(pasta_modelos, recursive = TRUE, showWarnings = FALSE)

  formulas <- list(
    bruto = casos ~ grupo + ano_fator +
      offset(log_populacao) + (1 | municipio),
    ajustado = casos ~ grupo + regiao * ano_fator +
      offset(log_populacao) + (1 | municipio),
    tendencia = casos ~ grupo_num + regiao * ano_fator +
      offset(log_populacao) + (1 | municipio)
  )

  ajustar <- function(formula, dados) {
    glmmTMB::glmmTMB(
      formula = formula,
      data = dados,
      family = glmmTMB::nbinom2(link = "log"),
      dispformula = ~ ano_fator + regiao,
      ziformula = ~ 0
    )
  }

  extrair <- function(ajuste, termo_regex) {
    co <- summary(ajuste)$coefficients$cond
    linhas <- grep(termo_regex, rownames(co))
    tibble::tibble(
      termo = rownames(co)[linhas],
      beta = co[linhas, "Estimate"],
      ep = co[linhas, "Std. Error"],
      p = co[linhas, "Pr(>|z|)"]
    ) |>
      mutate(
        rt = exp(beta),
        li = exp(beta - 1.96 * ep),
        ls = exp(beta + 1.96 * ep)
      )
  }

  resultados <- list()
  diagnostico <- list()
  contador <- 0

  for (e in orientacao$estratificador) {

    dados <- base |>
      left_join(
        grupos |> filter(estratificador == e) |>
          select(municipio, grupo_num),
        by = c("municipio")
      ) |>
      mutate(
        municipio = factor(municipio),
        grupo = factor(paste0("G", grupo_num), levels = paste0("G", 1:5))
      )

    if (anyNA(dados$grupo)) {
      stop("Municípios sem grupo em: ", e)
    }

    for (tipo in names(formulas)) {

      contador <- contador + 1
      nome_arquivo <- file.path(
        pasta_modelos,
        paste0("br_86_", gsub("[^A-Za-z]", "_", iconv(e, to = "ASCII//TRANSLIT")),
               "_", tipo, ".rds")
      )

      inicio <- Sys.time()

      if (file.exists(nome_arquivo) && !refazer) {
        ajuste <- readRDS(nome_arquivo)
        origem <- "lido do disco"
      } else {
        ajuste <- tryCatch(ajustar(formulas[[tipo]], dados),
                           error = function(err) err)
        if (inherits(ajuste, "error")) {
          stop("Falha no modelo ", tipo, " de ", e, ": ",
               conditionMessage(ajuste))
        }
        saveRDS(ajuste, nome_arquivo)
        origem <- "ajustado"
      }

      minutos <- round(as.numeric(difftime(Sys.time(), inicio,
                                           units = "mins")), 1)
      message(sprintf("   %2d/18  %-28s %-9s %s (%.1f min)",
                      contador, e, tipo, origem, minutos))

      diagnostico[[length(diagnostico) + 1]] <- tibble::tibble(
        estratificador = e,
        modelo = tipo,
        hessiana_ok = isTRUE(ajuste$sdr$pdHess),
        convergencia = ajuste$fit$convergence,
        aic = AIC(ajuste),
        n = nobs(ajuste)
      )

      regex <- if (tipo == "tendencia") "^grupo_num$" else "^grupoG"

      resultados[[length(resultados) + 1]] <- extrair(ajuste, regex) |>
        mutate(estratificador = e, modelo = tipo, .before = 1)
    }
  }

  coeficientes <- bind_rows(resultados) |>
    left_join(orientacao |> select(estratificador, rotulo),
              by = "estratificador")

  diagnostico <- bind_rows(diagnostico)

  # ----------------------------------------------------------
  message("3/5 — Montando a Tabela 5...")
  # ----------------------------------------------------------

  formatar_rt <- function(rt, li, ls) {
    paste0(formatC(rt, format = "f", digits = 2, decimal.mark = ","),
           " (",
           formatC(li, format = "f", digits = 2, decimal.mark = ","),
           "–",
           formatC(ls, format = "f", digits = 2, decimal.mark = ","),
           ")")
  }

  formatar_p <- function(p) {
    if_else(p < 0.001, "<0,001",
            formatC(p, format = "f", digits = 3, decimal.mark = ","))
  }

  linhas_grupo <- coeficientes |>
    filter(modelo != "tendencia") |>
    mutate(grupo = sub("^grupo", "", termo),
           rt_ic = formatar_rt(rt, li, ls)) |>
    select(rotulo, grupo, modelo, rt_ic) |>
    tidyr::pivot_wider(names_from = modelo, values_from = rt_ic)

  referencia <- orientacao |>
    transmute(rotulo, grupo = "G1", bruto = "1,00 (ref.)",
              ajustado = "1,00 (ref.)")

  tendencia <- coeficientes |>
    filter(modelo == "tendencia") |>
    transmute(rotulo,
              rt_tendencia = formatar_rt(rt, li, ls),
              p_tendencia = formatar_p(p))

  tabela5 <- bind_rows(referencia, linhas_grupo) |>
    mutate(rotulo = factor(rotulo, levels = orientacao$rotulo),
           grupo = factor(grupo, levels = paste0("G", 1:5))) |>
    arrange(rotulo, grupo) |>
    left_join(tendencia, by = "rotulo") |>
    group_by(rotulo) |>
    mutate(across(c(rt_tendencia, p_tendencia),
                  ~ if_else(row_number() == 1, .x, ""))) |>
    ungroup() |>
    rename(
      Estratificador = rotulo,
      Grupo = grupo,
      `RT bruta (IC 95%)` = bruto,
      `RT ajustada (IC 95%)` = ajustado,
      `RT por grupo, tendência (IC 95%)` = rt_tendencia,
      `p tendência` = p_tendencia
    )

  # ----------------------------------------------------------
  message("4/5 — Salvando...")
  # ----------------------------------------------------------

  notas <- c(
    "Brasil, 2022–2025; cenário A; regra atual; ano civil da notificação.",
    "Unidade: município-ano (painel de 4 anos), mesma base da etapa 60.",
    "Binomial negativa (nbinom2), offset log(população), intercepto aleatório por município.",
    "Dispersão variando por ano e região (como o M5 da etapa 69).",
    "Bruto: grupo + ano. Ajustado: grupo + região x ano.",
    "Tendência: grupo como escore 1–5 no modelo ajustado.",
    "G1 = condição mais desfavorável (referência); G5 = mais favorável.",
    "Privações invertidas: G1 = maior privação. Densidade: G1 = menor densidade.",
    "RT: razão de taxas; IC 95% de Wald.",
    "Associação ecológica entre municípios; não estima efeito causal.",
    "Arquivos das etapas anteriores não foram alterados."
  )

  resultado <- list(
    tabela5 = as.data.frame(tabela5),
    coeficientes = as.data.frame(coeficientes),
    diagnostico = as.data.frame(diagnostico),
    formulas = lapply(formulas, function(x) paste(deparse(x), collapse = "")),
    notas = notas
  )

  destino <- file.path(pasta, "br_86_associacao_estratificadores.rds")
  saveRDS(resultado, destino, version = 2, compress = FALSE)

  if (!identical(resultado, readRDS(destino))) {
    stop("O arquivo salvo não corresponde ao resultado em memória.")
  }

  write.csv2(tabela5, file.path(relatorios, "br_86_tabela5.csv"),
             row.names = FALSE, na = "", fileEncoding = "UTF-8")
  write.csv2(coeficientes, file.path(relatorios, "br_86_coeficientes.csv"),
             row.names = FALSE, na = "", fileEncoding = "UTF-8")
  write.csv2(diagnostico, file.path(relatorios, "br_86_diagnostico.csv"),
             row.names = FALSE, na = "", fileEncoding = "UTF-8")
  writeLines(notas, file.path(pasta, "br_86_notas_metodologicas.txt"))

  # ----------------------------------------------------------
  message("5/5 — Exibindo os resultados...")
  # ----------------------------------------------------------

  cat("\nDIAGNÓSTICO DOS MODELOS (hessiana_ok deve ser TRUE)\n")
  mostrar(diagnostico |> mutate(aic = round(aic)))

  cat("\nTABELA 5 — RAZÕES DE TAXAS POR GRUPO SOCIOAMBIENTAL\n")
  mostrar(tabela5)

  message(
    "\nEtapa 86 concluída.",
    "\nModelos em: ", pasta_modelos,
    "\nTabela 5 em: ", file.path(relatorios, "br_86_tabela5.csv")
  )

  invisible(resultado)
}

resultados86 <- executar_etapa86()
