# ============================================================
# 93 — Indicadores de capacidade de detecção a partir do SINAN
# Brasil, 2022–2025 | município de residência × ano
#
# Indicadores (por município e ano):
#   pct_lab        = confirmados por critério laboratorial (CRITERIO 1)
#                    / confirmados com critério informado (CRITERIO 1 ou 2),
#                    entre casos de dengue (CLASSI_FIN 10, 11, 12)
#   pct_encerrado  = notificações com classificação final preenchida
#                    / total de notificações
#   pct_inconcl    = notificações inconclusivas (CLASSI_FIN 8)
#                    / notificações com classificação preenchida
#
# Atenção: em epidemia, o protocolo permite confirmar por critério
# clínico-epidemiológico. Por isso o pct_lab cai onde há mais casos.
# O script mostra o indicador também só nos anos de menor transmissão
# (2022, 2023 e 2025) e a correlação com a incidência.
#
# No fim, confere qual nível de escolaridade foi usado na etapa 56.
#
# Só lê bases existentes. Não altera nenhuma base anterior.
# ============================================================

executar_etapa93 <- function() {

  pacotes <- c("dplyr", "tidyr", "tibble")
  faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
  if (length(faltantes) > 0) stop("Instale: ", paste(faltantes, collapse = ", "))
  suppressPackageStartupMessages(library(dplyr))

  mostrar <- function(x, n = 40) print(tibble::as_tibble(x), n = n, width = Inf)

  arq_sinan <- c(
    "2022" = "dados_tratados/dengue_2022_campos_selecionados.rds",
    "2023" = "dados_tratados/dengue_2023_campos_selecionados.rds",
    "2024" = "dados_tratados/dengue_2024_campos_selecionados.rds",
    "2025" = "dados_tratados/dengue_2025_campos_selecionados.rds"
  )
  arq59 <- "dados_tratados/integracao_nacional/br_59_sensibilidade_municipios_sem_registros.rds"
  arq56 <- "dados_tratados/integracao_nacional/br_56_estratificadores_referencia_2022.rds"
  arq88 <- "dados_tratados/integracao_nacional/br_88_vulnerabilidade_tipologia.rds"
  arq54 <- list.files("dados_tratados", "ibge_54_escolaridade_densidade_2022.rds",
                      recursive = TRUE, full.names = TRUE)[1]

  todos <- c(arq_sinan, arq59, arq56)
  if (any(!file.exists(todos))) {
    stop("Arquivos não encontrados:\n", paste(todos[!file.exists(todos)], collapse = "\n"))
  }

  saida <- "dados_tratados/integracao_nacional"
  relatorios <- "resultados/tabelas"
  dir.create(relatorios, showWarnings = FALSE, recursive = TRUE)

  # ----------------------------------------------------------
  message("1/6 — Malha municipal da análise (5.570 municípios)...")
  # ----------------------------------------------------------
  painel <- readRDS(arq59)$base |>
    filter(elegivel_sensibilidade_59 %in% TRUE) |>
    transmute(codigo_ibge = as.character(codigo_ibge), ano = as.integer(ano),
              populacao, casos = as.numeric(casos_fonte_sensibilidade_59)) |>
    mutate(cod6 = substr(codigo_ibge, 1, 6))

  if (n_distinct(painel$codigo_ibge) != 5570) stop("Esperados 5.570 municípios.")

  # ----------------------------------------------------------
  message("2/6 — Lendo o SINAN ano a ano (2024 é grande, aguarde)...")
  # ----------------------------------------------------------
  contar_ano <- function(ano, caminho) {
    message("   ", ano, "...")
    x <- readRDS(caminho)
    x <- x[, intersect(c("ID_MN_RESI", "CLASSI_FIN", "CRITERIO"), names(x))]
    if (!all(c("ID_MN_RESI", "CLASSI_FIN", "CRITERIO") %in% names(x))) {
      stop("Faltam colunas em ", caminho)
    }
    res <- x |>
      mutate(
        cod6 = substr(trimws(as.character(ID_MN_RESI)), 1, 6),
        cf = suppressWarnings(as.integer(CLASSI_FIN)),
        cr = suppressWarnings(as.integer(CRITERIO))
      ) |>
      group_by(cod6) |>
      summarise(
        notificados = n(),
        classificados = sum(!is.na(cf)),
        inconclusivos = sum(cf %in% 8),
        confirmados_10_12 = sum(cf %in% 10:12),
        conf_lab = sum(cf %in% 10:12 & cr %in% 1),
        conf_clin_epi = sum(cf %in% 10:12 & cr %in% 2),
        .groups = "drop"
      ) |>
      mutate(ano = as.integer(ano))
    rm(x); invisible(gc())
    res
  }

  sinan <- bind_rows(Map(contar_ano, names(arq_sinan), arq_sinan))

  # ----------------------------------------------------------
  message("3/6 — Juntando à malha e conferindo correspondência...")
  # ----------------------------------------------------------
  sem_par <- sinan |> anti_join(painel |> distinct(cod6), by = "cod6")
  message("   Registros com código sem correspondência na malha: ",
          format(sum(sem_par$notificados), big.mark = "."),
          " (", round(100 * sum(sem_par$notificados) / sum(sinan$notificados), 2), "%)")

  base <- painel |>
    left_join(sinan, by = c("cod6", "ano")) |>
    mutate(across(c(notificados, classificados, inconclusivos, confirmados_10_12,
                    conf_lab, conf_clin_epi), ~ coalesce(.x, 0L)),
           uf = substr(codigo_ibge, 1, 2))

  message("\nCobertura do Espírito Santo na base nacional (notificações por ano):")
  mostrar(base |> filter(uf == "32") |> group_by(ano) |>
            summarise(notificados = sum(notificados), .groups = "drop"))

  # ----------------------------------------------------------
  message("4/6 — Indicadores por município (período e anos de menor transmissão)...")
  # ----------------------------------------------------------
  indicadores <- function(d) {
    d |> summarise(
      notificados = sum(notificados),
      confirmados_10_12 = sum(confirmados_10_12),
      pct_lab = 100 * sum(conf_lab) / pmax(sum(conf_lab) + sum(conf_clin_epi), 1),
      n_criterio = sum(conf_lab) + sum(conf_clin_epi),
      pct_encerrado = 100 * sum(classificados) / pmax(sum(notificados), 1),
      pct_inconcl = 100 * sum(inconclusivos) / pmax(sum(classificados), 1),
      casos = sum(casos), pessoas_ano = sum(populacao),
      .groups = "drop"
    ) |>
      mutate(incidencia = casos / pessoas_ano * 1e5)
  }

  mun_periodo <- base |> group_by(codigo_ibge) |> indicadores()
  mun_interep <- base |> filter(ano != 2024) |> group_by(codigo_ibge) |> indicadores()
  mun_ano <- base |> group_by(codigo_ibge, ano) |> indicadores()

  message("\nResumo nacional por ano:")
  mostrar(base |> group_by(ano) |> indicadores())

  message("\nMunicípios com menos de 10 casos com critério informado (indicador instável):")
  mostrar(tibble(
    periodo = c("2022-2025", "sem 2024"),
    municipios = c(sum(mun_periodo$n_criterio < 10), sum(mun_interep$n_criterio < 10))
  ))

  # ----------------------------------------------------------
  message("5/6 — Primeira leitura: indicadores segundo a vulnerabilidade acumulada...")
  # ----------------------------------------------------------
  message("\nCorrelação de Spearman entre % laboratorial e incidência (por município):")
  mostrar(tibble(
    periodo = c("2022-2025", "sem 2024"),
    rho = c(cor(mun_periodo$pct_lab, mun_periodo$incidencia, method = "spearman", use = "complete.obs"),
            cor(mun_interep$pct_lab, mun_interep$incidencia, method = "spearman", use = "complete.obs"))
  ))

  if (file.exists(arq88)) {
    v <- readRDS(arq88)$base_municipal
    col_escore <- intersect(c("escore", "escore_vulnerabilidade", "n_vulneravel"), names(v))[1]
    if (!is.na(col_escore)) {
      v <- v |> transmute(codigo_ibge = as.character(codigo_ibge), escore = .data[[col_escore]])
      por_escore <- function(d, rotulo) {
        d |> inner_join(v, by = "codigo_ibge") |>
          filter(n_criterio >= 10) |>
          group_by(escore) |>
          summarise(municipios = n(),
                    pct_lab_mediana = median(pct_lab),
                    pct_encerrado_mediana = median(pct_encerrado),
                    pct_inconcl_mediana = median(pct_inconcl),
                    .groups = "drop") |>
          mutate(periodo = rotulo, .before = 1)
      }
      message("\nMedianas por escore de vulnerabilidade (municípios com ≥10 casos com critério):")
      mostrar(bind_rows(por_escore(mun_periodo, "2022-2025"),
                        por_escore(mun_interep, "sem 2024")))
    } else {
      message("Coluna do escore não encontrada na etapa 88; nomes: ",
              paste(names(v), collapse = ", "))
    }
  }

  # ----------------------------------------------------------
  message("6/6 — Conferindo o nível de escolaridade da etapa 56...")
  # ----------------------------------------------------------
  e56 <- readRDS(arq56)$atribuicao_municipal |>
    filter(estratificador == "Escolaridade") |>
    transmute(codigo_ibge = as.character(codigo_ibge), valor_56 = valor_2022)

  if (!is.na(arq54) && file.exists(arq54)) {
    e54 <- readRDS(arq54)$indicadores |>
      transmute(
        codigo_ibge = as.character(codigo_ibge),
        fundamental_completo_ou_mais = 100 - pct_sem_instrucao_fundamental_incompleto,
        medio_completo_ou_mais = pct_medio_completo_superior_incompleto + pct_superior_completo,
        superior_completo = pct_superior_completo
      )
    comp <- inner_join(e56, e54, by = "codigo_ibge")
    message("\nDiferença máxima absoluta entre o valor da etapa 56 e cada definição:")
    mostrar(tibble(
      definicao = c("fundamental completo ou mais", "médio completo ou mais", "superior completo"),
      dif_max = c(max(abs(comp$valor_56 - comp$fundamental_completo_ou_mais), na.rm = TRUE),
                  max(abs(comp$valor_56 - comp$medio_completo_ou_mais), na.rm = TRUE),
                  max(abs(comp$valor_56 - comp$superior_completo), na.rm = TRUE))
    ))
    message("A definição com diferença próxima de zero é a usada na análise.")
  }

  # ----------------------------------------------------------
  message("\nSalvando...")
  # ----------------------------------------------------------
  resultado <- list(
    municipio_ano = mun_ano,
    municipio_periodo = mun_periodo,
    municipio_sem_2024 = mun_interep,
    codigos_sem_correspondencia = sem_par,
    notas = c(
      "pct_lab: CRITERIO 1 / (CRITERIO 1 + 2) entre CLASSI_FIN 10-12.",
      "pct_encerrado: CLASSI_FIN preenchida / notificações.",
      "pct_inconcl: CLASSI_FIN 8 / notificações classificadas.",
      "Fonte: SINAN nacional (DENGBR22-25), município de residência, ano do arquivo.",
      "Indicadores instáveis quando n_criterio < 10."
    )
  )
  saveRDS(resultado, file.path(saida, "br_93_indicadores_deteccao.rds"))
  write.csv2(mun_periodo, file.path(relatorios, "br_93_deteccao_municipio_periodo.csv"),
             row.names = FALSE, fileEncoding = "UTF-8")

  message("Pronto. Copie toda a saída do console e envie no chat.")
  invisible(resultado)
}

resultado93 <- executar_etapa93()
